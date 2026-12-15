defmodule NativeElixirPdfUtilities.HtmlToPdf.SvgRasterizer do
  @moduledoc false
  alias NativeElixirPdfUtilities.HtmlToPdf.{RenderCache, ResourceContext, PngDecoder, SvgStaging}
  alias NativeElixirPdfUtilities.Limits

  alias NativeElixirPdfUtilities.Validators.{
    HtmlValidator,
    SvgConverterValidator,
    SvgValidator,
    SvgImageValidator
  }

  @doc false
  @spec rasterize(term(), term(), HtmlValidator.image_budget() | nil) ::
          {:ok, binary()} | {:error, {atom(), map()}}
  @spec rasterize(term(), term(), HtmlValidator.image_budget() | nil, [map()]) ::
          {:ok, binary()} | {:error, {atom(), map()}}
  def rasterize(svg, options, budget, fonts \\ []) do
    rasterize(svg, options, budget, fonts, %{mode: :image})
  end

  @doc "Converts self-contained approved SVG with ElixirResvg."
  @spec rasterize(term(), term(), HtmlValidator.image_budget() | nil, term(), term()) ::
          {:ok, binary()} | {:error, {atom(), map()}}
  def rasterize(svg, options, budget, fonts, context) do
    rasterize(svg, options, budget, fonts, context, nil)
  end

  @doc "Converts an image using actual independent font options after canonical source preparation."
  @spec rasterize(term(), term(), HtmlValidator.image_budget() | nil, term(), term(), term()) ::
          {:ok, binary()} | {:error, {atom(), map()}}
  def rasterize(svg, options, budget, fonts, context, image_font_options) do
    SvgConverterValidator.with_conversion(
      svg,
      options,
      budget,
      fonts,
      context,
      image_font_options,
      &convert_prepared/2
    )
  end

  @doc "Converts an image while retaining its authorized source for CSS viewport changes."
  @spec rasterize_image(term(), term(), term(), term(), term()) ::
          {:ok, binary(), map() | nil} | {:error, {atom(), map()}}
  def rasterize_image(svg, options, budget, fonts, font_options) do
    with {:ok, png, descriptor, _scale} <-
           rasterize_image_with_scale(svg, options, budget, fonts, font_options),
         do: {:ok, png, descriptor}
  end

  @doc "Renders an image and returns its actual sampling scale for natural CSS dimensions."
  @spec rasterize_image_with_scale(term(), term(), term(), term(), term()) ::
          {:ok, binary(), map() | nil, pos_integer()} | {:error, {atom(), map()}}
  def rasterize_image_with_scale(svg, options, budget, fonts, font_options) do
    with {:ok, request, descriptor} <-
           SvgImageValidator.prepare_viewport_source(svg, options, budget, fonts, font_options),
         {:ok, png} <- convert_prepared(request) do
      {:ok, png, descriptor, request.scale}
    end
  end

  @doc "Renders an issued SVG image at its final CSS dimensions, sharing decoded viewport results."
  @spec resize_image(map(), number(), number()) :: {:ok, map()} | {:error, {atom(), map()}}
  def resize_image(image, width, height) do
    case Map.get(image, :svg_viewport) do
      nil ->
        {:ok, image}

      descriptor ->
        with {:ok, request, context} <-
               SvgImageValidator.viewport_request(descriptor, width, height) do
          ResourceContext.with_document(context, fn ->
            scale = NativeElixirPdfUtilities.Limits.get(:svg_raster_scale)

            options = [
              width: ceil(width / 0.75),
              height: ceil(height / 0.75),
              scale: {:up_to, scale}
            ]

            # Without a viewBox, CSS stretches the converted intrinsic canvas as
            # an ordinary image. Only a viewBox establishes a new SVG fitting
            # operation at the used viewport, including root transform units.
            if not request.view_box? do
              {:ok,
               image |> Map.delete(:svg_viewport) |> Map.merge(%{width: width, height: height})}
            else
              RenderCache.fetch(
                context.scope,
                {:svg_image_viewport, descriptor.id, width, height},
                fn ->
                  with {:ok, source} <-
                         SvgConverterValidator.with_root_viewport(
                           request.source,
                           {width / 0.75, height / 0.75}
                         ),
                       {:ok, png} <-
                         rasterize(
                           source,
                           options,
                           request.budget,
                           request.fonts,
                           %{mode: :image}
                         ),
                       {:ok, resized} <- PngDecoder.decode(png, request.budget, false) do
                    {:ok,
                     resized
                     |> Map.merge(Map.take(image, [:interpolate]))
                     |> Map.merge(%{width: width, height: height})}
                  end
                end,
                fn
                  {:ok, resized} ->
                    SvgValidator.validate_raster_dimensions(
                      resized.width_px,
                      resized.height_px,
                      request.budget
                    )

                  _ ->
                    :ok
                end
              )
            end
          end)
        end
    end
  end

  defp convert_prepared(request, admit \\ fn -> :ok end) do
    render = fn -> with :ok <- admit.(), do: convert(request) end

    case ResourceContext.current() do
      nil ->
        render.()

      scope ->
        RenderCache.fetch(
          scope.scope,
          {:svg_converter, scope.document_id, scope.tree_scope_id, request},
          render
        )
    end
  end

  @doc "Measures admitted SVG artwork with the existing renderer's vector bounds before allocating a raster."
  @spec measure_bounds(binary(), String.t(), map()) ::
          {:ok, tuple() | nil} | {:error, {atom(), map()}}
  def measure_bounds(source, id, context \\ %{mode: :image}) do
    with {:ok, request} <- SvgConverterValidator.prepare_bounds(source, id, context) do
      request.source
      |> ElixirResvg.bounds(request.id,
        fonts: :none,
        max_depth: native_depth()
      )
      |> SvgConverterValidator.bounds_result(id)
    end
  end

  # ElixirResvg accepts a parser depth up to 1,024 for both queries and rendering.
  defp native_depth, do: min(Limits.get(:max_depth), 1024)

  defp convert(request) do
    if request.fonts == [] do
      render(request, :none)
    else
      # Only the file-based font builder supports the approved generic family mappings.
      # Snapshot validated bytes without reopening any caller-provided path.
      SvgStaging.with_directory(fn directory ->
        with {:ok, files} <-
               Enum.reduce_while(request.fonts, {:ok, []}, fn bytes, {:ok, files} ->
                 path = Path.join(directory, Integer.to_string(length(files)) <> ".ttf")

                 case File.write(path, bytes, [:binary, :exclusive]) do
                   :ok -> {:cont, {:ok, [path | files]}}
                   error -> {:halt, error}
                 end
               end),
             {:ok, fontdb} <-
               ElixirResvg.init_fontdb(
                 request.options ++ [font_files: Enum.reverse(files), skip_system_fonts: true]
               ) do
          render(request, fontdb)
        end
      end)
    end
    |> case do
      {:error, reason} when is_atom(reason) or is_binary(reason) ->
        SvgConverterValidator.staging_error(reason)

      result ->
        result
    end
  end

  defp render(request, fonts) do
    # The legacy sizing API can round a fitted dimension past the admitted canvas.
    request.source
    |> ElixirResvg.render(
      request.options ++
        [
          fonts: fonts,
          max_pixels: request.options[:width] * request.options[:height],
          max_depth: native_depth()
        ]
    )
    |> SvgValidator.conversion_result()
  end
end
