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
      &convert_prepared(&1, :png, &2)
    )
  end

  @doc "Renders an approved SVG into the color and alpha planes used by the PDF writer."
  @spec decoded(term(), term(), HtmlValidator.image_budget() | nil) ::
          {:ok, map()} | {:error, {atom(), map()}}
  def decoded(svg, options, budget), do: decoded(svg, options, budget, [], %{mode: :image})

  @doc false
  @spec decoded(term(), term(), HtmlValidator.image_budget() | nil, term(), term()) ::
          {:ok, map()} | {:error, {atom(), map()}}
  def decoded(svg, options, budget, fonts, context) do
    SvgConverterValidator.with_conversion(
      svg,
      options,
      budget,
      fonts,
      context,
      nil,
      &convert_prepared(&1, :decoded, &2)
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
  @spec rasterize_image_with_scale(term(), term(), term(), term(), term(), :png | :decoded) ::
          {:ok, binary() | map(), map() | nil, pos_integer()} | {:error, {atom(), map()}}
  def rasterize_image_with_scale(svg, options, budget, fonts, font_options, format \\ :png) do
    with {:ok, request, descriptor} <-
           SvgImageValidator.prepare_viewport_source(svg, options, budget, fonts, font_options),
         {:ok, image} <- convert_prepared(request, format) do
      {:ok, image, descriptor, request.scale}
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
                       {:ok, resized} <-
                         decoded(
                           source,
                           options,
                           request.budget,
                           request.fonts,
                           %{mode: :image}
                         ) do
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

  defp convert_prepared(request, format, admit \\ fn -> :ok end) do
    # A caller requesting encoded PNG bytes cannot reuse cached color planes.
    request = Map.put(request, :format, format)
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
      # The 0.51.0 font builder needs files for the approved generic family mappings.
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
    settings =
      request.options ++
        [
          fonts: fonts,
          max_pixels: request.options[:width] * request.options[:height],
          max_depth: native_depth()
        ]

    case request.format do
      :png -> SvgValidator.conversion_result(ElixirResvg.render(request.source, settings))
      :decoded -> rgb(ElixirResvg, request.source, settings)
    end
  end

  @doc false
  @spec rgb(module(), binary(), keyword()) :: {:ok, map()} | {:error, {atom(), map()}}
  def rgb(engine, source, settings) do
    width = settings[:width]
    height = settings[:height]

    native =
      Code.ensure_loaded?(engine) and function_exported?(engine, :render_rgb, 2) and
        SvgValidator.direct_rgb?(width, height)

    # New wrappers may still load the published 0.51.0 native library.
    case native && engine.render_rgb(source, settings) do
      unavailable when unavailable in [false, {:error, :rgb_unavailable}] ->
        with {:ok, png} <- SvgValidator.conversion_result(engine.render(source, settings)) do
          # Admission already charged all four channels, including opaque images.
          PngDecoder.decode(png, HtmlValidator.new_image_budget(), false)
        end

      result ->
        with {:ok, data, alpha} <- SvgValidator.rgb_result(result, width, height) do
          header = %{width_px: width, height_px: height, colors: 3, output_depth: 8, stride: 4}
          {:ok, PngDecoder.image(header, data, alpha)}
        end
    end
  end
end
