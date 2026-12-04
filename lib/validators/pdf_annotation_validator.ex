defmodule NativeElixirPdfUtilities.Validators.PdfAnnotationValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.{Diagnostics, Limits}
  alias NativeElixirPdfUtilities.Validators.AttachmentValidator
  alias NativeElixirPdfUtilities.Validators.PdfValidator
  alias NativeElixirPdfUtilities.Validators.PdfVersionValidator

  @type point :: {number(), number()}
  @point_scale 10_000
  @subdivision 8
  @text_keys ~w(Contents NM M T Subj RC DS State StateModel OverlayText TU TM)
  @pdf20_annotation_keys ~w(BM Lang ca)

  @doc "Checks target-version requirements on annotations that survive a rebuild."
  @spec validate_for_target(
          PdfValidator.document(),
          [{PdfValidator.ref(), pos_integer(), map()}],
          PdfVersionValidator.version() | nil,
          PdfVersionValidator.target(),
          keyword()
        ) :: :ok | {:error, Diagnostics.detailed_error()}
  def validate_for_target(document, pages, source_version, target, opts) do
    case {source_version, target} do
      {{2, 0}, {2, 0}} ->
        validate_annotations(document, pages, target, &validate_appearance/4, opts)

      {source, {1, 7}} ->
        validate_annotations(
          document,
          pages,
          target,
          fn document, annotation, number, opts ->
            with :ok <- validate_pdf20_entries(document, annotation, number, target, opts) do
              if source == {2, 0},
                do: validate_text_encoding(document, annotation, number, target, opts),
                else: :ok
            end
          end,
          opts
        )

      {_, {2, 0}} ->
        validate_annotations(
          document,
          pages,
          target,
          fn document, annotation, number, opts ->
            with :ok <- validate_text_encoding(document, annotation, number, target, opts) do
              validate_appearance(document, annotation, number, opts)
            end
          end,
          opts
        )
    end
  end

  defp validate_annotations(document, pages, target, validate, opts) do
    PdfValidator.with_reader_budget(fn ->
      PdfValidator.with_reference_resolution(opts, fn opts ->
        Enum.reduce_while(pages, :ok, fn {_ref, number, page}, :ok ->
          with :ok <- validate_tabs(document, page, number, target, opts),
               {:ok, annotations} <- PdfValidator.resolve(document, page["Annots"], opts),
               :ok <-
                 validate_page_annotations(document, annotations || [], number, validate, opts) do
            {:cont, :ok}
          else
            {:error, _} = error -> {:halt, error}
          end
        end)
      end)
    end)
  end

  defp validate_tabs(document, page, number, target, opts) do
    # ISO 32000-1 Table 30 supports R, C and S in base PDF 1.7.
    if target == {1, 7} and Map.has_key?(page, "Tabs") do
      with {:ok, mode} <- PdfValidator.resolve(document, page["Tabs"], opts) do
        case mode do
          {:name, order} when order in ["A", "W"] ->
            PdfVersionValidator.require_version(
              target,
              {2, 0},
              "source page #{number} /Tabs /#{order} in base PDF",
              opts
            )

          _ ->
            :ok
        end
      end
    else
      :ok
    end
  end

  defp validate_page_annotations(document, annotations, number, validate, opts) do
    if is_list(annotations) do
      Enum.reduce_while(annotations, :ok, fn entry, :ok ->
        PdfValidator.charge_reader_budget(:max_work, 1)

        with {:ok, annotation} <- PdfValidator.dictionary(document, entry, opts),
             :ok <- validate.(document, annotation, number, opts) do
          {:cont, :ok}
        else
          {:error, _} = error -> {:halt, error}
        end
      end)
    else
      Diagnostics.error(
        :annotations,
        :invalid_pdf_input,
        "page #{number} /Annots must be an array",
        opts
      )
    end
  end

  defp validate_pdf20_entries(document, annotation, number, target, opts) do
    # /Path is versioned on these three annotation subtypes. The same key
    # on a private annotation does not establish a PDF 2.0 dependency.
    subtype = if Map.has_key?(annotation, "Path"), do: annotation["Subtype"]

    with {:ok, subtype} <- PdfValidator.resolve(document, subtype, opts) do
      keys =
        if subtype in [{:name, "Ink"}, {:name, "Polygon"}, {:name, "PolyLine"}],
          do: ["Path" | @pdf20_annotation_keys],
          else: @pdf20_annotation_keys

      annotation
      |> Map.take(keys)
      |> Enum.reduce_while(:ok, fn {key, value}, :ok ->
        case PdfValidator.resolve(document, value, opts) do
          {:ok, nil} ->
            {:cont, :ok}

          {:ok, _value} ->
            {:halt,
             PdfVersionValidator.require_version(
               target,
               {2, 0},
               "source page #{number} annotation /#{key}",
               opts
             )}

          error ->
            {:halt, error}
        end
      end)
    end
  end

  defp validate_text_encoding(document, annotation, number, target, opts) do
    with {:ok, subtype} <- PdfValidator.resolve(document, annotation["Subtype"], opts),
         label = "source page #{number} #{annotation_label(subtype)} annotation",
         :ok <-
           validate_text_strings(document, Map.take(annotation, @text_keys), label, target, opts) do
      case subtype do
        {:name, "Widget"} ->
          with {:ok, mk} <- PdfValidator.resolve(document, annotation["MK"], opts) do
            captions = if is_map(mk), do: Map.take(mk, ~w(CA RC AC)), else: %{}
            validate_text_strings(document, captions, label <> " /MK", target, opts)
          end

        {:name, "FileAttachment"} when target == {2, 0} ->
          AttachmentValidator.validate_file_spec_text(
            document,
            annotation["FS"],
            label <> " /FS",
            opts
          )

        _ ->
          :ok
      end
    end
  end

  defp validate_text_strings(document, entries, label, target, opts) do
    # ISO 32000-2, 7.9.2.2. The UTF-8 BOM selects a PDF 2.0 text string.
    # The same bytes in an older source can be ordinary PDFDocEncoding.
    Enum.reduce_while(entries, :ok, fn {key, value}, :ok ->
      case PdfValidator.resolve(document, value, opts) do
        {:ok, {kind, <<0xEF, 0xBB, 0xBF, _::binary>>}} when kind in [:hex, :string] ->
          field = "#{label} /#{key}"

          error =
            case target do
              {1, 7} ->
                PdfVersionValidator.require_version(
                  target,
                  {2, 0},
                  "#{field} encoded as UTF-8",
                  opts
                )

              {2, 0} ->
                Diagnostics.error(
                  :version,
                  :unsupported_pdf_feature,
                  "#{field} begins with PDFDocEncoding bytes that PDF 2.0 interprets as a UTF-8 marker",
                  opts
                )
            end

          {:halt, error}

        {:ok, _value} ->
          {:cont, :ok}

        {:error, _} = error ->
          {:halt, error}
      end
    end)
  end

  @doc false
  @spec validate_appearance(PdfValidator.document(), map(), pos_integer(), keyword()) ::
          :ok | {:error, Diagnostics.detailed_error()}
  def validate_appearance(document, annotation, number, opts) do
    # ISO 32000-2, Table 166. Both dimensions must collapse for the Rect exception.
    with {:ok, subtype} <- PdfValidator.resolve(document, annotation["Subtype"], opts) do
      rectangle = PdfValidator.number_array(document, annotation["Rect"], 4, opts)

      cond do
        match?({:error, {:resource_limit_exceeded, _}}, rectangle) ->
          rectangle

        true ->
          optional =
            subtype in [{:name, "Link"}, {:name, "Popup"}, {:name, "Projection"}] or
              match?({:ok, [x1, y1, x2, y2]} when x1 == x2 and y1 == y2, rectangle)

          validate_appearance_dictionary(document, annotation, subtype, number, optional, opts)
      end
    end
  end

  defp validate_appearance_dictionary(document, annotation, subtype, number, optional, opts) do
    result =
      case PdfValidator.resolve(document, annotation["AP"], opts) do
        {:ok, nil} when optional ->
          :ok

        {:ok, ap} when is_map(ap) ->
          # ISO 32000-2, Tables 166 and 170. AS applies to every appearance
          # subdictionary. Absent rollover and down appearances default to N.
          Enum.reduce_while(~w(N R D), :ok, fn key, :ok ->
            value = ap[key]

            if not is_nil(value) or key == "N" do
              case validate_appearance_entry(document, value, annotation, subtype, key, opts) do
                :ok -> {:cont, :ok}
                failure -> {:halt, {" /#{key}", failure}}
              end
            else
              {:cont, :ok}
            end
          end)

        failure ->
          {"", failure}
      end

    case result do
      :ok ->
        :ok

      {_, {:error, {:resource_limit_exceeded, _}} = error} ->
        error

      {entry, _} ->
        Diagnostics.error(
          :version,
          :unsupported_pdf_feature,
          "source page #{number} #{annotation_label(subtype)} annotation requires a usable /AP#{entry} for PDF 2.0, including its /AS state when applicable",
          opts
        )
    end
  end

  defp annotation_label(subtype) do
    case subtype do
      {:name, name} -> "/#{name}"
      _ -> "unknown subtype"
    end
  end

  defp validate_appearance_entry(document, value, annotation, subtype, key, opts) do
    case PdfValidator.validate_stream(document, value, opts) do
      {:ok, stream} ->
        validate_appearance_form(document, stream.dictionary, opts)

      {:error, {:resource_limit_exceeded, _}} = error ->
        error

      {:error, _} ->
        case PdfValidator.resolve(document, value, opts) do
          {:ok, nil} when key != "N" ->
            :ok

          {:ok, states} when is_map(states) ->
            validate_appearance_state(document, states, annotation, subtype, opts)

          failure ->
            failure
        end
    end
  end

  defp validate_appearance_state(document, states, annotation, subtype, opts) do
    with {:ok, {:name, selected}} <- PdfValidator.resolve(document, annotation["AS"], opts) do
      ref = states[selected]

      if selected == "Off" and subtype == {:name, "Widget"} do
        with {:ok, off} <- PdfValidator.resolve(document, ref, opts) do
          if is_nil(off) do
            validate_radio_off_state(document, Map.delete(states, "Off"), annotation, opts)
          else
            validate_appearance_stream(document, ref, opts)
          end
        end
      else
        validate_appearance_stream(document, ref, opts)
      end
    end
  end

  defp validate_radio_off_state(document, states, annotation, opts) do
    # ISO 32000-2, 12.7.5.2.4. Only radio widgets may omit their off appearance.
    with true <- radio_widget?(document, annotation, {nil, nil}, Limits.get(:max_depth), opts) do
      Enum.reduce_while(states, :missing, fn {_name, ref}, :missing ->
        case validate_appearance_stream(document, ref, opts) do
          :ok -> {:halt, :ok}
          {:error, {:resource_limit_exceeded, _}} = error -> {:halt, error}
          _ -> {:cont, :missing}
        end
      end)
    end
  end

  defp radio_widget?(document, field, {type, flags}, remaining, opts) do
    with {:ok, type} <- PdfValidator.resolve(document, type || field["FT"], opts),
         {:ok, flags} <- PdfValidator.resolve(document, flags || field["Ff"], opts) do
      case {type, flags, field["Parent"]} do
        {{:name, "Btn"}, flags, _} when is_integer(flags) and flags >= 0 ->
          # Table 229. Radio bit set and pushbutton bit clear.
          Bitwise.band(flags, 32_768 + 65_536) == 32_768

        {type, flags, {:ref, _} = ref} when remaining > 0 and (is_nil(type) or is_nil(flags)) ->
          with {:ok, parent} <- PdfValidator.dictionary(document, ref, opts) do
            radio_widget?(document, parent, {type, flags}, remaining - 1, opts)
          end

        _ ->
          false
      end
    end
  end

  defp validate_appearance_stream(document, ref, opts) do
    with {:ok, stream} <- PdfValidator.validate_stream(document, ref, opts) do
      validate_appearance_form(document, stream.dictionary, opts)
    end
  end

  defp validate_appearance_form(document, dictionary, opts) do
    # ISO 32000-2, 12.5.5 and 8.10. An appearance stream is a Form XObject.
    with {:ok, {:name, "Form"}} <- PdfValidator.resolve(document, dictionary["Subtype"], opts),
         {:ok, _bbox} <- PdfValidator.number_array(document, dictionary["BBox"], 4, opts) do
      :ok
    end
  end

  @doc "Prepares clipped link polygons in the PDF Link QuadPoints order."
  @spec prepare_link_quads([[point()]], tuple(), PdfVersionValidator.version()) ::
          {:ok, [number()]} | {:error, Diagnostics.detailed_error()}
  def prepare_link_quads(polygons, rect, target) do
    # ISO 32000-1 and -2, 12.5.6.5: CCW vertices with the bottom edge first.
    with :ok <- PdfVersionValidator.require_version(target, {1, 6}, "link /QuadPoints") do
      {left, bottom, right, top} = rect
      bounds = {grid(left), grid(bottom), grid(right), grid(top)}
      quads = Enum.flat_map(polygons, &prepare_polygon/1)

      if Enum.all?(quads, fn quad -> Enum.all?(quad, &inside?(&1, bounds)) end) do
        numbers =
          for quad <- quads,
              {x, y} <- bottom_edge_first(quad),
              n <- [x, y],
              do: n / (@point_scale * @subdivision)

        {:ok, numbers}
      else
        Diagnostics.error(:geometry, :invalid_pdf_input, "link /QuadPoints lie outside /Rect")
      end
    end
  end

  defp grid(value) do
    round(Float.round(value * 1.0, 4) * @point_scale) * @subdivision
  end

  defp inside?({x, y}, {left, bottom, right, top}) do
    left <= x and x <= right and bottom <= y and y <= top
  end

  defp prepare_polygon(polygon) do
    points = polygon |> Enum.map(fn {x, y} -> {grid(x), grid(y)} end) |> Enum.uniq()

    points =
      points
      |> Enum.zip(Enum.drop(points, 1) ++ Enum.take(points, 1))
      |> Enum.zip(Enum.drop(points, 2) ++ Enum.take(points, 2))
      |> Enum.flat_map(fn {{a, b}, c} -> if cross(a, b, c) == 0, do: [], else: [b] end)

    case points do
      [a, b, c] ->
        if cross(a, b, c) > 0, do: split_triangle(a, b, c), else: split_triangle(a, c, b)

      [a, b, c, d] ->
        if cross(a, b, c) > 0, do: [[a, b, c, d]], else: [[a, d, c, b]]

      _ ->
        []
    end
  end

  # A clipped tip can be triangular. Its edge midpoints and an interior point
  # partition the exact area into three quads with four distinct vertices each.
  # Dyadic barycentric weights below one half keep all three quads convex.
  defp split_triangle({ax, ay} = a, {bx, by} = b, {cx, cy} = c) do
    ab = {div(ax + bx, 2), div(ay + by, 2)}
    bc = {div(bx + cx, 2), div(by + cy, 2)}
    ca = {div(cx + ax, 2), div(cy + ay, 2)}
    center = {div(2 * ax + 3 * bx + 3 * cx, 8), div(2 * ay + 3 * by + 3 * cy, 8)}

    [[a, ab, center, ca], [b, bc, center, ab], [c, ca, center, bc]]
  end

  defp cross({x, y}, {a, b}, {c, d}), do: (a - x) * (d - y) - (b - y) * (c - x)

  defp bottom_edge_first(points) do
    {_edge, index} =
      points
      |> Enum.zip(tl(points) ++ [hd(points)])
      |> Enum.with_index()
      |> Enum.min_by(fn {{{x, y}, {a, b}}, _index} -> {y + b, x + a} end)

    {before, after_edge} = Enum.split(points, index)
    after_edge ++ before
  end
end
