defmodule NativeElixirPdfUtilities.Validators.RenderGraphicsValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Pdf.Reader

  alias NativeElixirPdfUtilities.Validators.{
    ComparisonArtworkValidator,
    PdfValidator,
    TextValidator
  }

  @segments %{"m" => 2, "l" => 2, "c" => 6, "v" => 4, "y" => 4, "re" => 4, "h" => 0}
  @paint ~w(S s f F f* B B* b b* n)
  @colors %{"g" => 1, "G" => 1, "rg" => 3, "RG" => 3, "k" => 4, "K" => 4}
  @spaces %{"DeviceGray" => 1, "DeviceRGB" => 3, "DeviceCMYK" => 4}
  @modes ~w(Normal Multiply Screen Overlay Darken Lighten ColorDodge ColorBurn HardLight SoftLight Difference Exclusion Hue Saturation Color Luminosity)
  @line_keys %{"w" => "LW", "J" => "LC", "j" => "LJ", "M" => "ML", "i" => "FL"}

  @doc false
  @spec prepare(map(), map(), map(), map()) ::
          {:ok, tuple()} | {:error, Diagnostics.detailed_error()}
  def prepare(%{operator: op, operands: args} = instruction, graphics, path, context) do
    page = context.page

    cond do
      op in @paint and args == [] ->
        {:ok, {:paint, op}}

      op in @paint or path.clip != nil ->
        invalid(page, "expected a path ending operator without operands")

      op in ["W", "W*"] and args == [] ->
        {:ok, {:clip, if(op == "W*", do: "evenodd", else: "nonzero")}}

      is_map_key(@segments, op) ->
        if path.current == nil and op not in ["m", "re"] do
          invalid(page, "#{op} requires a current point")
        else
          with {:ok, points} <-
                 ComparisonArtworkValidator.numbers(instruction, @segments[op], page) do
            {:ok, {:segment, op, points}}
          end
        end

      op == "cm" and path.current == nil ->
        with {:ok, matrix} <- TextValidator.compose_matrix(args, graphics.matrix, page, op),
             :ok <- PdfValidator.validate_geometry_numbers(matrix) do
          {:ok, {:state, %{graphics | matrix: matrix}}}
        end

      op in ["cs", "CS"] ->
        with [{:name, name}] <- args,
             {:ok, count} <- components(context, name) do
          {:ok, {:color, op == "cs", count, [0, 0, 0]}}
        else
          {:error, _} = error -> error
          _ -> invalid(page, "#{op} requires a color space name")
        end

      is_map_key(@colors, op) or op in ~w(sc SC scn SCN) ->
        fill? = op in ~w(g rg k sc scn)
        space = if fill?, do: graphics.fill_components, else: graphics.stroke_components
        count = Map.get(@colors, op, space)

        with {:ok, values} <- ComparisonArtworkValidator.numbers(instruction, count, page) do
          {:ok, {:color, fill?, count, values}}
        end

      true ->
        with {:ok, state} <- state(instruction, graphics, context) do
          {:ok, {:state, state}}
        end
    end
  end

  @doc false
  @spec components(map(), binary()) ::
          {:ok, pos_integer()} | {:error, Diagnostics.detailed_error()}
  def components(context, name) do
    cond do
      Map.has_key?(@spaces, name) ->
        {:ok, @spaces[name]}

      name == "Pattern" ->
        unsupported(context.page, "pattern color spaces")

      true ->
        doc = context.document

        with {:ok, value} <- Reader.fetch(doc, context.resources["ColorSpace"], name),
             {:ok, resolved} <- Reader.resolve(doc, value) do
          case resolved do
            {:name, key} when is_map_key(@spaces, key) -> {:ok, @spaces[key]}
            _ -> unsupported(context.page, "color space /#{name}")
          end
        end
    end
  end

  defp state(%{operator: op, operands: args} = instruction, graphics, context) do
    page = context.page

    case {op, args} do
      {"gs", [{:name, name}]} ->
        doc = context.document

        with {:ok, reference} <- Reader.fetch(doc, context.resources["ExtGState"], name),
             {:ok, attributes} <- Reader.dictionary(doc, reference) do
          PdfValidator.charge_reader_budget(:max_work, map_size(attributes))

          Enum.reduce_while(attributes, {:ok, graphics}, fn {key, value}, {:ok, state} ->
            with {:ok, resolved} <- Reader.resolve(doc, value),
                 true <- not is_number(resolved) or PdfValidator.valid_number?(resolved),
                 {:ok, updated} <- parameter(key, resolved, state, page) do
              {:cont, {:ok, updated}}
            else
              false ->
                {:halt, invalid(page, "graphics state /#{key} exceeds max_numeric_magnitude")}

              error ->
                {:halt, error}
            end
          end)
        end

      {op, _} when is_map_key(@line_keys, op) ->
        with {:ok, [value]} <- ComparisonArtworkValidator.numbers(instruction, 1, page) do
          parameter(@line_keys[op], value, graphics, page)
        end

      {"d", [{:array, pattern}, phase]} ->
        with {:ok, lengths} <- TextValidator.numbers(pattern, length(pattern)),
             {:ok, offset} <- TextValidator.number(phase) do
          parameter("D", [lengths, offset], graphics, page)
        else
          :error -> invalid(page, "dash lengths and phase must be numbers")
        end

      {"ri", [{:name, _}]} ->
        {:ok, graphics}

      {op, _} when op in ~w(W W* d ri cm) ->
        invalid(page, "invalid operands or path state for #{op}")

      _ ->
        unsupported(page, "graphics operator #{op}")
    end
  end

  defp parameter(key, value, state, page) do
    case {key, value} do
      {"LW", width} when is_number(width) and width >= 0 ->
        {:ok, %{state | width: width}}

      {"LC", cap} when cap == 0 or cap == 1 or cap == 2 ->
        {:ok, %{state | cap: elem({"butt", "round", "square"}, trunc(cap))}}

      {"LJ", join} when join == 0 or join == 1 or join == 2 ->
        {:ok, %{state | join: elem({"miter", "round", "bevel"}, trunc(join))}}

      {"ML", miter} when is_number(miter) and miter >= 1 ->
        {:ok, %{state | miter: miter}}

      {"D", [lengths, phase]} when is_list(lengths) ->
        PdfValidator.charge_reader_budget(:max_work, length(lengths))

        if PdfValidator.valid_number?(phase) and phase >= 0 and
             Enum.all?(lengths, &(PdfValidator.valid_number?(&1) and &1 >= 0)) and
             (lengths == [] or Enum.any?(lengths, &(&1 > 0))) do
          {:ok, %{state | dash: {lengths, phase}}}
        else
          invalid(
            page,
            "dash lengths and phase must be nonnegative and the pattern cannot be all zero"
          )
        end

      {"ca", alpha} when is_number(alpha) and alpha >= 0 and alpha <= 1 ->
        {:ok, %{state | fill_opacity: alpha}}

      {"CA", alpha} when is_number(alpha) and alpha >= 0 and alpha <= 1 ->
        {:ok, %{state | stroke_opacity: alpha}}

      {"BM", {:name, mode}} when mode in @modes ->
        {:ok, %{state | blend: mode |> Macro.underscore() |> String.replace("_", "-")}}

      {"Type", {:name, "ExtGState"}} ->
        {:ok, state}

      {"RI", {:name, _}} ->
        {:ok, state}

      {"FL", flatness} when is_number(flatness) and flatness >= 0 and flatness <= 100 ->
        {:ok, state}

      {"SA", adjust} when is_boolean(adjust) ->
        {:ok, state}

      {"SMask", {:name, "None"}} ->
        {:ok, state}

      {key, false} when key in ~w(AIS OP op) ->
        {:ok, state}

      {"OPM", mode} when mode in [0, 1] ->
        {:ok, state}

      {"TK", true} ->
        {:ok, state}

      {key, _} when key in ~w(LW LC LJ ML D ca CA Type FL SA RI) ->
        invalid(page, "invalid graphics state value for /#{key}")

      _ ->
        unsupported(page, "graphics state parameter /#{key}")
    end
  end

  defp invalid(page, message),
    do: Diagnostics.error(:content, :invalid_pdf_input, message, source: "page #{page}")

  defp unsupported(page, feature),
    do:
      Diagnostics.error(:content, :unsupported_pdf_feature, "cannot render #{feature}",
        source: "page #{page}"
      )
end
