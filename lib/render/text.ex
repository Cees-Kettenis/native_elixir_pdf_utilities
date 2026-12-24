defmodule NativeElixirPdfUtilities.Render.Text do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Render.Glyph
  alias NativeElixirPdfUtilities.Validators.{PdfValidator, RenderFontValidator, TextValidator}

  @identity [1.0, 0.0, 0.0, 1.0, 0.0, 0.0]
  @properties %{
    "Tc" => :char_spacing,
    "Tw" => :word_spacing,
    "Tz" => :horizontal_scale,
    "Ts" => :rise,
    "TL" => :leading
  }

  @doc false
  @spec new() :: map()
  def new do
    %{
      font: nil,
      font_size: 0.0,
      horizontal_scale: 100.0,
      rise: 0.0,
      leading: 0.0,
      char_spacing: 0.0,
      word_spacing: 0.0,
      mode: 0,
      text_matrix: @identity,
      line_matrix: @identity
    }
  end

  @doc false
  @spec execute(TextValidator.instruction(), map(), map(), map()) ::
          {:ok, map(), [iodata() | Glyph.mask()]} | {:error, Diagnostics.detailed_error()}
  def execute(instruction, state, graphics, context) do
    page = context.page

    case {instruction.operator, instruction.operands} do
      {"BT", []} ->
        {:ok, %{state | text_matrix: @identity, line_matrix: @identity}, []}

      {"ET", []} ->
        {:ok, state, []}

      {"Tf", [{:name, name}, size]} ->
        with {:ok, font} <- RenderFontValidator.prepare(context, name) do
          {:ok, %{state | font: font, font_size: size}, []}
        end

      {"Tm", matrix} ->
        {:ok, %{state | text_matrix: matrix, line_matrix: matrix}, []}

      {operator, [value]} when is_map_key(@properties, operator) ->
        {:ok, Map.replace!(state, @properties[operator], value), []}

      {"Tr", [mode]} ->
        with :ok <- RenderFontValidator.mode(mode, page), do: {:ok, %{state | mode: mode}, []}

      {operator, [x, y]} when operator in ["Td", "TD"] ->
        state = if operator == "TD", do: %{state | leading: -y}, else: state
        move_line(state, x, y, page, operator)

      {"T*", []} ->
        move_line(state, 0.0, -state.leading, page, "T*")

      {"Tj", [string]} ->
        show([string], state, graphics, page)

      {"TJ", [{:array, values}]} ->
        show(values, state, graphics, page)

      {operator, args} when operator in ["'", "\""] ->
        {state, string} =
          case args do
            [string] -> {state, string}
            [word, char, string] -> {%{state | word_spacing: word, char_spacing: char}, string}
          end

        with {:ok, state, []} <- move_line(state, 0.0, -state.leading, page, operator) do
          show([string], state, graphics, page)
        end
    end
  end

  defp move_line(state, x, y, page, operator) do
    with {:ok, matrix} <- TextValidator.translate_matrix(state.line_matrix, x, y, page, operator) do
      {:ok, %{state | line_matrix: matrix, text_matrix: matrix}, []}
    end
  end

  defp show(values, state, graphics, page) do
    Enum.reduce_while(values, {:ok, state, []}, fn value, {:ok, current, svg} ->
      result =
        case TextValidator.number(value) do
          {:ok, adjustment} ->
            with {:ok, matrix} <- TextValidator.adjust_text_matrix(current, adjustment, page) do
              {:ok, %{current | text_matrix: matrix}, svg}
            end

          :error ->
            glyphs(elem(value, 1), current, graphics, page, svg)
        end

      case result do
        {:ok, _, _} -> {:cont, result}
        error -> {:halt, error}
      end
    end)
    |> case do
      {:ok, current, svg} -> {:ok, current, Enum.reverse(svg)}
      error -> error
    end
  end

  defp glyphs(bytes, state, graphics, page, svg) do
    if bytes == "" do
      {:ok, state, svg}
    else
      with {:ok, gid, advance, x, y, code, rest} <-
             RenderFontValidator.glyph(state.font, bytes, page),
           {:ok, painted} <- paint(state, graphics, gid, x, y, page) do
        spacing = state.char_spacing + if(code == <<32>>, do: state.word_spacing, else: 0)
        delta = advance * state.font_size / 1000 + spacing

        {dx, dy} =
          if state.font.vertical, do: {0, delta}, else: {delta * state.horizontal_scale / 100, 0}

        with {:ok, matrix} <-
               TextValidator.translate_matrix(state.text_matrix, dx, dy, page, "Tj") do
          glyphs(rest, %{state | text_matrix: matrix}, graphics, page, [painted | svg])
        end
      end
    end
  end

  defp paint(state, graphics, gid, x, y, page) do
    if state.mode == 3 or state.font_size == 0 or state.horizontal_scale == 0 do
      {:ok, []}
    else
      # Font design coordinates and PDF text space both use positive-up axes.
      # The enclosing page owns the final inversion into SVG viewport space.
      scale = state.font_size / state.font.face.units_per_em
      horizontal = state.horizontal_scale / 100

      local = [
        scale * horizontal,
        0,
        0,
        scale,
        -x / 1000 * state.font_size * horizontal,
        state.rise - y / 1000 * state.font_size
      ]

      with {:ok, matrix} <- TextValidator.compose_matrix(local, state.text_matrix, page, "Tj"),
           :ok <- PdfValidator.validate_geometry_numbers(matrix),
           {:ok, id, path} <- RenderFontValidator.outline(state.font, gid, page) do
        {:ok, Glyph.draw(id, path, matrix, state, graphics, scale)}
      else
        :blank -> {:ok, []}
        error -> error
      end
    end
  end
end
