defmodule NativeElixirPdfUtilities.Validators.IccProfileValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Validators.ResourceBudgetValidator

  @components %{"GRAY" => 1, "RGB " => 3, "CMYK" => 4}
  @matrix_tags ~w(rXYZ gXYZ bXYZ)
  @rgb_curves ~w(rTRC gTRC bTRC)

  @doc "Validates an authored output-intent profile and returns its component count."
  @spec validate(binary()) :: {:ok, 1 | 3 | 4} | {:error, Diagnostics.detailed_error()}
  def validate(bytes) do
    case bytes do
      <<size::32, _::binary-size(4), version, _::binary-size(3), class::binary-size(4),
        colour::binary-size(4), pcs::binary-size(4), _::binary-size(12), "acsp",
        _::binary-size(88), count::32, table::binary>>
      when size == byte_size(bytes) and version in [2, 4] and
             class in ["scnr", "mntr", "prtr", "spac"] and pcs in ["XYZ ", "Lab "] and
             is_map_key(@components, colour) and count > 0 and
             count <= div(byte_size(table), 12) ->
        entries = binary_part(table, 0, count * 12)
        components = Map.fetch!(@components, colour)

        with :ok <- ResourceBudgetValidator.reserve(:max_work, count, :output_intent),
             {:ok, tags} <- read_tags(entries, bytes, 132 + count * 12, %{}),
             :ok <- required_tags(tags, version, class, pcs, components) do
          {:ok, components}
        end

      _ ->
        error("expected a supported Gray, RGB or CMYK ICC output profile")
    end
  end

  defp read_tags(entries, bytes, start, tags) do
    case entries do
      <<>> ->
        {:ok, tags}

      <<tag::binary-size(4), offset::32, length::32, rest::binary>> ->
        if offset >= start and rem(offset, 4) == 0 and length >= 8 and
             offset + length <= byte_size(bytes) and not Map.has_key?(tags, tag) do
          read_tags(rest, bytes, start, Map.put(tags, tag, binary_part(bytes, offset, length)))
        else
          error("ICC output profile has a malformed tag table")
        end
    end
  end

  # ICC.1 sections 8.2 through 8.7 and Annex G. A LUT-based profile used for
  # output must also supply the PCS-to-device direction.
  defp required_tags(tags, version, class, pcs, components) do
    common = %{
      "desc" => if(version == 4, do: {"mluc", 16}, else: {"desc", 12}),
      "cprt" => if(version == 4, do: {"mluc", 16}, else: {"text", 9}),
      "wtpt" => {"XYZ ", 20}
    }

    with :ok <- check_tags(tags, common) do
      cond do
        components == 1 and class != "spac" ->
          check_tags(tags, %{"kTRC" => :curve})

        components == 3 and class in ["scnr", "mntr"] and pcs == "XYZ " and
            not (Map.has_key?(tags, "A2B0") and Map.has_key?(tags, "B2A0")) ->
          matrix = Map.new(@matrix_tags, &{&1, {"XYZ ", 20}})
          curves = Map.new(@rgb_curves, &{&1, :curve})

          with :ok <- check_tags(tags, Map.merge(matrix, curves)) do
            if invertible_matrix?(tags),
              do: :ok,
              else: error("ICC output profile has a singular RGB colorant matrix")
          end

        true ->
          intents = if class == "prtr", do: 0..2, else: 0..0

          transforms =
            Map.new(
              for intent <- intents,
                  {key, shape} <- [
                    {"A2B", {:lut, "mAB ", components, 3}},
                    {"B2A", {:lut, "mBA ", 3, components}}
                  ],
                  do: {key <> Integer.to_string(intent), shape}
            )

          transforms =
            if class == "prtr",
              do: Map.put(transforms, "gamt", {:lut, "mBA ", 3, 1}),
              else: transforms

          check_tags(tags, transforms)
      end
    end
  end

  defp invertible_matrix?(tags) do
    [[a, d, g], [b, e, h], [c, f, i]] =
      Enum.map(@matrix_tags, fn tag ->
        <<"XYZ ", 0::32, x::signed-32, y::signed-32, z::signed-32, _::binary>> = tags[tag]
        [x, y, z]
      end)

    a * (e * i - f * h) - b * (d * i - f * g) + c * (d * h - e * g) != 0
  end

  defp check_tags(tags, required) do
    case Enum.find(Enum.sort(required), fn {tag, shape} -> not valid_tag?(tags[tag], shape) end) do
      nil -> :ok
      {tag, _} -> error("ICC output profile requires a usable #{tag} tag")
    end
  end

  defp valid_tag?(data, shape) do
    case {shape, data} do
      {{type, size}, <<type::binary-size(4), 0::32, _::binary>>} ->
        byte_size(data) >= size

      {:curve, _} ->
        is_integer(curve_size(data))

      {{:lut, _, input, output},
       <<"mft1", 0::32, input, output, grid, 0, _::binary-size(36), samples::binary>>}
      when grid >= 2 ->
        byte_size(samples) >= 256 * (input + output) + Integer.pow(grid, input) * output

      {{:lut, _, input, output},
       <<"mft2", 0::32, input, output, grid, 0, _::binary-size(36), in_entries::16,
         out_entries::16, samples::binary>>}
      when grid >= 2 and in_entries in 2..4096 and out_entries in 2..4096 ->
        byte_size(samples) >=
          2 * (input * in_entries + Integer.pow(grid, input) * output + output * out_entries)

      {{:lut, type, input, output},
       <<type::binary-size(4), 0::32, input, output, 0::16, b::32, matrix::32, m::32, clut::32,
         a::32, _::binary>>} ->
        size = byte_size(data)
        other_offsets = [b, matrix, m, a]

        b >= 32 and (input == output or clut != 0) and
          Enum.all?(
            [clut | other_offsets],
            &(&1 == 0 or (&1 >= 32 and rem(&1, 4) == 0 and &1 + 8 <= size))
          ) and
          (clut == 0 or
             (clut not in other_offsets and clut_fits?(data, clut, other_offsets, input, output))) and
          curves_fit?(binary_part(data, b, size - b), if(type == "mAB ", do: output, else: input))

      _ ->
        false
    end
  end

  defp clut_fits?(tag, offset, other_offsets, input, output) do
    # ICC.1 Tables 46 and 48. Another element's bytes cannot supply CLUT samples.
    finish =
      Enum.reduce(other_offsets, byte_size(tag), fn other, finish ->
        if other > offset, do: min(other, finish), else: finish
      end)

    unused_bits = (16 - input) * 8

    case binary_part(tag, offset, finish - offset) do
      <<grid::binary-size(^input), 0::size(^unused_bits), precision, 0::24, samples::binary>>
      when precision in [1, 2] ->
        dimensions = :binary.bin_to_list(grid)
        length = Enum.product(dimensions) * output * precision
        padding_bits = Integer.mod(-length, 4) * 8

        Enum.all?(dimensions, &(&1 >= 2)) and
          (byte_size(samples) == length or
             match?(<<_::binary-size(^length), 0::size(^padding_bits)>>, samples))

      _ ->
        false
    end
  end

  defp curves_fit?(data, count) do
    Enum.reduce_while(1..count, 0, fn index, offset ->
      with <<_::binary-size(^offset), curve::binary>> <- data,
           length when is_integer(length) <- curve_size(curve) do
        if index == count,
          do: {:halt, true},
          else: {:cont, offset + length + Integer.mod(-length, 4)}
      else
        _ -> {:halt, false}
      end
    end)
  end

  defp curve_size(data) do
    case data do
      <<"curv", 0::32, count::32, samples::binary>> when byte_size(samples) >= count * 2 ->
        12 + count * 2

      <<"para", 0::32, function::16, 0::16, parameters::binary>> when function in 0..4 ->
        size = 4 * elem({1, 3, 4, 5, 7}, function)
        if byte_size(parameters) >= size, do: 12 + size

      _ ->
        nil
    end
  end

  defp error(message), do: Diagnostics.error(:output_intent, :invalid_options, message)
end
