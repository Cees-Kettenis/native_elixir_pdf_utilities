defmodule NativeElixirPdfUtilities.Validators.AttachmentKeyValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.Pdf.InfoCodec
  alias NativeElixirPdfUtilities.Validators.PdfVersionValidator

  @type keys :: %{optional(String.t()) => binary()}

  @doc "Whether ordering the decoded lookup names also orders their raw byte strings."
  @spec ordered?(Enumerable.t()) :: boolean()
  def ordered?(entries) do
    entries |> Enum.sort() |> ordered_bytes?()
  end

  @doc """
  Chooses lookup-key bytes for readers that search by decoded name. Existing
  bindings in `fixed` retain their bytes. When both orders cannot agree, the
  writer can still emit the original keys in PDF name-tree byte order.
  """
  @spec encodings(keys(), keys(), PdfVersionValidator.target()) :: keys()
  def encodings(keys, fixed, target) do
    sorted = Enum.sort(keys)

    if ordered_bytes?(sorted) do
      keys
    else
      # The smallest eligible key leaves the widest possible choice for every
      # later name, including keys that must keep a particular encoding.
      Enum.reduce_while(sorted, {keys, nil}, fn {name, key}, {planned, previous} ->
        choices =
          if Map.has_key?(fixed, name) do
            [key]
          else
            utf16 = <<0xFE, 0xFF>> <> :unicode.characters_to_binary(name, :utf8, {:utf16, :big})

            [
              key,
              elem(InfoCodec.encode_text(name, target), 1),
              elem(InfoCodec.encode_text(name), 1),
              utf16
            ]
          end

        case choices |> Enum.sort() |> Enum.find(&(is_nil(previous) or &1 > previous)) do
          nil -> {:halt, {keys, nil}}
          next -> {:cont, {Map.put(planned, name, next), next}}
        end
      end)
      |> elem(0)
    end
  end

  defp ordered_bytes?(sorted_names) do
    bytes = Enum.map(sorted_names, &elem(&1, 1))
    bytes == Enum.sort(bytes)
  end
end
