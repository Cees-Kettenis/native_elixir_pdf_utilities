defmodule NativeElixirPdfUtilities.Render.Png do
  @moduledoc false

  @doc false
  @spec encode(
          pos_integer(),
          pos_integer(),
          pos_integer(),
          non_neg_integer(),
          binary() | nil,
          iodata()
        ) :: binary()
  def encode(width, height, depth, type, palette, rows) do
    IO.iodata_to_binary([
      <<137, 80, 78, 71, 13, 10, 26, 10>>,
      chunk("IHDR", <<width::32, height::32, depth, type, 0, 0, 0>>),
      if(palette, do: chunk("PLTE", palette), else: []),
      chunk("IDAT", :zlib.compress(rows)),
      chunk("IEND", <<>>)
    ])
  end

  defp chunk(type, bytes),
    do: [<<byte_size(bytes)::32>>, type, bytes, <<:erlang.crc32([type, bytes])::32>>]
end
