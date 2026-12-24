# MIX_ENV=test mix run scripts/check-pdf-previews.exs [--dpi 144] file.pdf ...
Code.require_file("../test/support/paths.ex", __DIR__)
Code.require_file("../test/support/pdf_visual_compare.ex", __DIR__)

defmodule CheckPdfPreviews do
  @moduledoc false

  alias NativeElixirPdfUtilities.HtmlToPdf.PngDecoder
  alias NativeElixirPdfUtilities.{Info, Render}
  alias NativeElixirPdfUtilities.TestSupport.{Paths, PdfVisualCompare}

  def run(args) do
    {opts, files} = OptionParser.parse!(args, strict: [dpi: :integer, documents: :string])
    dpi = Keyword.get(opts, :dpi, 144)
    paths = if opts[:documents], do: documents(opts[:documents]) ++ files, else: files

    if dpi <= 0 or paths == [] do
      Mix.raise(
        "Usage: mix run scripts/check-pdf-previews.exs [--dpi 144] [--documents DIR] [PDF ...]"
      )
    end

    poppler = System.get_env("PDFTOPPM_BIN", "pdftoppm")
    {version, 0} = System.cmd(poppler, ["-v"], stderr_to_stdout: true)
    out = Paths.project(".quality/pdf-previews/#{System.system_time(:nanosecond)}")
    File.mkdir_p!(out)
    IO.puts("#{hd(String.split(version, "\n"))} | #{dpi} DPI | #{out}")

    counts =
      paths
      |> Enum.with_index(1)
      |> Enum.flat_map(fn {file, index} ->
        dir = Path.join(out, to_string(index))
        IO.puts("[#{index}] #{file}")
        compare_file(poppler, file, dpi, dir)
      end)
      |> Enum.frequencies()

    IO.puts(
      "Pages: #{counts[:pass] || 0} passed, #{counts[:fail] || 0} mismatched, " <>
        "#{counts[:error] || 0} errors. PDF errors: #{counts[:pdf_error] || 0}."
    )

    if Map.keys(counts) != [:pass], do: System.halt(1)
  end

  defp documents(directory) do
    for html <- Path.wildcard(Paths.fixture("html_to_pdf/documents/*.html")),
        engine <- ["native", "chromium"] do
      Path.join([directory, Path.basename(html, ".html"), engine <> ".pdf"])
    end
  end

  defp compare_file(poppler, file, dpi, dir) do
    File.mkdir!(dir)
    # The ordinary browser comparison uses the media box. Render.page/3 uses
    # the visible crop box. Read one reference page into memory at a time.
    args = ["-cropbox", "-r", to_string(dpi), Path.expand(file), Path.join(dir, "page")]
    {output, status} = System.cmd(poppler, args, stderr_to_stdout: true)
    if output != "", do: IO.write(:stderr, output)
    pages = Path.wildcard(Path.join(dir, "page-*.ppm")) |> Enum.sort_by(&page_number/1)

    if status == 0 and pages != [] do
      pdf = File.read!(file)

      case Info.page_count(pdf) do
        {:ok, count} ->
          if Enum.map(pages, &page_number/1) == Enum.to_list(1..count//1) do
            Enum.map(pages, &compare_page(pdf, &1, dpi))
          else
            IO.puts(
              "ERROR page count mismatch. PDF has #{count} pages, Poppler returned #{length(pages)}."
            )

            [:pdf_error]
          end

        {:error, {reason, diagnostic}} ->
          IO.puts("ERROR #{reason} #{diagnostic.message}")
          [:pdf_error]
      end
    else
      IO.puts("ERROR no complete Poppler reference (exit #{status})")
      [:pdf_error]
    end
  end

  defp page_number(path) do
    path |> Path.basename(".ppm") |> String.replace_prefix("page-", "") |> String.to_integer()
  end

  defp compare_page(pdf, path, dpi) do
    number = page_number(path)
    stem = Path.rootname(path)
    reference = PdfVisualCompare.read_ppm!(path)

    with {:ok, png} <- Render.page(pdf, number, dpi: dpi),
         :ok <- File.write!(stem <> ".png", png),
         {:ok, image} <- PngDecoder.decode(png, nil, false) do
      cond do
        image.width_px != reference.width or image.height_px != reference.height ->
          IO.puts(
            "FAIL page #{number} expected #{reference.width}x#{reference.height}, " <>
              "got #{image.width_px}x#{image.height_px}"
          )

          :fail

        Map.has_key?(image, :alpha_data) or byte_size(image.data) != byte_size(reference.pixels) ->
          IO.puts("FAIL page #{number} expected opaque RGB pixels")
          :fail

        true ->
          compare_pixels(number, stem, reference, image)
      end
    else
      {:error, {reason, diagnostic}} ->
        IO.puts("ERROR page #{number} #{reason} #{diagnostic.message}")
        :error
    end
  end

  defp compare_pixels(number, stem, reference, image) do
    stats = PdfVisualCompare.diff_stats(reference.pixels, image.data)
    pass = stats.changed_ratio < 0.01 and stats.average_delta <= 0.01

    IO.puts(
      "#{if pass, do: "PASS", else: "FAIL"} page #{number} #{reference.width}x#{reference.height} " <>
        "changed #{stats.changed_pixels}/#{stats.total_pixels} (#{Float.round(stats.changed_ratio * 100, 4)}%) " <>
        "mean #{Float.round(stats.average_delta, 6)}"
    )

    unless pass do
      mask = mask(reference.pixels, image.data, <<>>)

      File.write!(stem <> "-diff.ppm", [
        "P6\n#{reference.width} #{reference.height}\n255\n",
        mask
      ])
    end

    if pass, do: :pass, else: :fail
  end

  defp mask(reference, actual, result) do
    case {reference, actual} do
      {<<>>, <<>>} ->
        result

      {<<r, g, b, rest::binary>>, <<x, y, z, tail::binary>>} ->
        red = if max(abs(r - x), max(abs(g - y), abs(b - z))) > 12, do: 255, else: 0
        mask(rest, tail, <<result::binary, red, 0, 0>>)
    end
  end
end

CheckPdfPreviews.run(System.argv())
