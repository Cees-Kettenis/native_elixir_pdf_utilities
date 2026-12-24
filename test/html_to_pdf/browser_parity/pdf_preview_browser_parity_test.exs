defmodule NativeElixirPdfUtilities.HtmlToPdf.PdfPreviewBrowserParityTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.HtmlToPdf.PngDecoder
  alias NativeElixirPdfUtilities.Render
  alias NativeElixirPdfUtilities.TestSupport.{Paths, PdfVisualCompare}

  @moduletag :browser_parity
  @moduletag :document_preview

  test "a PDF preview preserves the page and a crop through the transformed border" do
    # Both source PDFs already have independent Poppler rasters in the shared comparison.
    stats =
      PdfVisualCompare.assert_browser_match!(
        Paths.fixture("html_to_pdf/browser_parity/flex_column_wrap.html"),
        artifact_dir: Paths.project("tmp/browser_parity/pdf_preview"),
        max_changed_ratio: 0.01,
        max_average_delta: 0.01
      )

    assert stats.page_count == 1

    for engine <- ["native", "chromium"] do
      pdf = File.read!(Path.join(stats.artifact_dir, engine <> ".pdf"))
      reference = PdfVisualCompare.read_ppm!(Path.join(stats.artifact_dir, engine <> "-1.ppm"))
      assert %{width: 300, height: 420} = reference

      assert {:ok, png} = Render.page(pdf, 1, dpi: 72)
      preview = PdfVisualCompare.assert_preview!(png, reference)

      assert {:ok, region} = Render.page(pdf, 1, dpi: 72, region: [16, 296, 128, 350])
      assert {:ok, %{width_px: 112, height_px: 54} = crop} = PngDecoder.decode(region, nil, false)

      for y <- 0..53 do
        assert binary_part(crop.data, y * 112 * 3, 112 * 3) ==
                 binary_part(preview.data, ((296 + y) * 300 + 16) * 3, 112 * 3)
      end

      assert binary_part(crop.data, (51 * 112 + 54) * 3, 3) == <<0, 255, 0>>
    end
  end

  test "the default resolution preserves an invoice's logo and printed total" do
    stats =
      PdfVisualCompare.assert_browser_match!(
        Paths.fixture("html_to_pdf/documents/invoice.html"),
        artifact_dir: Paths.project("tmp/browser_parity/pdf_preview_invoice"),
        render_opts: [page_size: :a4],
        chromium_page_size: :a4,
        max_changed_ratio: 0.01,
        max_average_delta: 0.05
      )

    pdf = File.read!(Path.join(stats.artifact_dir, "native.pdf"))

    # The shared browser comparison runs at 72 DPI. Render the same PDF once
    # with Poppler at the preview API's default density to avoid resampling.
    assert [%{width: 1191, height: 1684} = reference] =
             PdfVisualCompare.rasterize_pdf!(pdf,
               artifact_dir: Path.join(stats.artifact_dir, "preview"),
               dpi: 144
             )

    assert {:ok, png} = Render.page(pdf, 1)
    preview = PdfVisualCompare.assert_preview!(png, reference)
    assert binary_part(preview.data, (128 * preview.width_px + 160) * 3, 3) == <<29, 78, 216>>
    assert binary_part(preview.data, (128 * preview.width_px + 268) * 3, 3) == <<250, 204, 21>>

    # Isolate the digits of 1,485.00. Even losing the entire amount would
    # affect less than 1% of this page, so check its dark ink separately.
    ink = fn pixels ->
      for y <- 746..785,
          x <- 950..1110,
          :binary.at(pixels, (y * reference.width + x) * 3) < 125,
          reduce: 0 do
        count -> count + 1
      end
    end

    expected = ink.(reference.pixels)
    assert expected > 1500
    assert_in_delta ink.(preview.data), expected, expected * 0.05
  end

  test "rotated fields preserve their values on both pages without saved appearances" do
    pdf = File.read!(Paths.fixture("pdf_page_content/rotated-form-fields.pdf"))

    references =
      PdfVisualCompare.rasterize_pdf!(pdf,
        artifact_dir: Paths.project("tmp/browser_parity/pdf_preview_fields"),
        dpi: 144
      )

    assert length(references) == 2
    assert {:ok, [_, _] = previews} = Render.pages(pdf)
    Enum.zip_with(previews, references, &PdfVisualCompare.assert_preview!/2)
  end
end
