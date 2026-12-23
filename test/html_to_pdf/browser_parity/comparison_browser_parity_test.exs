defmodule NativeElixirPdfUtilities.HtmlToPdf.ComparisonBrowserParityTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.{Compare, HtmlToPdf}
  alias NativeElixirPdfUtilities.TestSupport.{BrowserFixturePages, Paths, PdfVisualCompare}

  @moduletag :browser_parity

  test "review sheets preserve the source swatches and highlight the changed bottom stripe" do
    fixture = Paths.fixture("html_to_pdf/browser_parity/flex_column_wrap.html")

    reference =
      BrowserFixturePages.reference(
        fixture,
        [],
        &PdfVisualCompare.prepare_fixture_page_references!/4
      ) ||
        PdfVisualCompare.prepare_browser_reference!(fixture)

    [page] = reference.pages
    assert %{width: 300, height: 420} = chromium = PdfVisualCompare.read_ppm!(page)
    assert pixel(chromium, 70, 347) == {0, 255, 0}

    html = File.read!(fixture)
    assert {:ok, original} = HtmlToPdf.render(html)
    assert {:ok, revised} = HtmlToPdf.render(String.replace(html, "lime", "red"))

    for {presentation, width, panels} <- [
          {:side_by_side, 1190, [{28, :original}, {604, :revised}]},
          {:tracked_changes, 842, [{28, :revised}]},
          {:overlay, 595, [{28, :overlay}]}
        ] do
      assert {:ok, review} =
               Compare.visual(original, revised, presentation: presentation, summary: false)

      assert [%{width: ^width, height: 842} = sheet] =
               PdfVisualCompare.rasterize_pdf!(review,
                 artifact_dir: Paths.project("tmp/browser_parity/comparison/#{presentation}")
               )

      for {left, side} <- panels do
        # At 72 dpi the sheet's 738 pt body fits this 300 x 420 pt reference
        # by height, except in the narrower 521 pt tracked-changes panel.
        scale = if presentation == :tracked_changes, do: 521 / 300, else: 738 / 420
        sample = fn x, y -> pixel(sheet, left + floor(x * scale), 64 + floor(y * scale)) end

        for x <- [25, 48, 75, 99, 120], y <- [20, 35, 55, 295, 310] do
          assert sample.(x, y) == pixel(chromium, x, y)
        end

        # The overlay keeps red from the revision and green/blue from the
        # original. A single 14% amber highlight covers each modified stripe.
        for x <- [20, 70, 120] do
          {red, green, blue} = sample.(x, 347)
          {_, source_green, _} = pixel(chromium, x, 347)
          expected_red = if side == :original, do: 0, else: 255
          expected_green = if side == :revised, do: 0, else: source_green
          assert_in_delta red, 0.86 * expected_red + 0.14 * 204, 2
          assert_in_delta green, 0.86 * expected_green + 0.14 * 122, 2
          assert blue == 0
        end
      end
    end
  end

  defp pixel(page, x, y) do
    <<red, green, blue>> = binary_part(page.pixels, (page.width * y + x) * 3, 3)
    {red, green, blue}
  end
end
