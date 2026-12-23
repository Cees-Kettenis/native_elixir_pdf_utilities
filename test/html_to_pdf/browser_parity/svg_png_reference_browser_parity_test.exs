defmodule NativeElixirPdfUtilities.HtmlToPdf.SvgPngReferenceBrowserParityTest do
  use ExUnit.Case, async: true
  @moduletag :browser_parity
  alias NativeElixirPdfUtilities.{HtmlToPdf, Limits}
  alias NativeElixirPdfUtilities.TestSupport.PdfVisualCompare

  test "a region allowance preserves other regions and its average-color bound" do
    root = Path.expand("tmp/browser_parity/region_threshold_contract")
    File.mkdir_p!(root)
    fixture = Path.join(root, "source.html")

    File.write!(fixture, """
    <!doctype html><html><head><style>
    @page { size:180pt 120pt; margin:0 }
    html,body { margin:0 }
    div { position:absolute;left:10pt;top:10pt;width:8pt;height:8pt;background:#174a86 }
    </style></head><body><div></div></body></html>
    """)

    opts = [
      render_opts: [fonts: []],
      regions: [{"allowed", {10, 10, 8, 8}}],
      region_thresholds: %{
        "allowed" => %{max_changed_ratio: 1.0, max_average_delta: 1.0}
      },
      max_average_delta: 0.01,
      native_renderer: fn source, render_opts ->
        HtmlToPdf.render(String.replace(source, "#174a86", "#ff0000"), render_opts)
      end
    ]

    assert_raise ExUnit.AssertionError, ~r/exceeds page ceiling/, fn ->
      PdfVisualCompare.assert_browser_match!(
        fixture,
        Keyword.put(opts, :max_changed_ratio, 0.021)
      )
    end

    opts =
      Keyword.put(opts, :reference, PdfVisualCompare.prepare_browser_reference!(fixture, opts))

    stats =
      PdfVisualCompare.assert_browser_match!(
        fixture,
        Keyword.put(opts, :artifact_dir, Path.join(root, "allowed"))
      )

    assert hd(hd(stats.pages).regions).changed_ratio == 1.0

    assert_raise ExUnit.AssertionError, ~r/strict: changed-pixel ratio 1.0, allowed 0.01/, fn ->
      PdfVisualCompare.assert_browser_match!(
        fixture,
        Keyword.merge(opts,
          artifact_dir: Path.join(root, "strict-region"),
          regions: [{"allowed", {10, 10, 8, 8}}, {"strict", {10, 10, 8, 8}}]
        )
      )
    end

    assert_raise ExUnit.AssertionError, ~r/allowed: average delta/, fn ->
      PdfVisualCompare.assert_browser_match!(
        fixture,
        Keyword.merge(opts,
          artifact_dir: Path.join(root, "average-bound"),
          region_thresholds: %{
            "allowed" => %{max_changed_ratio: 1.0, max_average_delta: 0.01}
          }
        )
      )
    end
  end

  test "Chrome PNG reference detects lost artwork and changed color, size and position" do
    root = Path.expand("tmp/browser_parity/svg_png_reference_contract")
    File.mkdir_p!(root)
    fixture = Path.join(root, "source.html")

    html = """
    <!doctype html><html><head><style>
    @page { size:180pt 120pt; margin:0 }
    html,body { margin:0; padding:0 }
    svg { display:block; width:160px; height:100px }
    </style></head><body><svg viewBox="0 0 160 100"><rect x="10" y="10" width="120" height="70" fill="#174a86"/></svg></body></html>
    """

    File.write!(fixture, html)

    opts = [
      svg_reference: :png,
      render_opts: [fonts: []],
      max_changed_ratio: 0.01,
      max_average_delta: 0.01
    ]

    opts =
      Keyword.put(opts, :reference, PdfVisualCompare.prepare_browser_reference!(fixture, opts))

    stats =
      PdfVisualCompare.assert_browser_match!(
        fixture,
        Keyword.put(opts, :artifact_dir, Path.join(root, "correct"))
      )

    assert stats.reference == :chromium_svg_png
    assert stats.dpi == 96 * Limits.get(:svg_raster_scale)
    assert stats.strict_vector_comparison.reference == :chromium_vector_pdf
    assert File.exists?(Path.join(stats.artifact_dir, "chromium-vector.pdf"))
    assert File.exists?(Path.join(stats.artifact_dir, "strict-vector-stats.exs"))

    for {name, original, replacement} <- [
          {"color", "#174a86", "#ff0000"},
          {"size", "width:160px", "width:100px"},
          {"position", "display:block", "display:block;margin-left:30px"},
          {"missing", "<rect x=", "<rect display=\"none\" x="}
        ] do
      assert_raise ExUnit.AssertionError, ~r/changed-pixel threshold exceeded/, fn ->
        PdfVisualCompare.assert_browser_match!(
          fixture,
          opts ++
            [
              artifact_dir: Path.join(root, name),
              native_renderer: fn source, render_opts ->
                HtmlToPdf.render(String.replace(source, original, replacement), render_opts)
              end
            ]
        )
      end
    end
  end
end
