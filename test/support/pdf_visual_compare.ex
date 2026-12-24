alias NativeElixirPdfUtilities.TestSupport.Paths

Code.require_file(Paths.support("browser_parity_telemetry.ex"))
Code.require_file(Paths.support("browser_reference_validator.ex"))
Code.require_file(Paths.support("browser_reference_cache.ex"))
Code.require_file(Paths.support("chromium_pool.ex"))
Code.require_file(Paths.support("browser_fixture_pages.ex"))

defmodule NativeElixirPdfUtilities.TestSupport.PdfVisualCompare do
  @moduledoc false

  import ExUnit.Assertions

  alias NativeElixirPdfUtilities.HtmlToPdf
  alias NativeElixirPdfUtilities.HtmlToPdf.CssParser
  alias NativeElixirPdfUtilities.TestSupport.BrowserParityTelemetry, as: Telemetry
  alias NativeElixirPdfUtilities.TestSupport.BrowserReferenceValidator
  alias NativeElixirPdfUtilities.TestSupport.BrowserReferenceCache

  @type comparison_stats :: %{
          required(:fixture) => String.t(),
          required(:page_count) => non_neg_integer(),
          required(:max_changed_ratio) => float(),
          required(:max_average_delta) => float(),
          required(:max_channel_delta) => non_neg_integer(),
          required(:pages) => [map()],
          required(:dpi) => pos_integer(),
          required(:pixel_channel_tolerance) => non_neg_integer(),
          required(:chromium_version) => String.t(),
          required(:scripting) => :disabled,
          required(:rasterizer_version) => String.t(),
          required(:font_sources) => [map()],
          required(:embedded_fonts) => %{chromium: String.t(), native: String.t()},
          required(:artifact_dir) => String.t(),
          optional(:strict_vector_comparison) => map(),
          optional(:reference_identity) => map()
        }

  @doc "Rasterizes PDF bytes with Poppler and returns RGB pixels for each page."
  @spec rasterize_pdf!(binary(), keyword()) :: [map()]
  def rasterize_pdf!(pdf, opts) do
    directory = Keyword.fetch!(opts, :artifact_dir)
    File.rm_rf!(directory)
    File.mkdir_p!(directory)
    path = Path.join(directory, "input.pdf")
    File.write!(path, pdf)

    rasterize_pdf!(
      pdftoppm_bin!(),
      path,
      Path.join(directory, "page"),
      Keyword.get(opts, :dpi, 72)
    )
    |> Enum.map(&read_ppm!/1)
  end

  @doc "Measures changed Poppler pixels and their bounds without using native layout geometry."
  @spec assert_pdf_visual_change!(binary(), binary(), keyword()) :: [map()]
  def assert_pdf_visual_change!(before_pdf, after_pdf, opts) do
    directory = Keyword.fetch!(opts, :artifact_dir)

    before =
      rasterize_pdf!(before_pdf, Keyword.put(opts, :artifact_dir, Path.join(directory, "before")))

    after_pages =
      rasterize_pdf!(after_pdf, Keyword.put(opts, :artifact_dir, Path.join(directory, "after")))

    assert length(before) == length(after_pages), "Raster comparison page count changed"

    before
    |> Enum.zip(after_pages)
    |> Enum.with_index(1)
    |> Enum.map(fn {{reference, actual}, number} ->
      stats = visual_change_stats!(reference, actual, number, directory)
      assert stats.changed_pixels > 0, "No changed pixels on page #{number}"
      stats
    end)
  end

  @doc "Proves original-to-region raster and text geometry independently for both engines using retained 72-DPI artifacts."
  @spec assert_sheet_region_equivalence!(
          String.t(),
          String.t(),
          {number(), number(), number(), number()}
        ) :: :ok
  def assert_sheet_region_equivalence!(original_directory, sheet_directory, {x, y, width, height}) do
    for engine <- ["native", "chromium"] do
      original = read_ppm!(Path.join(original_directory, engine <> "-1.ppm"))
      sheet = read_ppm!(Path.join(sheet_directory, engine <> "-1.ppm"))
      # Chromium's physical media rounding can add a blank raster row/column.
      # Prove it contains no ink before comparing the complete authored canvas.
      assert original.width in [width, width + 1]
      assert original.height in [height, height + 1]

      for row <- 0..(original.height - 1) do
        extra = if row < height, do: original.width - width, else: original.width
        offset = (row * original.width + original.width - extra) * 3

        assert binary_part(original.pixels, offset, extra * 3) == :binary.copy(<<255>>, extra * 3),
               "#{engine} original has artwork outside its authored canvas"
      end

      pixels = crop_pixels(sheet, width, height, x, y)
      stats = diff_stats(crop_pixels(original, width, height), pixels)

      assert stats.changed_pixels == 0 and stats.average_delta == 0,
             "#{engine} original-to-sheet raster changed: #{inspect(stats)}"

      assert {:ok, %{pages: [original_page]}} =
               NativeElixirPdfUtilities.Text.extract_file_spans(
                 Path.join(original_directory, engine <> ".pdf")
               )

      assert {:ok, %{pages: [sheet_page]}} =
               NativeElixirPdfUtilities.Text.extract_file_spans(
                 Path.join(sheet_directory, engine <> ".pdf")
               )

      region_spans =
        Enum.filter(
          sheet_page.spans,
          &(&1.x >= x and &1.x < x + width and &1.y >= y and &1.y < y + height)
        )

      assert length(original_page.spans) == length(region_spans)

      for {before_span, after_span} <- Enum.zip(original_page.spans, region_spans) do
        assert before_span.text == after_span.text
        assert_in_delta before_span.font_size, after_span.font_size, 0.0001
        assert_in_delta before_span.x + x, after_span.x, 0.0001
        assert_in_delta before_span.y + y, after_span.y, 0.0001
        assert_in_delta before_span.end_x + x, after_span.end_x, 0.0001
        assert_in_delta before_span.end_y + y, after_span.end_y, 0.0001
      end
    end

    :ok
  end

  @doc "Proves a sheet extension fills only previously white regions and preserves all existing pixels, text geometry and public form fields."
  @spec assert_sheet_extension_equivalence!(String.t(), String.t(), [
          {integer(), integer(), integer(), integer()}
        ]) :: :ok
  def assert_sheet_extension_equivalence!(before_directory, after_directory, additions) do
    inside_addition? = fn span ->
      Enum.any?(additions, fn {x, y, width, height} ->
        max(span.x, span.end_x) >= x and min(span.x, span.end_x) < x + width and
          span.y >= y and span.y < y + height
      end)
    end

    for engine <- ["native", "chromium"] do
      before = read_ppm!(Path.join(before_directory, engine <> "-1.ppm"))
      after_image = read_ppm!(Path.join(after_directory, engine <> "-1.ppm"))
      assert {before.width, before.height} == {after_image.width, after_image.height}

      for row <- 0..(before.height - 1) do
        offset = row * before.width * 3

        occupied =
          additions
          |> Enum.filter(fn {_x, y, _width, height} -> row >= y and row < y + height end)
          |> Enum.sort()

        last =
          Enum.reduce(occupied, 0, fn {x, _y, width, _height}, previous ->
            assert binary_part(before.pixels, offset + previous * 3, (x - previous) * 3) ==
                     binary_part(after_image.pixels, offset + previous * 3, (x - previous) * 3),
                   "#{engine} existing sheet pixels changed on row #{row}"

            assert binary_part(before.pixels, offset + x * 3, width * 3) ==
                     :binary.copy(<<255>>, width * 3),
                   "#{engine} addition covers existing artwork on row #{row}"

            x + width
          end)

        assert binary_part(before.pixels, offset + last * 3, (before.width - last) * 3) ==
                 binary_part(after_image.pixels, offset + last * 3, (before.width - last) * 3),
               "#{engine} existing sheet pixels changed on row #{row}"
      end

      before_pdf = File.read!(Path.join(before_directory, engine <> ".pdf"))
      after_pdf = File.read!(Path.join(after_directory, engine <> ".pdf"))

      assert {:ok, %{pages: [original_page]}} =
               NativeElixirPdfUtilities.Text.extract_spans(before_pdf)

      assert {:ok, %{pages: [extended_page]}} =
               NativeElixirPdfUtilities.Text.extract_spans(after_pdf)

      refute Enum.any?(original_page.spans, inside_addition?), "Addition covers existing text"

      stable_span = fn span ->
        Map.take(span, [
          :text,
          :x,
          :y,
          :end_x,
          :end_y,
          :font_size,
          :render_mode,
          :paints_text?,
          :adds_to_clip_path?,
          :joins_previous?
        ])
      end

      assert Enum.map(original_page.spans, stable_span) ==
               extended_page.spans |> Enum.reject(inside_addition?) |> Enum.map(stable_span),
             "#{engine} existing sheet text or geometry changed"

      assert {:ok, before_fields} = NativeElixirPdfUtilities.Forms.fields(before_pdf)
      assert {:ok, after_fields} = NativeElixirPdfUtilities.Forms.fields(after_pdf)

      assert before_fields == after_fields,
             "#{engine} existing sheet form fields changed"
    end

    :ok
  end

  @doc false
  @spec typography_reference(String.t()) :: String.t()
  def typography_reference(html) do
    # Chromium cannot consume the caller's dictionary option. These explicit,
    # independently authored soft opportunities provide the CSS Text 4 reference
    # without changing the native automatic-hyphenation input or its extraction.
    Regex.replace(
      ~r/(<p\b[^>]* data-hyphen-reference="([^"]*)"[^>]*>)[^<]*(<\/p>)/u,
      html,
      fn _, opening, reference, closing ->
        opening <> String.replace(reference, "&amp;", "&") <> closing
      end
    )
    |> String.replace("hyphens:auto", "hyphens:manual")
    # CSS Sizing 4 fit-content(18pt) clamps 18pt between this authored
    # sample's authored min/max advances. Chromium lacks the functional
    # box-size syntax, so the reference spells out the independently known size.
    |> String.replace(
      "data-intrinsic-reference=\"18pt\" style=\"display:inline-grid;inline-size:fit-content(18pt)\"",
      "data-intrinsic-reference=\"18pt\" style=\"display:inline-grid;inline-size:18pt\""
    )
    # CSS Text 3, 2024-09-30 section 8.2.1: one opening glyph is excluded
    # from the first line's fit and alignment. In this monospaced sample its
    # independent advance is exactly 1ch, equivalent to a negative first indent.
    |> String.replace("hanging-punctuation:first", "text-indent:-1ch")
    # CSS Fonts 3 section 6.5 requires vkrn for vertical text with normal
    # kerning. This Chromium version leaves it off unless explicitly enabled.
    |> String.replace(
      "data-vkrn-reference=\"required\" style=\"",
      "data-vkrn-reference=\"required\" style=\"font-feature-settings:'vkrn' 1;"
    )
    # Writing Modes 4 (2019-07-30) section 9.1.3 specifies a one-em
    # advance. Chromium permits a 1.1-em composition. Authored SVG textLength
    # supplies the independent 12pt width and 9.6pt alphabetic baseline here.
    |> String.replace(
      ~s(<span data-combine-reference="one-em" style="text-combine-upright:all">AB</span>),
      ~s(<svg xmlns="http://www.w3.org/2000/svg" width="16" height="16" style="writing-mode:horizontal-tb"><text x="0" y="12.8" font-family="Authored Vertical" font-size="16" textLength="16" lengthAdjust="spacingAndGlyphs">AB</text></svg>)
    )
    # CSS Ruby 1 (2022-12-31) section 4.2 explicitly gives this group
    # equivalence for merge. The browser still uses the older property grammar.
    |> String.replace(
      ~s(<ruby data-merge-reference="group" style="ruby-merge:merge">京<rt>東京京都</rt>都<rt>京</rt></ruby>),
      ~s(<ruby>京都<rt>東京京都京</rt></ruby>)
    )
    # Section 3.2 puts the inter-character column to the right, centered in
    # the base em box. This exact font has a 9.75/2.25pt normalized base em;
    # two 6pt vertical advances give a 12pt column and -2.25pt baseline.
    |> String.replace(
      ~s(<ruby data-intercharacter-reference="em" style="ruby-position:inter-character">京<rt>とう</rt></ruby>),
      ~s(<span>京</span><span style="display:inline-block;writing-mode:vertical-rl;font-size:6pt;line-height:8.25pt;width:8.25pt;height:12pt;vertical-align:-2.25pt">とう</span>)
    )
    # CSS Inline 3 (2026-10-14) section 4. CSS2 shifts independently express
    # the selected longhands: 25% of 20pt, UA sub/super shifts, the 20pt
    # first-to-last stride and the .6em hanging baseline's 6pt size difference.
    |> String.replace(
      ~s(data-baseline-reference="percent" style="baseline-shift:25%"),
      ~s(data-baseline-reference="percent" style="vertical-align:25%")
    )
    |> String.replace(
      ~s(data-baseline-reference="super" style="baseline-shift:super"),
      ~s(data-baseline-reference="super" style="vertical-align:super")
    )
    |> String.replace(
      ~s(data-baseline-reference="sub" style="baseline-shift:sub"),
      ~s(data-baseline-reference="sub" style="vertical-align:sub")
    )
    |> String.replace(
      ~s(data-baseline-reference="first" style="display:inline-block;baseline-source:first"),
      ~s(data-baseline-reference="first" style="display:inline-block;vertical-align:-20pt")
    )
    |> String.replace("line-height:30pt;dominant-baseline:hanging", "line-height:30pt")
    |> String.replace(
      ~s(data-baseline-reference="hang-child" style="font-size:10pt"),
      ~s(data-baseline-reference="hang-child" style="font-size:10pt;vertical-align:6pt")
    )
  end

  @doc false
  @spec box_geometry_reference(String.t()) :: String.t()
  def box_geometry_reference(html) do
    # Independently authored references for dated specifications that Chromium
    # does not render: Overflow 4 (2023-03-21) soft-wrap clamping, Overflow 3
    # (2025-10-07) clip margins on one axis, Flexbox 1 (2025-10-14) collapsed
    # struts, and Display 4 (2025-11-06) forced subtree invisibility.
    # Overflow 3 (2025-10-07) section 5.1 applies ellipsing after relative
    # movement. Chromium clips this shifted span without adding the marker.
    # At 10pt DejaVu Sans, AB plus the 1em ellipsis fits the remaining 30pt;
    # ABC plus that marker does not. Authored AB… supplies an independent reference.
    html
    |> String.replace(
      ~s(<span data-ellipsis-reference="positioned" style="position:relative;left:30pt">ABCDEFGH</span>),
      ~s(<span style="position:relative;left:30pt">AB…</span>)
    )
    |> String.replace(
      ~s(<div data-clamp-reference="soft-wrap" style="width:60pt;line-clamp:2">First line<br>Second line<br>Third line</div>),
      ~s(<div style="width:60pt;height:24pt">First line<br>Second…</div>)
    )
    |> String.replace(
      "overflow:clip visible;overflow-clip-margin:5pt",
      "overflow:visible;clip-path:inset(-100pt -5pt -100pt -5pt)"
    )
    |> String.replace(
      ~s(<div data-collapse-reference="strut" style="display:flex;width:100pt;background:green"><div style="visibility:collapse;width:40pt;height:16pt"></div><div style="width:20pt;height:8pt;background:blue"></div></div>),
      ~s(<div style="width:100pt;height:16pt;background:green"><div style="width:20pt;height:8pt;background:blue"></div></div>)
    )
    |> String.replace("visibility:force-hidden", "opacity:0")
  end

  @doc false
  @spec gauge_reference(String.t()) :: String.t()
  def gauge_reference(html) do
    # Chromium 152 overflows max-min for these finite meter endpoints and paints
    # zero. HTML requires the relative midpoint. Compare equivalent finite range
    # geometry while the native validator/layout tests retain the extreme inputs.
    String.replace(html, "min=-1e308 max=1e308 value=0", "min=0 max=1 value=.5")
  end

  @doc false
  @spec render_with_chromium_arial(String.t(), keyword()) :: {:ok, binary()} | {:error, term()}
  def render_with_chromium_arial(html, opts) do
    # Supply the physical caller font which Chromium already selects for the
    # untouched Arial UA style. Reference fonts and markup remain unchanged.
    directory = liberation_font_directory("initial Number controls")

    font = %{
      family: "Arial",
      path: Path.join(directory, "LiberationSans-Regular.ttf"),
      weight: 400
    }

    source_sha256 =
      font.path
      |> File.read!()
      |> then(&:crypto.hash(:sha256, &1))
      |> Base.encode16(case: :lower)

    assert source_sha256 in [
             "bade59d822652f76e6941aa87b40a87c13d1cc70db98ededb5011127efafd1d3",
             "baccc64becc3eb7d104b7c84d99f5314a0a1f896e2b3ea6c2f22fc08d2003bee"
           ],
           "Initial Number Arial source does not match the verified Chromium font: #{font.path} SHA256 #{source_sha256}"

    HtmlToPdf.render(html, Keyword.update!(opts, :fonts, &(&1 ++ [font])))
  end

  @doc "Renders unchanged embedded HTML using the exact caller-provided font bytes in each child scope."
  @spec render_embedded_font_bytes(String.t(), keyword(), String.t()) ::
          {:ok, binary()} | {:error, term()}
  def render_embedded_font_bytes(html, opts, fixture_path) do
    fonts =
      Enum.map(Keyword.fetch!(default_render_opts(fixture_path), :fonts), fn font ->
        font |> Map.put(:data, File.read!(Map.fetch!(font, :path))) |> Map.delete(:path)
      end)

    HtmlToPdf.render(html, Keyword.put(opts, :fonts, fonts))
  end

  @doc "Runs a browser comparison with the exact bundled font directory and the existing host font-rendering policy, restoring the caller environment."
  @spec with_embedded_font_configuration(String.t(), (-> term())) :: term()
  def with_embedded_font_configuration(fixture_path, callback) do
    fonts = Keyword.fetch!(default_render_opts(fixture_path), :fonts)
    directory = Path.expand("tmp/embedded-document-fontconfig")
    File.mkdir_p!(directory)
    configuration = Path.join(directory, "fonts.conf")
    font_directories = fonts |> Enum.map(&Path.dirname(&1.path)) |> Enum.uniq()
    declarations = Enum.map_join(font_directories, &"<dir>#{&1}</dir>")

    File.write!(configuration, """
    <?xml version="1.0"?>
    <!DOCTYPE fontconfig SYSTEM "urn:fontconfig:fonts.dtd">
    <fontconfig><include>/etc/fonts/fonts.conf</include>#{declarations}<cachedir>#{directory}/cache</cachedir></fontconfig>
    """)

    previous = System.get_env("FONTCONFIG_FILE")
    System.put_env("FONTCONFIG_FILE", configuration)

    try do
      callback.()
    after
      if previous,
        do: System.put_env("FONTCONFIG_FILE", previous),
        else: System.delete_env("FONTCONFIG_FILE")
    end
  end

  @doc "Checks that converted SVG artwork is stored as image data rather than custom glyph programs."
  @spec assert_svg_image_artwork!(binary()) :: :ok
  def assert_svg_image_artwork!(pdf) do
    assert {:ok, document} = NativeElixirPdfUtilities.Pdf.Reader.read(pdf)

    images =
      for {_ref, %{value: %{"Subtype" => {:name, "Image"}}} = object} <- document.objects,
          do: object

    assert images != [], "Expected converted SVG artwork in a PDF Image XObject"

    for image <- images do
      assert is_integer(image.value["Width"]) and image.value["Width"] > 0
      assert is_integer(image.value["Height"]) and image.value["Height"] > 0
      assert image.value["BitsPerComponent"] == 8
      assert is_binary(image.stream) and byte_size(image.stream) > 0
    end

    refute pdf =~ "/Subtype /Type3"
    refute pdf =~ "/NativeOriginalGID"
    refute pdf =~ "/NativeSourceFont"
    :ok
  end

  @doc "Checks that SVG image artwork has no selectable or source-only text."
  @spec assert_svg_image_without_text!(binary()) :: :ok
  def assert_svg_image_without_text!(pdf) do
    assert {:error,
            {:no_extractable_text,
             %{stage: :text_extraction, reason: :no_extractable_text, message: message}}} =
             NativeElixirPdfUtilities.Text.extract(pdf, layout: false)

    assert is_binary(message) and message != ""
    refute pdf =~ "/ActualText"
    assert_svg_image_artwork!(pdf)
  end

  # Only the documented SVG discrepancy fixtures may exceed the 2% page cap.
  # Small, independent region checks never change the whole-page limit.
  @svg_page_exceptions %{
    Paths.fixture("html_to_pdf/browser_parity/inline_svg_filter_offsets.html") => 0.10,
    Paths.fixture("html_to_pdf/browser_parity/inline_svg_filter_text_inputs.html") => 0.03,
    Paths.project(
      "tmp/browser_parity/svg_converter_discrepancies/fractional_pattern/density-2/original.html"
    ) => 0.045,
    Paths.project(
      "tmp/browser_parity/svg_converter_discrepancies/small_canvas_stroke/density-1/original.html"
    ) => 0.26
  }

  @doc false
  @spec assert_browser_match!(String.t(), keyword()) :: comparison_stats()
  def assert_browser_match!(fixture_path, opts \\ []) do
    opts = Keyword.put_new(opts, :max_changed_ratio, 0.01)
    limit = Keyword.fetch!(opts, :max_changed_ratio)

    ceiling =
      if opts[:svg_reference] == :png,
        do: Map.get(@svg_page_exceptions, Path.expand(fixture_path), 0.02),
        else: 0.02

    assert limit <= ceiling, "changed-pixel limit #{limit} exceeds page ceiling #{ceiling}"

    details = %{
      fixture: Path.expand(fixture_path),
      source_sha256: Base.encode16(:crypto.hash(:sha256, File.read!(fixture_path)), case: :lower),
      options: inspect(opts, limit: :infinity)
    }

    Telemetry.measure(:comparison, details, fn ->
      reference =
        Keyword.get(opts, :reference) ||
          NativeElixirPdfUtilities.TestSupport.BrowserFixturePages.reference(
            fixture_path,
            opts,
            &prepare_fixture_page_references!/4
          )

      owned_reference =
        if is_nil(reference) and BrowserReferenceCache.candidate?(fixture_path, opts),
          do: prepare_browser_reference!(fixture_path, opts)

      reference = reference || owned_reference
      opts = if reference, do: Keyword.put(opts, :reference, reference), else: opts

      try do
        compare_browser_fixture!(fixture_path, opts)
      after
        if owned_reference, do: File.rm_rf!(owned_reference.artifact_dir)
      end
    end)
  end

  defp compare_browser_fixture!(fixture_path, opts) do
    %{
      fixture_path: fixture_path,
      artifact_dir: artifact_dir,
      chromium_bin: chromium_bin,
      pdftoppm_bin: pdftoppm_bin,
      dpi: dpi,
      render_opts: render_opts,
      chromium_pdf: chromium_pdf,
      native_pdf: native_pdf,
      reference: reference,
      identity: identity
    } = prepare_browser_fixture!(fixture_path, opts)

    opts = Keyword.put(opts, :dpi, dpi)

    native_renderer = Keyword.get(opts, :native_renderer, &HtmlToPdf.render/2)

    native_result =
      Telemetry.measure(:native_render, %{}, fn ->
        native_renderer.(File.read!(fixture_path), render_opts)
      end)

    assert {:ok, native_pdf_binary} = native_result
    File.write!(native_pdf, native_pdf_binary)

    chromium_pages =
      if reference do
        Enum.map(reference.pages, &Path.join(artifact_dir, Path.basename(&1)))
      else
        rasterize_pdf!(pdftoppm_bin, chromium_pdf, Path.join(artifact_dir, "chromium"), dpi)
      end

    native_pages =
      rasterize_pdf!(pdftoppm_bin, native_pdf, Path.join(artifact_dir, "native"), dpi)

    assert length(native_pages) == length(chromium_pages),
           """
           Browser parity page count mismatch for #{fixture_path}
           chromium pages: #{length(chromium_pages)}
           native pages: #{length(native_pages)}
           artifacts: #{Path.expand(artifact_dir)}
           """

    page_stats =
      chromium_pages
      |> Enum.zip(native_pages)
      |> Enum.with_index(1)
      |> Enum.map(fn {{chromium_page, native_page}, page_number} ->
        Telemetry.measure(:pixel_comparison, %{page: page_number, dpi: dpi}, fn ->
          compare_page!(chromium_page, native_page, page_number, artifact_dir, opts)
        end)
      end)

    strict_vector_comparison =
      if Keyword.get(opts, :svg_reference) == :png do
        vector_pages =
          if reference do
            Enum.map(reference.vector_pages, &Path.join(artifact_dir, Path.basename(&1)))
          else
            rasterize_pdf!(
              pdftoppm_bin,
              Path.rootname(chromium_pdf) <> "-vector.pdf",
              Path.join(artifact_dir, "chromium-vector"),
              72
            )
          end

        original_native_pages =
          rasterize_pdf!(pdftoppm_bin, native_pdf, Path.join(artifact_dir, "native-strict"), 72)

        original_opts = opts |> Keyword.delete(:svg_reference) |> Keyword.put(:dpi, 72)

        original_pages =
          Enum.zip(vector_pages, original_native_pages)
          |> Enum.with_index(1)
          |> Enum.map(fn {{reference, actual}, number} ->
            try do
              Telemetry.measure(:strict_pixel_comparison, %{page: number, dpi: 72}, fn ->
                compare_page!(reference, actual, number, artifact_dir, original_opts)
              end)
            rescue
              error in ExUnit.AssertionError -> %{page: number, error: Exception.message(error)}
            end
          end)

        changed_limit = Keyword.fetch!(opts, :max_changed_ratio)
        average_limit = Keyword.get(opts, :max_average_delta, 0.03)

        passed =
          length(vector_pages) == length(original_native_pages) and
            Enum.all?(original_pages, fn page ->
              not Map.has_key?(page, :error) and
                changed_ratio_within_limit?(page.changed_ratio, changed_limit) and
                page.average_delta <= average_limit and
                Enum.all?(
                  page.regions,
                  &(changed_ratio_within_limit?(&1.changed_ratio, &1.max_changed_ratio) and
                      &1.average_delta <= &1.max_average_delta and
                      &1.native_ink_pixels >= &1.minimum_ink_pixels)
                )
            end)

        proof = %{
          reference: :chromium_vector_pdf,
          dpi: 72,
          pixel_channel_tolerance: 12,
          status: if(passed, do: :pass, else: :fail),
          pages: original_pages,
          chromium_page_count: length(vector_pages),
          native_page_count: length(original_native_pages),
          changed_ratio_limit: changed_limit,
          average_delta_limit: average_limit
        }

        File.write!(
          Path.join(artifact_dir, "strict-vector-stats.exs"),
          inspect(proof, pretty: true, limit: :infinity)
        )

        proof
      end

    stats = %{
      fixture: fixture_path,
      page_count: length(page_stats),
      pages: page_stats,
      max_changed_ratio: max_stat(page_stats, :changed_ratio),
      max_average_delta: max_stat(page_stats, :average_delta),
      max_channel_delta: max_stat(page_stats, :max_channel_delta),
      dpi: dpi,
      pixel_channel_tolerance: 12,
      chromium_version: command_output!(chromium_bin, ["--version"]),
      scripting: :disabled,
      rasterizer_version: command_output!(pdftoppm_bin, ["-v"]) |> String.split("\n") |> hd(),
      font_sources: identity.fonts,
      reference_identity: identity,
      capture: if(reference, do: reference[:capture]),
      embedded_fonts: %{
        chromium:
          if(reference,
            do: reference.embedded_fonts,
            else: command_output!(pdffonts_bin!(), [chromium_pdf])
          ),
        native: command_output!(pdffonts_bin!(), [native_pdf])
      },
      artifact_dir: Path.expand(artifact_dir)
    }

    stats =
      if strict_vector_comparison,
        do:
          Map.merge(stats, %{
            reference: :chromium_svg_png,
            strict_vector_comparison: strict_vector_comparison
          }),
        else: Map.put(stats, :reference, :chromium_vector_pdf)

    File.write!(
      Path.join(artifact_dir, "stats.exs"),
      inspect(stats, pretty: true, limit: :infinity)
    )

    max_changed_ratio = Keyword.fetch!(opts, :max_changed_ratio)
    max_average_delta = Keyword.get(opts, :max_average_delta, 0.03)

    region_failures =
      for page <- page_stats,
          region <- page.regions,
          {failed?, message} <- [
            {not changed_ratio_within_limit?(region.changed_ratio, region.max_changed_ratio),
             "changed-pixel ratio #{region.changed_ratio}, allowed #{region.max_changed_ratio}"},
            {region.average_delta > region.max_average_delta,
             "average delta #{region.average_delta}, allowed #{region.max_average_delta}"},
            {region.native_ink_pixels < region.minimum_ink_pixels,
             "visible ink #{region.native_ink_pixels}, required #{region.minimum_ink_pixels}"}
          ],
          failed?,
          do: "#{region.name}: #{message}"

    assert region_failures == [],
           "Browser parity samples failed for #{fixture_path}:\n" <>
             Enum.join(region_failures, "\n") <> "\nartifacts: #{stats.artifact_dir}"

    assert changed_ratio_within_limit?(stats.max_changed_ratio, max_changed_ratio),
           """
           Browser parity changed-pixel threshold exceeded for #{fixture_path}
           changed ratio: #{Float.round(stats.max_changed_ratio, 5)}
           allowed: #{max_changed_ratio}
           average delta: #{Float.round(stats.max_average_delta, 5)}
           max channel delta: #{stats.max_channel_delta}
           artifacts: #{stats.artifact_dir}
           """

    assert stats.max_average_delta <= max_average_delta,
           """
           Browser parity average-delta threshold exceeded for #{fixture_path}
           average delta: #{Float.round(stats.max_average_delta, 5)}
           allowed: #{max_average_delta}
           changed ratio: #{Float.round(stats.max_changed_ratio, 5)}
           max channel delta: #{stats.max_channel_delta}
           artifacts: #{stats.artifact_dir}
           """

    stats
  end

  defp prepare_browser_fixture!(fixture_path, opts) do
    prepared = prepare_browser_input!(fixture_path, opts)

    %{
      fixture_path: fixture_path,
      artifact_dir: artifact_dir,
      chromium_bin: chromium_bin,
      pdftoppm_bin: pdftoppm_bin,
      dpi: dpi,
      render_opts: render_opts,
      chromium_pdf: chromium_pdf,
      chromium_fixture_path: chromium_fixture_path,
      temporary_input: temporary_input,
      reference: reference
    } = prepared

    identity =
      try do
        if reference do
          identity =
            browser_reference_identity(
              fixture_path,
              chromium_fixture_path,
              chromium_bin,
              pdftoppm_bin,
              render_opts,
              opts,
              dpi
            )

          BrowserReferenceValidator.assert_identity!(reference, identity)

          for source <- reference.artifacts do
            File.cp!(source, Path.join(artifact_dir, Path.basename(source)))
          end

          identity
        else
          render_chromium_pdf!(
            chromium_bin,
            chromium_fixture_path,
            chromium_pdf,
            opts,
            render_opts
          )

          browser_reference_identity(
            fixture_path,
            chromium_fixture_path,
            chromium_bin,
            pdftoppm_bin,
            render_opts,
            opts,
            dpi
          )
        end
      after
        if temporary_input, do: File.rm!(temporary_input)
      end

    prepared
    |> Map.drop([:chromium_fixture_path, :temporary_input])
    |> Map.put(:identity, identity)
  end

  defp prepare_browser_input!(fixture_path, opts) do
    fixture_path = Path.expand(fixture_path)
    fixture_name = fixture_path |> Path.basename() |> Path.rootname()

    artifact_dir =
      Keyword.get(opts, :artifact_dir, Path.join(["tmp", "browser_parity", fixture_name]))

    reference = Keyword.get(opts, :reference)
    if reference, do: BrowserReferenceValidator.assert_isolated_output!(reference, artifact_dir)

    chromium_bin = Keyword.get(opts, :chromium_bin, chromium_bin!())
    pdftoppm_bin = Keyword.get(opts, :pdftoppm_bin, pdftoppm_bin!())

    dpi =
      Keyword.get(
        opts,
        :dpi,
        if(Keyword.get(opts, :svg_reference) == :png,
          do: 96 * NativeElixirPdfUtilities.Limits.get(:svg_raster_scale),
          else: 72
        )
      )

    render_opts =
      fixture_path
      |> default_render_opts()
      |> Keyword.merge(Keyword.get(opts, :render_opts, []))

    File.rm_rf!(artifact_dir)
    File.mkdir_p!(artifact_dir)

    chromium_pdf = Path.join(artifact_dir, "chromium.pdf")
    native_pdf = Path.join(artifact_dir, "native.pdf")

    {chromium_fixture_path, temporary_input} =
      Telemetry.measure(:reference_transform, %{}, fn ->
        chromium_fixture_path!(fixture_path, artifact_dir, opts, render_opts)
      end)

    %{
      fixture_path: fixture_path,
      artifact_dir: artifact_dir,
      chromium_bin: chromium_bin,
      pdftoppm_bin: pdftoppm_bin,
      dpi: dpi,
      render_opts: render_opts,
      chromium_pdf: chromium_pdf,
      native_pdf: native_pdf,
      chromium_fixture_path: chromium_fixture_path,
      temporary_input: temporary_input,
      reference: reference
    }
  end

  @doc "Lazily prepares immutable references inside an ExUnit-owned scope, capturing only selected fixtures."
  @spec scoped_browser_reference!(pid(), String.t(), keyword()) :: map()
  def scoped_browser_reference!(scope, fixture_path, opts) do
    context = Map.put(Telemetry.context(), :owner, inspect(Process.get(:"$process_label")))
    key = {Path.expand(fixture_path), opts}

    Agent.get_and_update(
      scope,
      fn references ->
        case Map.fetch(references, key) do
          {:ok, reference} ->
            {reference, references}

          :error ->
            previous = Telemetry.context()
            Telemetry.attach(context)

            try do
              reference = prepare_browser_reference!(fixture_path, opts)
              {reference, Map.put(references, key, reference)}
            after
              Telemetry.attach(previous)
            end
        end
      end,
      :infinity
    )
  end

  defp browser_reference_identity(
         fixture_path,
         chromium_fixture_path,
         chromium_bin,
         pdftoppm_bin,
         render_opts,
         opts,
         dpi
       ) do
    fontconfig = System.get_env("FONTCONFIG_FILE")

    %{
      source_sha256: Base.encode16(:crypto.hash(:sha256, File.read!(fixture_path)), case: :lower),
      reference_sha256:
        Base.encode16(:crypto.hash(:sha256, File.read!(chromium_fixture_path)), case: :lower),
      base_url: Keyword.fetch!(render_opts, :base_url),
      fonts: source_fonts(render_opts),
      page_size: Keyword.fetch!(render_opts, :page_size),
      margin: Keyword.get(render_opts, :margin),
      dpi: dpi,
      reference_mode:
        if(Keyword.get(opts, :compositor_reference) == :png,
          do: :compositor_png,
          else: Keyword.get(opts, :svg_reference)
        ),
      reference_scale:
        if(
          Keyword.get(opts, :svg_reference) == :png or
            Keyword.get(opts, :compositor_reference) == :png,
          do: NativeElixirPdfUtilities.Limits.get(:svg_raster_scale)
        ),
      browser: command_output!(chromium_bin, ["--version"]),
      rasterizer: command_output!(pdftoppm_bin, ["-v"]),
      environment:
        System.get_env() |> Map.take(["FONTCONFIG_FILE", "FONTCONFIG_PATH", "LANG", "LC_ALL"]),
      fontconfig_sha256:
        if(fontconfig && File.regular?(fontconfig),
          do: Base.encode16(:crypto.hash(:sha256, File.read!(fontconfig)), case: :lower),
          else: nil
        ),
      browser_adapter: System.get_env("BROWSER_PARITY_BROWSER", "pipe")
    }
  end

  @doc "Prepares immutable browser artifacts for native variants; each comparison verifies their identity and copies them to its own directory."
  @spec prepare_browser_reference!(String.t(), keyword()) :: map()
  def prepare_browser_reference!(fixture_path, opts \\ []) do
    directory =
      Path.join([
        "tmp",
        "browser_parity",
        "references",
        "#{System.pid()}-#{System.unique_integer([:positive])}"
      ])

    Telemetry.measure(:shared_reference, %{fixture: Path.expand(fixture_path)}, fn ->
      prepared = prepare_browser_input!(fixture_path, Keyword.put(opts, :artifact_dir, directory))
      %{pdftoppm_bin: rasterizer, chromium_pdf: pdf, dpi: dpi} = prepared

      try do
        identity =
          browser_reference_identity(
            prepared.fixture_path,
            prepared.chromium_fixture_path,
            prepared.chromium_bin,
            rasterizer,
            prepared.render_opts,
            opts,
            dpi
          )

        key =
          if BrowserReferenceCache.candidate?(fixture_path, opts) and
               BrowserReferenceCache.eligible?(prepared.chromium_fixture_path, opts) do
            directory = Path.dirname(prepared.chromium_fixture_path)
            BrowserReferenceCache.key(Map.put(identity, :resource_directory, directory))
          end

        cached = if key, do: BrowserReferenceCache.restore(key, directory)
        cache_status = if(key, do: if(cached, do: :hit, else: :miss), else: :bypass)
        Telemetry.annotate(%{reference_cache: cache_status})

        captured =
          cached ||
            (
              requests =
                render_chromium_pdf!(
                  prepared.chromium_bin,
                  prepared.chromium_fixture_path,
                  pdf,
                  opts,
                  prepared.render_opts
                )

              pages = rasterize_pdf!(rasterizer, pdf, Path.join(directory, "chromium"), dpi)

              vector_pages =
                if Keyword.get(opts, :svg_reference) == :png,
                  do:
                    rasterize_pdf!(
                      rasterizer,
                      Path.rootname(pdf) <> "-vector.pdf",
                      Path.join(directory, "chromium-vector"),
                      72
                    ),
                  else: []

              %{
                pages: pages,
                vector_pages: vector_pages,
                embedded_fonts: command_output!(pdffonts_bin!(), [pdf]),
                requests: requests
              }
            )

        artifacts =
          directory |> Path.join("chromium*") |> Path.wildcard() |> Enum.filter(&File.regular?/1)

        reference =
          prepared
          |> Map.drop([:chromium_fixture_path, :temporary_input])
          |> Map.merge(captured)
          |> Map.merge(%{
            identity: identity,
            cache_status: cache_status,
            artifacts: artifacts,
            artifact_hashes:
              Map.new(artifacts, fn path ->
                {path, Base.encode16(:crypto.hash(:sha256, File.read!(path)), case: :lower)}
              end)
          })

        if key && is_nil(cached) do
          allowed = [prepared.chromium_fixture_path, prepared.fixture_path]

          case BrowserReferenceCache.capture_dependencies(reference.requests, allowed, directory) do
            {:ok, dependencies} ->
              BrowserReferenceCache.store(key, Map.put(reference, :dependencies, dependencies))

            :error ->
              :ok
          end
        end

        reference
      after
        if prepared.temporary_input, do: File.rm!(prepared.temporary_input)
      end
    end)
  end

  @doc "Captures reviewed page groups once and retains independent immutable artifacts for every original scenario."
  @spec prepare_fixture_page_references!(String.t(), map(), [{String.t(), keyword()}], keyword()) ::
          map()
  def prepare_fixture_page_references!(fixture_path, group, entries, opts) do
    alias NativeElixirPdfUtilities.TestSupport.{BrowserFixturePages, BrowserFixturePageValidator}
    directory = Path.dirname(Path.expand(fixture_path))
    sources = BrowserFixturePageValidator.prepare!(directory, group)
    {first_name, first_options} = hd(entries)

    original_options =
      Keyword.merge(
        default_render_opts(Path.join(directory, first_name)),
        Keyword.get(first_options, :render_opts, [])
      )

    opts =
      Keyword.put(
        opts,
        :render_opts,
        Keyword.put(
          Keyword.get(opts, :render_opts, []),
          :fonts,
          Keyword.fetch!(original_options, :fonts)
        )
      )

    BrowserFixturePageValidator.assert_generated!(
      fixture_path,
      BrowserFixturePages.build!(directory, group)
    )

    if BrowserReferenceValidator.page_profile_supported?(group["proof"], %{
         browser:
           command_output!(Keyword.get(opts, :chromium_bin, chromium_bin!()), ["--version"]),
         rasterizer: command_output!(Keyword.get(opts, :pdftoppm_bin, pdftoppm_bin!()), ["-v"]),
         fonts:
           source_fonts(
             Keyword.merge(default_render_opts(fixture_path), Keyword.get(opts, :render_opts, []))
           ),
         environment:
           System.get_env() |> Map.take(["FONTCONFIG_FILE", "FONTCONFIG_PATH", "LANG", "LC_ALL"]),
         adapter: System.get_env("BROWSER_PARITY_BROWSER", "pipe")
       }) do
      prepare_verified_page_references!(fixture_path, group, entries, opts, sources)
    else
      Telemetry.annotate(%{page_reference_bypass: :unverified_environment})
      Map.new(entries, fn {name, _} -> {name, nil} end)
    end
  end

  defp prepare_verified_page_references!(fixture_path, group, entries, opts, sources) do
    alias NativeElixirPdfUtilities.TestSupport.BrowserFixturePageValidator
    directory = Path.dirname(Path.expand(fixture_path))
    capture = prepare_browser_reference!(fixture_path, opts)
    root = capture.artifact_dir
    captured_input = Path.join(root, "captured-document.html")
    transformed_input = Path.join(root, "chromium-input.html")

    File.cp!(
      if(File.regular?(transformed_input), do: transformed_input, else: fixture_path),
      captured_input
    )

    {chromium, ranges} =
      BrowserFixturePageValidator.clean_boundaries!(File.read!(capture.chromium_pdf), sources)

    assert {:ok, browser_pdfs} = NativeElixirPdfUtilities.Split.by_ranges(chromium, ranges)

    entries
    |> Enum.zip(browser_pdfs)
    |> Enum.zip(ranges)
    |> Map.new(fn {{{name, source_opts}, browser_pdf}, range} ->
      folder = Path.join([root, "sources", name])

      input =
        prepare_browser_input!(
          Path.join(directory, name),
          Keyword.put(source_opts, :artifact_dir, folder)
        )

      identity =
        try do
          browser_reference_identity(
            input.fixture_path,
            input.chromium_fixture_path,
            input.chromium_bin,
            input.pdftoppm_bin,
            input.render_opts,
            source_opts,
            input.dpi
          )
        after
          if input.temporary_input, do: File.rm!(input.temporary_input)
        end

      BrowserReferenceValidator.assert_page_environment!(
        capture.identity,
        identity,
        group["page_mode"] != "named"
      )

      File.write!(input.chromium_pdf, browser_pdf)

      pages =
        for {global, local} <- Enum.with_index(range, 1) do
          path = Path.join(folder, "chromium-#{local}.ppm")
          File.cp!(Enum.at(capture.pages, global - 1), path)
          path
        end

      provenance = %{
        fixture: capture.fixture_path,
        input: captured_input,
        identity: capture.identity,
        original: input.fixture_path,
        pages: Enum.to_list(range),
        native_input: :original
      }

      File.write!(Path.join(folder, "page-capture.exs"), inspect(provenance, limit: :infinity))
      artifacts = Path.wildcard(Path.join(folder, "*")) |> Enum.filter(&File.regular?/1)

      Map.new([capture.chromium_pdf, captured_input | artifacts], fn path ->
        {path, Base.encode16(:crypto.hash(:sha256, File.read!(path)), case: :lower)}
      end)
      |> then(fn hashes ->
        {name,
         %{
           artifact_dir: root,
           identity: identity,
           artifacts: artifacts,
           artifact_hashes: hashes,
           pages: pages,
           vector_pages: [],
           embedded_fonts: embedded_fonts!(input.chromium_pdf),
           chromium_pdf: input.chromium_pdf,
           capture: provenance
         }}
      end)
    end)
  end

  @doc "Records the actual embedded font inventory of a PDF."
  @spec embedded_fonts!(String.t()) :: String.t()
  def embedded_fonts!(path), do: command_output!(pdffonts_bin!(), [path])

  defp source_fonts(render_opts) do
    render_opts
    |> Keyword.get(:fonts, [])
    |> Enum.map(fn font ->
      font
      |> Map.take([:family, :path, :weight, :style])
      |> Map.put(
        :sha256,
        font.path
        |> File.read!()
        |> then(&:crypto.hash(:sha256, &1))
        |> Base.encode16(case: :lower)
      )
    end)
  end

  # Both ordinary explicit-family fixtures and the native-only Number caller
  # input use the same installed Liberation source directory.
  defp liberation_font_directory(fixture_path) do
    directory =
      ["/usr/share/fonts/liberation", "/usr/share/fonts/truetype/liberation"]
      |> Enum.find(&File.regular?(Path.join(&1, "LiberationSans-Regular.ttf")))

    assert directory,
           "Install Liberation Sans to compare #{fixture_path} with identical font files"

    directory
  end

  @doc "Adds scenario fonts to the existing exact reference faces and page options."
  @spec render_options_with_fonts(String.t(), [map()]) :: keyword()
  def render_options_with_fonts(fixture_path, fonts),
    do: Keyword.update!(default_render_opts(fixture_path), :fonts, &(&1 ++ fonts))

  defp default_render_opts(fixture_path) do
    page_opts =
      fixture_path
      |> fixture_page_options()
      |> Keyword.put(:base_url, Path.dirname(fixture_path))

    font_dir = Paths.project("priv/fonts/dejavu")

    fonts = [
      %{family: "DejaVu Sans", path: Path.join(font_dir, "DejaVuSans.ttf"), weight: 400},
      %{family: "DejaVu Sans", path: Path.join(font_dir, "DejaVuSans-Bold.ttf"), weight: 700},
      %{
        family: "DejaVu Sans",
        path: Path.join(font_dir, "DejaVuSans-Oblique.ttf"),
        weight: 400,
        style: :italic
      },
      %{
        family: "DejaVu Sans",
        path: Path.join(font_dir, "DejaVuSans-BoldOblique.ttf"),
        weight: 700,
        style: :italic
      }
    ]

    fonts =
      case String.contains?(File.read!(fixture_path), "Liberation Sans") do
        true ->
          liberation_dir = liberation_font_directory(fixture_path)

          fonts ++
            [
              %{
                family: "Liberation Sans",
                path: Path.join(liberation_dir, "LiberationSans-Regular.ttf"),
                weight: 400
              },
              %{
                family: "Liberation Sans",
                path: Path.join(liberation_dir, "LiberationSans-Bold.ttf"),
                weight: 700
              }
            ]

        false ->
          fonts
      end

    fonts =
      if String.contains?(File.read!(fixture_path), "DejaVu Sans Mono") do
        fonts ++
          Enum.map(
            [
              {"", 400, :normal},
              {"-Bold", 700, :normal},
              {"-Oblique", 400, :italic},
              {"-BoldOblique", 700, :italic}
            ],
            fn {suffix, weight, style} ->
              %{
                family: "DejaVu Sans Mono",
                path: Path.join(font_dir, "DejaVuSansMono#{suffix}.ttf"),
                weight: weight,
                style: style
              }
            end
          )
      else
        fonts
      end

    fonts =
      if String.contains?(File.read!(fixture_path), "STIX Two Math") do
        fonts ++
          [
            %{
              family: "STIX Two Math",
              path: Paths.project("priv/fonts/stix/STIXTwoMath-Regular.ttf"),
              weight: 400,
              style: :normal
            }
          ]
      else
        fonts
      end

    fonts =
      if String.contains?(File.read!(fixture_path), "Math Glyph Test Reference") do
        fonts ++
          [
            %{
              family: "Math Glyph Test Reference",
              weight: 400,
              style: :normal,
              path: Paths.fixture("html_to_pdf/browser_parity/assets/math-glyph-reference.ttf")
            }
          ]
      else
        fonts
      end

    fonts =
      if String.contains?(File.read!(fixture_path), "Math Row Test Reference") do
        fonts ++
          [
            %{
              family: "Math Row Test Reference",
              weight: 400,
              style: :normal,
              path: Paths.fixture("html_to_pdf/browser_parity/assets/math-row-reference.ttf")
            }
          ]
      else
        fonts
      end

    fonts =
      if String.contains?(File.read!(fixture_path), "Math Stretch Test Reference") do
        fonts ++
          [
            %{
              family: "Math Stretch Test Reference",
              weight: 400,
              style: :normal,
              path: Paths.fixture("html_to_pdf/browser_parity/assets/math-stretch-reference.ttf")
            }
          ]
      else
        fonts
      end

    fonts =
      if String.contains?(File.read!(fixture_path), "Math Operator Core Reference") do
        fonts ++
          [
            %{
              family: "Math Operator Core Reference",
              weight: 400,
              style: :normal,
              path:
                Paths.fixture(
                  "html_to_pdf/browser_parity/assets/math-operator-core-reference.ttf"
                )
            }
          ]
      else
        fonts
      end

    Enum.each(fonts, fn font ->
      assert File.regular?(font.path), "Missing bundled browser parity font: #{font.path}"
    end)

    Keyword.put(page_opts, :fonts, fonts)
  end

  defp fixture_page_options(fixture_path) do
    case raw_fixture_page_options(fixture_path) do
      {:ok, []} -> [page_size: {612, 792}, margin: 0]
      {:ok, page_options} -> page_options
      {:error, :invalid_css} -> [page_size: {612, 792}, margin: 0]
    end
  end

  defp raw_fixture_page_options(fixture_path) do
    fixture_path
    |> File.read!()
    |> CssParser.page_options()
  end

  defp chromium_bin! do
    System.get_env("CHROMIUM_BIN") ||
      System.find_executable("chromium") ||
      System.find_executable("chromium-browser") ||
      System.find_executable("google-chrome") ||
      System.find_executable("google-chrome-stable") ||
      flunk("Set CHROMIUM_BIN to a Chromium-compatible browser binary for browser parity tests")
  end

  defp pdftoppm_bin! do
    System.get_env("PDFTOPPM_BIN") ||
      System.find_executable("pdftoppm") ||
      flunk("Set PDFTOPPM_BIN to pdftoppm for browser parity tests")
  end

  defp pdffonts_bin! do
    System.find_executable("pdffonts") ||
      flunk("Install pdffonts from Poppler to record the fonts used by browser parity tests")
  end

  defp command_output!(command, args) do
    # Executables stay fixed within a test VM. Font inventories depend on each
    # PDF and must still run for every comparison.
    cacheable? = args in [["--version"], ["-v"]]
    key = {__MODULE__, :version, command, args}
    cached = if cacheable?, do: :persistent_term.get(key, nil)

    if cached do
      cached
    else
      case Telemetry.measure(:inspection, %{command: command, arguments: args}, fn ->
             System.cmd(command, args, stderr_to_stdout: true)
           end) do
        {output, 0} ->
          output = String.trim(output)
          if cacheable?, do: :persistent_term.put(key, output)
          output

        {output, status} ->
          flunk("#{command} failed with status #{status}: #{output}")
      end
    end
  end

  defp render_chromium_pdf!(chromium_bin, fixture_path, output_path, opts, render_opts) do
    if Keyword.get(opts, :svg_reference) == :png or
         Keyword.get(opts, :compositor_reference) == :png do
      {:ok, {width, height}} =
        NativeElixirPdfUtilities.HtmlToPdf.PageGeometry.normalize_page_size(
          Keyword.fetch!(render_opts, :page_size)
        )

      {:ok, margin} =
        NativeElixirPdfUtilities.HtmlToPdf.PageGeometry.normalize_margins(
          Keyword.get(render_opts, :margin, 0)
        )

      NativeElixirPdfUtilities.TestSupport.ChromiumPool.print_pdf!(
        chromium_bin,
        fixture_path,
        output_path,
        %{
          width: (width - margin.left - margin.right) / 0.75,
          height: (height - margin.top - margin.bottom) / 0.75,
          scale: NativeElixirPdfUtilities.Limits.get(:svg_raster_scale),
          mode: if(Keyword.get(opts, :compositor_reference) == :png, do: :compositor, else: :svg)
        },
        request_observer: self()
      )
    else
      if System.get_env("BROWSER_PARITY_BROWSER") == "cli" do
        render_chromium_cli!(chromium_bin, fixture_path, output_path)
      else
        NativeElixirPdfUtilities.TestSupport.ChromiumPool.print_pdf!(
          chromium_bin,
          fixture_path,
          output_path,
          nil,
          request_observer: self()
        )
      end
    end

    collect_browser_requests([])
  end

  defp collect_browser_requests(requests) do
    receive do
      {:chromium_request, _pid, url} -> collect_browser_requests([url | requests])
    after
      0 -> Enum.uniq(requests)
    end
  end

  defp render_chromium_cli!(chromium_bin, fixture_path, output_path) do
    profile_dir = Path.join(Path.dirname(output_path), "chromium-profile")
    File.mkdir_p!(Path.join(profile_dir, "Default"))

    File.write!(
      Path.join([profile_dir, "Default", "Preferences"]),
      :json.encode(%{profile: %{default_content_setting_values: %{javascript: 2}}})
    )

    args = [
      "--headless",
      "--no-sandbox",
      "--disable-gpu",
      "--disable-dev-shm-usage",
      "--user-data-dir=#{Path.expand(profile_dir)}",
      "--allow-file-access-from-files",
      "--run-all-compositor-stages-before-draw",
      "--virtual-time-budget=1000",
      "--no-pdf-header-footer",
      "--print-to-pdf=#{output_path}",
      file_url(fixture_path)
    ]

    case System.cmd(chromium_bin, args, stderr_to_stdout: true) do
      {output, 0} ->
        assert File.exists?(output_path),
               "Chromium completed but did not write #{output_path}: #{output}"

        File.rm_rf!(profile_dir)

      {output, status} ->
        flunk("""
        Chromium PDF rendering failed with status #{status}
        command: #{chromium_bin} #{Enum.join(args, " ")}
        output:
        #{output}
        """)
    end
  end

  @doc "Builds equivalent CSS artwork for the fixed horizontal-rule fixture's pinned HTML presentation hints."
  @spec horizontal_rule_reference(String.t()) :: String.t()
  def horizontal_rule_reference(html) do
    # Chromium 151 sets hr color as background/border color and implements size
    # as content height, including invalid/nonpositive sizes. Pinned HTML instead
    # specifies color and, for color/noshade, half-size border widths. Keep every
    # native case unchanged; supply independent, explicit CSS to the browser.
    css = """
    <style>
    hr {color:#808080;background-color:transparent;border-color:#808080;}
    hr[color="RebeccaPurple"] {color:#663399;border-color:#663399;}
    hr[color="chucknorris"] {color:#c00000;border-color:#c00000;}
    hr[color="#abc"] {color:#aabbcc;border-color:#aabbcc;}
    hr[color="#abcdef12"] {color:#abde12;border-color:#abde12;}
    hr[color="red"] {color:#ff0000;border-color:#ff0000;}
    hr[color="navy"] {color:#000080;border-color:#000080;}
    hr[color="goldenrod"] {color:#daa520;border-color:#daa520;}
    hr[size="0"],hr[size="-1"] {height:auto;border-bottom-width:1px;}
    hr[size="0"][noshade] {border-width:0;}
    hr[size="1"][noshade] {height:auto;border-width:0.5px;}
    hr[size="3"][noshade],hr[size="3"][color] {height:auto;border-width:1.5px;}
    hr[size="8"][color] {height:auto;border-width:4px;}
    </style>
    """

    String.replace(html, "</head>", css <> "</head>", global: false)
  end

  defp chromium_fixture_path!(fixture_path, artifact_dir, opts, render_opts) do
    page_size =
      Keyword.get(opts, :chromium_page_size) ||
        chromium_default_page_size(fixture_path, render_opts)

    page_furniture = Keyword.get(opts, :chromium_page_furniture)
    fonts = Keyword.get(render_opts, :fonts, [])

    chromium_transform = Keyword.get(opts, :chromium_transform)

    case {page_size, page_furniture, fonts, chromium_transform} do
      {nil, nil, [], nil} ->
        {fixture_path, nil}

      _configured ->
        chromium_fixture_path = Path.join(artifact_dir, "chromium-input.html")

        html = File.read!(fixture_path)
        html = if chromium_transform, do: chromium_transform.(html), else: html

        html
        |> maybe_inject_chromium_fonts(fonts)
        |> maybe_inject_chromium_page_css(page_size)
        |> maybe_inject_chromium_page_furniture(
          page_furniture,
          Keyword.get(opts, :chromium_page_margin, 0)
        )
        |> maybe_inject_chromium_page_margin_css(Keyword.get(opts, :chromium_page_margin_css))
        |> then(fn html ->
          # Native rendering consumes a UTF-8 string. Declare that same encoding
          # before injected CSS can push authored metadata beyond the prescan.
          input =
            case html do
              <<239, 187, 191, _rest::binary>> -> html
              _ -> [<<239, 187, 191>>, html]
            end

          File.write!(chromium_fixture_path, input)
        end)

        # Font injection must preserve the original document's resource directory.
        # Loading the artifact copy changes relative authored image/child URLs.
        # Retain that exact evidence copy while loading a temporary sibling;
        # source markup/resource references receive no reference transformation.
        temporary_input =
          Path.join(
            Path.dirname(fixture_path),
            ".chromium-input-#{System.pid()}-#{System.unique_integer([:positive])}.html"
          )

        File.cp!(chromium_fixture_path, temporary_input)
        {temporary_input, temporary_input}
    end
  end

  defp maybe_inject_chromium_fonts(html, fonts) do
    declarations =
      Enum.map_join(fonts, "\n", fn font ->
        family = Map.fetch!(font, :family)
        path = Map.fetch!(font, :path)
        weight = Map.get(font, :weight, 400)
        style = Map.get(font, :style, :normal)

        "@font-face { font-family: #{inspect(family)}; src: url(#{inspect(file_url(path))}) format(\"truetype\"); font-weight: #{weight}; font-style: #{style}; }"
      end)

    case declarations do
      "" ->
        html

      declarations ->
        style = "<style>\n#{declarations}\n</style>"

        case Regex.run(~r/<head\b[^>]*>/iu, html) do
          [head_tag] -> String.replace(html, head_tag, head_tag <> "\n" <> style, global: false)
          _ -> style <> "\n" <> html
        end
    end
  end

  defp maybe_inject_chromium_page_css(html, page_size) do
    case page_size do
      nil -> html
      page_size -> inject_chromium_page_css(html, page_size)
    end
  end

  defp maybe_inject_chromium_page_furniture(html, page_furniture, margin) do
    case {page_furniture, margin} do
      {nil, _margin} ->
        html

      {page_furniture, margin} when is_list(page_furniture) and is_number(margin) ->
        header = Keyword.get(page_furniture, :header, "")
        footer = Keyword.get(page_furniture, :footer, "")

        furniture = """
        <style>
          .browser-parity-running-header,
          .browser-parity-running-footer {
            position: fixed;
            left: 0;
            right: 0;
          }
          .browser-parity-running-header { top: -#{margin}pt; }
          .browser-parity-running-footer { bottom: -#{margin}pt; }
        </style>
        <div class="browser-parity-running-header">#{header}</div>
        <div class="browser-parity-running-footer">#{footer}</div>
        """

        case Regex.run(~r/<body\b[^>]*>/iu, html) do
          [body_tag] ->
            String.replace(html, body_tag, body_tag <> "\n" <> furniture, global: false)

          _ ->
            furniture <> "\n" <> html
        end
    end
  end

  defp maybe_inject_chromium_page_margin_css(html, css) do
    case css do
      nil ->
        html

      css when is_binary(css) ->
        style = "<style>\n#{css}\n</style>"

        case Regex.run(~r/<head\b[^>]*>/iu, html) do
          [head_tag] -> String.replace(html, head_tag, head_tag <> "\n" <> style, global: false)
          _ -> style <> "\n" <> html
        end
    end
  end

  defp chromium_default_page_size(fixture_path, render_opts) do
    case raw_fixture_page_options(fixture_path) do
      {:ok, []} -> Keyword.get(render_opts, :page_size)
      _page_options -> nil
    end
  end

  defp inject_chromium_page_css(html, page_size) do
    page_css = """
    <style>
      @page { size: #{chromium_page_size_css(page_size)}; margin: 0; }
      html, body { margin: 0; }
    </style>
    """

    case Regex.run(~r/<head\b[^>]*>/iu, html) do
      [head_tag] -> String.replace(html, head_tag, head_tag <> "\n" <> page_css, global: false)
      _ -> html <> "\n" <> page_css
    end
  end

  defp chromium_page_size_css(page_size) do
    case page_size do
      :a4 ->
        "A4"

      :letter ->
        "letter"

      {width, height}
      when is_number(width) and is_number(height) and width <= 20 and height <= 20 ->
        "#{width}in #{height}in"

      {width, height} when is_number(width) and is_number(height) ->
        "#{width}pt #{height}pt"
    end
  end

  defp file_url(path) do
    path
    |> Path.expand()
    |> URI.encode()
    |> then(&"file://#{&1}")
  end

  defp rasterize_pdf!(pdftoppm_bin, pdf_path, output_prefix, dpi) do
    Telemetry.measure(:rasterization, %{pdf: pdf_path, dpi: dpi}, fn ->
      case System.cmd(pdftoppm_bin, ["-r", to_string(dpi), pdf_path, output_prefix],
             stderr_to_stdout: true
           ) do
        {_output, 0} ->
          pages =
            output_prefix
            |> Kernel.<>("-*.ppm")
            |> Path.wildcard()
            |> Enum.sort_by(&page_number/1)

          assert pages != [], "pdftoppm completed but produced no PPM pages for #{pdf_path}"

          canvases =
            Enum.map(pages, fn path ->
              # Poppler emits a binary PPM with three header lines. Read only
              # those lines here; the comparator owns the full pixel read.
              {:ok, canvas} =
                File.open(path, [:read, :binary], fn file ->
                  "P6\n" = IO.binread(file, :line)

                  [width, height] =
                    file |> IO.binread(:line) |> String.split() |> Enum.map(&String.to_integer/1)

                  %{path: path, width: width, height: height, pixels: width * height}
                end)

              canvas
            end)

          Telemetry.annotate(%{raster_pages: canvases, page_count: length(canvases)})
          pages

        {output, status} ->
          flunk("""
          PDF rasterization failed with status #{status}
          command: #{pdftoppm_bin} -r #{dpi} #{pdf_path} #{output_prefix}
          output:
          #{output}
          """)
      end
    end)
  end

  defp page_number(path) do
    case Regex.run(~r/-(\d+)\.ppm\z/, path) do
      [_match, number] -> String.to_integer(number)
      _ -> 0
    end
  end

  defp compare_page!(chromium_page, native_page, page_number, artifact_dir, opts) do
    chromium = read_ppm!(chromium_page)
    native = read_ppm!(native_page)

    Telemetry.annotate(%{
      reference_pixels: chromium.width * chromium.height,
      native_pixels: native.width * native.height
    })

    width_delta = abs(native.width - chromium.width)
    height_delta = abs(native.height - chromium.height)

    # The existing page-box tolerance is one PDF point. Keep that physical
    # tolerance when comparing SVGs at their actual PNG output density.
    pixel_tolerance =
      if Keyword.get(opts, :svg_reference) == :png, do: Keyword.fetch!(opts, :dpi) / 72, else: 1

    assert width_delta <= pixel_tolerance and height_delta <= pixel_tolerance,
           """
           Browser parity page dimensions differ on page #{page_number}
           chromium: #{chromium.width}x#{chromium.height}
           native: #{native.width}x#{native.height}
           artifacts: #{Path.expand(artifact_dir)}
           """

    comparison_width = min(chromium.width, native.width)
    comparison_height = min(chromium.height, native.height)

    stats =
      diff_stats(
        crop_pixels(chromium, comparison_width, comparison_height),
        crop_pixels(native, comparison_width, comparison_height)
      )

    regions =
      for {name, {source_x, source_y, source_width, source_height}} <-
            opts
            |> Keyword.get(:page_regions, %{})
            |> Map.get(page_number, Keyword.get(opts, :regions, [])) do
        scale =
          if Keyword.get(opts, :svg_reference) == :png,
            do: Keyword.fetch!(opts, :dpi) / 72,
            else: 1

        x = round(source_x * scale)
        y = round(source_y * scale)
        width = round((source_x + source_width) * scale) - x
        height = round((source_y + source_height) * scale) - y
        assert x >= 0 and y >= 0 and width > 0 and height > 0
        assert x + width <= comparison_width and y + height <= comparison_height

        reference = crop_pixels(chromium, width, height, x, y)
        actual = crop_pixels(native, width, height, x, y)
        thresholds = opts |> Keyword.get(:region_thresholds, %{}) |> Map.get(name, %{})

        # Each sample retains its own denominator. Blank neighbors cannot dilute
        # a regression, and sparse artwork must still paint visible pixels.
        Map.merge(diff_stats(reference, actual), %{
          name: name,
          bounds: {x, y, width, height},
          max_changed_ratio:
            Map.get(thresholds, :max_changed_ratio, Keyword.fetch!(opts, :max_changed_ratio)),
          max_average_delta:
            Map.get(thresholds, :max_average_delta, Keyword.get(opts, :max_average_delta, 0.03)),
          minimum_ink_pixels: ceil(20 * scale * scale),
          native_ink_pixels:
            for <<r, g, b <- actual>>, reduce: 0 do
              ink -> if min(r, min(g, b)) < 243, do: ink + 1, else: ink
            end
        })
      end

    Map.merge(stats, %{page: page_number, regions: regions})
  end

  defp visual_change_stats!(before, after_image, page_number, artifact_dir) do
    assert {before.width, before.height} == {after_image.width, after_image.height},
           "Visual comparison page dimensions changed on page #{page_number}; artifacts: #{Path.expand(artifact_dir)}"

    initial = %{
      changed_pixels: 0,
      min_x: before.width,
      min_y: before.height,
      max_x: 0,
      max_y: 0
    }

    changes =
      Enum.reduce(0..(before.width * before.height - 1), initial, fn pixel, acc ->
        offset = pixel * 3

        changed? =
          Enum.any?(0..2, fn channel ->
            abs(
              :binary.at(before.pixels, offset + channel) -
                :binary.at(after_image.pixels, offset + channel)
            ) > 12
          end)

        case changed? do
          true ->
            x = rem(pixel, before.width)
            y = div(pixel, before.width)

            %{
              changed_pixels: acc.changed_pixels + 1,
              min_x: min(acc.min_x, x),
              min_y: min(acc.min_y, y),
              max_x: max(acc.max_x, x),
              max_y: max(acc.max_y, y)
            }

          false ->
            acc
        end
      end)

    %{
      page: page_number,
      width: before.width,
      height: before.height,
      changed_pixels: changes.changed_pixels,
      changed_ratio: changes.changed_pixels / (before.width * before.height),
      bounds: {changes.min_x, changes.min_y, changes.max_x, changes.max_y}
    }
  end

  defp crop_pixels(image, width, height, x \\ 0, y \\ 0) do
    row_size = image.width * 3
    cropped_row_size = width * 3

    0..(height - 1)
    |> Enum.map(fn row ->
      binary_part(image.pixels, (row + y) * row_size + x * 3, cropped_row_size)
    end)
    |> IO.iodata_to_binary()
  end

  @doc "Reads an existing Poppler RGB page without performing another rasterization."
  @spec read_ppm!(String.t()) :: %{width: pos_integer(), height: pos_integer(), pixels: binary()}
  def read_ppm!(path) do
    binary = File.read!(path)

    with {"P6", offset} <- next_ppm_token(binary, 0),
         {width, offset} <- next_integer_token(binary, offset),
         {height, offset} <- next_integer_token(binary, offset),
         {255, offset} <- next_integer_token(binary, offset),
         offset <- skip_single_whitespace(binary, offset),
         pixels <- binary_part(binary, offset, byte_size(binary) - offset) do
      %{width: width, height: height, pixels: pixels}
    else
      _ -> flunk("Unsupported or invalid PPM output: #{path}")
    end
  end

  defp next_integer_token(binary, offset) do
    case next_ppm_token(binary, offset) do
      {token, next_offset} -> {String.to_integer(token), next_offset}
      nil -> nil
    end
  end

  defp next_ppm_token(binary, offset) do
    offset = skip_ppm_ignored(binary, offset)

    case offset < byte_size(binary) do
      true ->
        end_offset = scan_token_end(binary, offset)
        {binary_part(binary, offset, end_offset - offset), end_offset}

      false ->
        nil
    end
  end

  defp skip_ppm_ignored(binary, offset) do
    cond do
      offset >= byte_size(binary) ->
        offset

      :binary.at(binary, offset) in ~c[ \t\r\n] ->
        skip_ppm_ignored(binary, offset + 1)

      :binary.at(binary, offset) == ?# ->
        skip_ppm_ignored(binary, skip_comment(binary, offset + 1))

      true ->
        offset
    end
  end

  defp skip_comment(binary, offset) do
    cond do
      offset >= byte_size(binary) -> offset
      :binary.at(binary, offset) == ?\n -> offset + 1
      true -> skip_comment(binary, offset + 1)
    end
  end

  defp scan_token_end(binary, offset) do
    cond do
      offset >= byte_size(binary) -> offset
      :binary.at(binary, offset) in ~c[ \t\r\n] -> offset
      true -> scan_token_end(binary, offset + 1)
    end
  end

  defp skip_single_whitespace(binary, offset) do
    case offset < byte_size(binary) and :binary.at(binary, offset) in ~c[ \t\r\n] do
      true -> offset + 1
      false -> offset
    end
  end

  @doc "Checks a decoded preview against the independent raster of the same PDF page."
  @spec assert_preview!(binary(), map()) :: map()
  def assert_preview!(png, reference) do
    assert {:ok, preview} = NativeElixirPdfUtilities.HtmlToPdf.PngDecoder.decode(png, nil, false)
    assert preview.width_px == reference.width
    assert preview.height_px == reference.height
    refute Map.has_key?(preview, :alpha_data)
    diff = diff_stats(reference.pixels, preview.data)
    assert diff.changed_ratio < 0.01
    assert diff.average_delta <= 0.01
    preview
  end

  @doc "Compares equally sized RGB rasters with the browser suite's per-channel threshold."
  @spec diff_stats(binary(), binary()) :: map()
  def diff_stats(chromium_pixels, native_pixels) do
    diff_stats(chromium_pixels, native_pixels, {0, 0, 0, 0})
  end

  defp diff_stats(chromium_pixels, native_pixels, {changed, count, delta, maximum}) do
    case {chromium_pixels, native_pixels} do
      {<<>>, <<>>} ->
        normalize_diff_stats(%{
          changed_pixels: changed,
          total_pixels: count,
          total_delta: delta,
          max_channel_delta: maximum
        })

      {<<chunk::binary-size(192), reference::binary>>,
       <<chunk::binary-size(192), actual::binary>>} ->
        # An identical run of 64 pixels contributes only to the denominator.
        diff_stats(reference, actual, {changed, count + 64, delta, maximum})

      {<<r, g, b, reference::binary>>, <<nr, ng, nb, actual::binary>>} ->
        red = abs(r - nr)
        green = abs(g - ng)
        blue = abs(b - nb)
        pixel_maximum = max(red, max(green, blue))

        diff_stats(reference, actual, {
          changed + if(pixel_maximum > 12, do: 1, else: 0),
          count + 1,
          delta + red + green + blue,
          max(maximum, pixel_maximum)
        })
    end
  end

  defp normalize_diff_stats(stats) do
    %{
      changed_pixels: stats.changed_pixels,
      total_pixels: stats.total_pixels,
      changed_ratio: stats.changed_pixels / stats.total_pixels,
      average_delta: stats.total_delta / (stats.total_pixels * 3 * 255),
      max_channel_delta: stats.max_channel_delta
    }
  end

  defp changed_ratio_within_limit?(ratio, limit) do
    # Smaller ceilings stay strict. An explicit 100% allowance can include 100%,
    # while the independent average-color and visible-ink checks still apply.
    ratio < limit or (limit == 1.0 and ratio == 1.0)
  end

  defp max_stat(stats, key) do
    case stats do
      [] ->
        0.0

      stats ->
        stats
        |> Enum.map(&Map.fetch!(&1, key))
        |> Enum.max()
    end
  end
end
