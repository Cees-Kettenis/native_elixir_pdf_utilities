defmodule NativeElixirPdfUtilities.Validators.RenderValidatorTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.TestSupport.ResourceBudget
  alias NativeElixirPdfUtilities.Validators.RenderValidator

  test "defaults and explicit controls use one scale and one page selection" do
    assert {:ok,
            %{
              pages: [2],
              sizing: {:dpi, 144},
              annotations: true,
              background: "#ffffff",
              format: :png
            }} =
             RenderValidator.options(:page, 2, [])

    assert {:ok, %{sizing: {:width, 200}}} = RenderValidator.options(:thumbnail, 1, [])

    assert {:ok, %{sizing: {:width, 1200}, columns: 4, pages: :all}} =
             RenderValidator.options(:contact_sheet, nil, [])

    assert {:ok,
            %{
              pages: [3, 1..2],
              password: "pass",
              format: :rgba,
              background: nil,
              annotations: false,
              sizing: {:height, 100}
            }} =
             RenderValidator.options(:pages, nil,
               pages: [3, 1..2],
               password: "pass",
               format: :rgba,
               background: :transparent,
               annotations: false,
               height: 100
             )

    assert {:ok, %{background: "#0dE1F2"}} =
             RenderValidator.options(:page, 1, background: "#0dE1F2")
  end

  test "rejects invalid or ambiguous rendering requests before opening the input" do
    for opts <- [
          nil,
          [:width],
          [pages: [1]],
          [dpi: 1, dpi: 2],
          [width: 10, dpi: 72],
          [height: 20, width: 20],
          [width: 0],
          [height: 1.2],
          [dpi: -1],
          [height: "10"],
          [annotations: :yes],
          [format: :jpeg],
          [password: 999],
          [region: nil],
          [region: [2, 0, 1, 1]],
          [region: [-1, 0, 2, 2]],
          [region: [0, 0, 1, "b"]],
          [background: "#ffffff "],
          [background: "#abcdgg"]
        ] do
      assert {:error,
              {:invalid_options, %{stage: :options, reason: :invalid_options, message: message}}} =
               RenderValidator.options(:page, 1, opts)

      assert message != ""
    end

    for opts <- [[height: 1], [dpi: 72], [region: [0, 0, 1, 1]], [columns: 0]] do
      assert {:error, {:invalid_options, %{stage: :options}}} =
               RenderValidator.options(:contact_sheet, nil, opts)
    end

    for number <- [0, 1..2] do
      assert {:error, {:invalid_page_selection, %{stage: :page_selection}}} =
               RenderValidator.options(:thumbnail, number, [])
    end
  end

  test "prepares only requested pages in caller order, using rotated crop boxes and user units" do
    document = context()
    {:ok, options} = RenderValidator.options(:pages, nil, pages: [3, 1..2], dpi: 36)

    assert {:ok,
            [
              %{width: 50, height: 25},
              %{width: 50, height: 100},
              %{width: 120, height: 60, tiles: [tile]}
            ]} =
             RenderValidator.layout(document, options)

    assert tile.page.page_number == 2
    assert tile.region == [0, 0, 240.0, 120.0]
    assert tile.scale == 0.5

    {:ok, options} = RenderValidator.options(:page, 2, height: 9, region: [10, 20, 45, 40])

    assert {:ok, [%{width: 16, height: 9, tiles: [%{scale: 0.45, x: 0, y: 0}]}]} =
             RenderValidator.layout(document, options)

    damaged = put_in(document.pages, [%{hd(document.pages) | rotate: 10} | tl(document.pages)])
    assert {:ok, [_]} = RenderValidator.layout(damaged, options)
    {:ok, options} = RenderValidator.options(:page, 1, [])

    assert {:error, {:invalid_pdf_input, %{source: "page 1"}}} =
             RenderValidator.layout(damaged, options)
  end

  test "contact sheets preserve aspect ratios, center shorter pages and charge one canvas" do
    {:ok, options} = RenderValidator.options(:contact_sheet, nil, columns: 2, width: 210)

    assert {{:ok, [%{width: 210, height: 261, tiles: [first, second, third]}]}, 54_810} =
             ResourceBudget.measure(:max_raster_pixels, fn ->
               RenderValidator.layout(context(), options)
             end)

    assert %{width: 101, height: 202, x: 0, y: 0} = first
    assert %{width: 101, height: 51, x: 109, y: 75} = second
    assert %{width: 101, height: 51, x: 0, y: 210} = third

    {:ok, options} = RenderValidator.options(:contact_sheet, nil, pages: [3], width: 150)

    assert {:ok, [%{width: 150, height: 75, tiles: [%{width: 150}]}]} =
             RenderValidator.layout(context(), options)
  end

  test "preflight diagnoses invalid selections, dimensions, regions and unrepresentable scales" do
    for {kind, opts, reason} <- [
          {:pages, [pages: [1, 1]], :invalid_page_selection},
          {:pages, [pages: [4]], :page_out_of_bounds},
          {:contact_sheet, [width: 10], :invalid_options},
          {:pages, [width: 8193], :resource_limit_exceeded},
          {:pages, [width: 200, region: [0, 0, 1.0e-307, 1]], :invalid_options}
        ] do
      {:ok, options} = RenderValidator.options(kind, nil, opts)

      assert {:error, {^reason, %{reason: ^reason, message: message}}} =
               RenderValidator.layout(context(), options)

      assert message != ""
    end

    {:ok, options} = RenderValidator.options(:pages, nil, region: [0, 0, 100, 120.5])

    assert {:error, {:invalid_options, %{stage: :options, source: "page 2"}}} =
             RenderValidator.layout(context(), options)
  end

  defp context do
    page = %{
      ref: {1, 0},
      media_box: [0, 0, 100, 200],
      crop_box: nil,
      rotate: 0,
      resources: nil,
      dictionary: %{}
    }

    rotated = %{
      page
      | ref: {2, 0},
        crop_box: [10, 10, 70, 130],
        rotate: 90,
        dictionary: %{"UserUnit" => 2}
    }

    short = %{page | ref: {3, 0}, media_box: [0, 0, 100, 50]}
    %{document: %{}, pages: [page, rotated, short]}
  end
end

defmodule NativeElixirPdfUtilities.Validators.RenderValidatorLimitsTest do
  use ExUnit.Case, async: false

  alias NativeElixirPdfUtilities.Limits
  alias NativeElixirPdfUtilities.HtmlToPdf.PdfWriter
  alias NativeElixirPdfUtilities.Pdf.Reader
  alias NativeElixirPdfUtilities.Validators.{RenderValidator, ResourceBudgetValidator}

  test "canvases share the operation pixel budget and each fits the memory allowance" do
    limits = Limits.effective()
    on_exit(fn -> Limits.install(limits) end)
    page = %{size: {100, 100}, boxes: []}
    {:ok, pdf} = PdfWriter.render([page, page], [])
    {:ok, context} = Reader.read_context(pdf, nil)
    {:ok, options} = RenderValidator.options(:pages, nil, dpi: 72)

    for {key, limit} <- [max_raster_pixels: 19_999, max_operation_memory_bytes: 119_999] do
      Limits.install(Map.put(limits, key, limit))

      assert {:error, {:resource_limit_exceeded, %{message: message}}} =
               ResourceBudgetValidator.with_budget(fn ->
                 RenderValidator.layout(context, options)
               end)

      assert message =~ Atom.to_string(key)
    end
  end
end
