alias NativeElixirPdfUtilities.TestSupport.Paths

defmodule NativeElixirPdfUtilities.TransformTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.Info
  alias NativeElixirPdfUtilities.Merge
  alias NativeElixirPdfUtilities.Pdf.Reader
  alias NativeElixirPdfUtilities.Split
  alias NativeElixirPdfUtilities.Text
  alias NativeElixirPdfUtilities.Transform

  @fixture_directory Paths.fixture("pdf_transforms")

  test "rejects malformed PDF inputs through the shared diagnostic contract" do
    for result <- [
          Transform.pick_pages(:invalid, [1]),
          Transform.delete_pages("not a PDF", [1]),
          Transform.rotate_pages("not a PDF", 90),
          Split.by_page(:invalid),
          Split.by_ranges("not a PDF", [1..1]),
          Split.after_page("not a PDF", 1)
        ] do
      assert {:error, {:invalid_pdf_input, diagnostic}} = result
      assert diagnostic.module in [Transform, Split]
      assert is_atom(diagnostic.operation)
    end
  end

  test "regresses assembled multi-page document content, geometry, and rotation" do
    source = File.read!(Path.join(@fixture_directory, "assembled-multi-page.pdf"))

    assert {:ok, {packet, final_page}} = Split.after_page(source, 3)
    assert {:ok, "Invoice\nLabel\nReport"} = Text.extract(packet, layout: false)
    assert {:ok, "Statement"} = Text.extract(final_page, layout: false)

    assert {:ok, reordered} = Transform.pick_pages(source, [4, 2, 1])
    assert {:ok, "Statement\nLabel\nInvoice"} = Text.extract(reordered, layout: false)
    assert {:ok, sizes} = Info.page_sizes(reordered)

    assert Enum.map(sizes, &{&1.width, &1.height, &1.rotation}) == [
             {612.0, 792.0, 0},
             {300.0, 200.0, 0},
             {612.0, 792.0, 0}
           ]
  end

  test "regresses transforms applied to realistic merged and nested-page-tree fixtures" do
    assembled = File.read!(Path.join(@fixture_directory, "assembled-multi-page.pdf"))
    report = File.read!(Path.join(@fixture_directory, "nested-multi-page-report.pdf"))

    assert {:ok, merged} = Merge.merge([report, assembled])
    assert {:ok, selected} = Transform.pick_pages(merged, [7, 1..2, 5])
    assert {:ok, "Statement\nCover\nDetail\nLabel"} = Text.extract(selected, layout: false)
    refute selected =~ "Summary"
    refute selected =~ "Invoice"
    refute selected =~ "Report"
    assert {:ok, %{pages: pages}} = Reader.read(selected)
    assert length(pages) == 4
  end
end

defmodule NativeElixirPdfUtilities.TransformGlobalStateTest do
  use ExUnit.Case, async: false

  alias NativeElixirPdfUtilities.Info
  alias NativeElixirPdfUtilities.Limits
  alias NativeElixirPdfUtilities.Merge
  alias NativeElixirPdfUtilities.Pdf.Reader
  alias NativeElixirPdfUtilities.Split
  alias NativeElixirPdfUtilities.Text
  alias NativeElixirPdfUtilities.Transform
  alias NativeElixirPdfUtilities.Validators.SplitValidator
  alias NativeElixirPdfUtilities.Validators.TransformValidator

  setup do
    original_limits = Limits.effective()
    on_exit(fn -> Limits.install(original_limits) end)
    :ok
  end

  test "assembled outputs enforce byte limits including the xref and trailer" do
    original = Limits.effective()
    source = three_page_pdf()

    operations = [
      {Merge, :merge, fn -> Merge.merge([source]) end},
      {Transform, :pick_pages, fn -> Transform.pick_pages(source, [1]) end},
      {Transform, :delete_pages, fn -> Transform.delete_pages(source, [3]) end},
      {Transform, :rotate_pages, fn -> Transform.rotate_pages(source, 90) end},
      {Split, :split_by_ranges, fn -> Split.by_ranges(source, [1..3]) end}
    ]

    for {module, operation, run} <- operations do
      Limits.install(original)
      assert {:ok, result} = run.()
      output = if is_list(result), do: hd(result), else: result
      Limits.install(%{original | max_output_bytes: byte_size(output)})
      assert {:ok, ^result} = run.()
      Limits.install(%{original | max_output_bytes: byte_size(output) - 1})
      assert {:error, {:resource_limit_exceeded, diagnostic}} = run.()
      assert diagnostic.stage == :assembly_write
      assert diagnostic.reason == :resource_limit_exceeded
      assert diagnostic.module == module
      assert diagnostic.operation == operation
      assert diagnostic.message =~ "max_output_bytes"
    end

    Limits.install(%{original | max_output_bytes: 1})
    assert {:error, {:resource_limit_exceeded, %{stage: :assembly_write}}} = Merge.merge([source])
    Limits.install(original)
    assert {:ok, merged} = Merge.merge([source, source])
    assert byte_size(merged) > byte_size(source)
    Limits.install(%{original | max_output_bytes: byte_size(merged) - 1})

    assert {:error, {:resource_limit_exceeded, %{stage: :assembly_write}}} =
             Merge.merge([source, source])
  end

  test "splitting shared-resource pages scales without repeated document preparation" do
    measurements =
      for count <- [200, 400] do
        ids = Enum.to_list(3..(count + 2))
        font_id = count + 3
        content_id = count + 4

        objects =
          [
            {1, "<< /Type /Catalog /Pages 2 0 R >>"},
            {2,
             "<< /Type /Pages /Kids [#{Enum.map_join(ids, " ", &"#{&1} 0 R")}] /Count #{count} /MediaBox [0 0 100 100] /Resources << /Font << /F1 #{font_id} 0 R >> >> >>"}
          ] ++
            Enum.map(ids, &{&1, "<< /Type /Page /Parent 2 0 R /Contents #{content_id} 0 R >>"}) ++
            [
              {font_id, "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica >>"},
              {content_id, stream("BT /F1 10 Tf 10 50 Td (Shared) Tj ET")}
            ]

        source = pdf(objects)

        {outputs, work} =
          NativeElixirPdfUtilities.Operation.run(__MODULE__, :measure_split, fn ->
            {:reductions, before_work} = Process.info(self(), :reductions)
            assert {:ok, outputs} = Split.by_page(source)
            {:reductions, after_work} = Process.info(self(), :reductions)
            {outputs, after_work - before_work}
          end)

        assert length(outputs) == count

        for output <- [hd(outputs), List.last(outputs)] do
          assert {:ok, "Shared"} = Text.extract(output, layout: false)
          assert {:ok, %{pages: [_]}} = Reader.read(output)
        end

        work
      end

    [small, large] = measurements
    assert large < small * 2.8
  end

  test "rebuilding preserves values in rewritten pages and retained objects" do
    numbers = "[0.0000000005 -0.0000000005 1.0000000005 1.23456789012345]"
    expected = [5.0e-10, -5.0e-10, 1.0000000005, 1.23456789012345]

    source =
      three_page_pdf("/PrecisionValues #{numbers} /PrecisionObject 16 0 R", [{16, numbers}])

    assert {:ok, [split]} = Split.by_ranges(source, [1..3])

    for result <- [
          Merge.merge([source]),
          Transform.pick_pages(source, [1]),
          Transform.rotate_pages(source, 90),
          {:ok, split}
        ] do
      assert {:ok, rebuilt} = result
      assert {:ok, %{pages: [page | _]} = document} = Reader.read(rebuilt)
      assert {:ok, dictionary} = Reader.resolve(document, {:ref, page.ref})
      assert dictionary["PrecisionValues"] === expected
      assert {:ok, ^expected} = Reader.resolve(document, dictionary["PrecisionObject"])
    end
  end

  test "rebuilding preserves text geometry through small Form matrix coefficients" do
    source = small_matrix_pdf()

    assert {:ok, %{pages: [%{spans: [original]}]}} = Text.extract_spans(source)
    assert original.text == "Hello"
    assert_in_delta original.x, 100.0, 1.0e-10
    assert_in_delta original.end_x, 125.0, 1.0e-10

    for result <- [Merge.merge([source]), Transform.pick_pages(source, [1])] do
      assert {:ok, rebuilt} = result
      assert {:ok, %{pages: [%{spans: [actual]}]}} = Text.extract_spans(rebuilt)
      assert actual == original
    end
  end

  test "picks and reorders pages while rebuilding a readable PDF" do
    source = three_page_pdf()

    assert {:ok, transformed} = Transform.pick_pages(source, [3, 1])
    assert {:ok, %{pages: pages}} = Reader.read(transformed)
    assert length(pages) == 2
    refute transformed =~ "not retained"
    assert {:ok, "Three\nOne"} = Text.extract(transformed, layout: false)
    assert transformed =~ "/Dest"
  end

  test "deletes pages and unreachable page data from the rebuilt PDF" do
    source = three_page_pdf()

    assert {:ok, transformed} = Transform.delete_pages(source, [2..3])
    assert {:ok, %{pages: [_page]}} = Reader.read(transformed)
    assert {:ok, "One"} = Text.extract(transformed, layout: false)
    refute transformed =~ "Two"
    refute transformed =~ "Three"
    refute transformed =~ "/Dest"
    assert transformed =~ "/URI"
  end

  test "rotates selected pages relative to their effective rotations" do
    source = three_page_pdf()

    assert {:ok, transformed} = Transform.rotate_pages(source, -90, pages: [1, 2])
    assert {:ok, sizes} = Info.page_sizes(transformed)
    assert Enum.map(sizes, & &1.rotation) == [270, 0, 0]

    assert Enum.map(sizes, &{&1.width, &1.height}) == [
             {200.0, 300.0},
             {300.0, 200.0},
             {300.0, 200.0}
           ]

    assert {:ok, all_rotated} = Transform.rotate_pages(source, 90)
    assert {:ok, all_sizes} = Info.page_sizes(all_rotated)
    assert Enum.map(all_sizes, & &1.rotation) == [90, 180, 90]
  end

  test "validates picks, deletions, rotations, options, and bounds" do
    source = three_page_pdf()
    oversized_range = 1..1_000_000_000_000

    for selection <- [[], [0], [4], [2, 2], [3..1//-1], [:bad], [oversized_range]] do
      assert {:error, {reason, diagnostic}} = Transform.pick_pages(source, selection)
      assert reason in [:invalid_page_selection, :page_out_of_bounds]
      assert diagnostic.operation == :pick_pages
      assert diagnostic.module == Transform
    end

    assert {:error, {:invalid_page_selection, deletion}} =
             Transform.delete_pages(source, [1..3])

    assert deletion.message == "page deletion must leave at least one page"

    assert {:error, {:invalid_rotation, rotation}} = Transform.rotate_pages(source, 45)
    assert rotation.operation == :rotate_pages

    assert {:error, {:invalid_options, options}} =
             Transform.rotate_pages(source, 90, unknown: true)

    assert options.stage == :options
  end

  test "splits every page into independently readable PDFs" do
    assert {:ok, outputs} = three_page_pdf() |> Split.by_page()
    assert length(outputs) == 3

    assert Enum.map(outputs, fn output ->
             assert {:ok, %{pages: [_page]}} = Reader.read(output)
             assert {:ok, text} = Text.extract(output, layout: false)
             text
           end) == ["One", "Two", "Three"]
  end

  test "splits inclusive and overlapping ranges" do
    assert {:ok, [first, second]} = Split.by_ranges(three_page_pdf(), [1..2, 2..3])
    assert {:ok, "One\nTwo"} = Text.extract(first, layout: false)
    assert {:ok, "Two\nThree"} = Text.extract(second, layout: false)
  end

  test "splits after a page into exactly two non-empty PDFs" do
    assert {:ok, {before_pdf, after_pdf}} = Split.after_page(three_page_pdf(), 2)
    assert {:ok, "One\nTwo"} = Text.extract(before_pdf, layout: false)
    assert {:ok, "Three"} = Text.extract(after_pdf, layout: false)

    for split_point <- [0, 3, 4, :bad] do
      assert {:error, {:invalid_page_selection, diagnostic}} =
               Split.after_page(three_page_pdf(), split_point)

      assert diagnostic.operation == :split_after_page
    end
  end

  test "validates split ranges and split resource limits" do
    source = three_page_pdf()
    assert {:ok, context} = Reader.read_validated(source)
    oversized_range = 1..1_000_000_000_000

    for ranges <- [[], :bad, [1], [0..1], [3..1//-1], [1..4], [oversized_range]] do
      assert {:error, {reason, diagnostic}} = Split.by_ranges(source, ranges)
      assert reason in [:invalid_page_range, :invalid_page_selection, :page_out_of_bounds]
      assert diagnostic.operation == :split_by_ranges
    end

    Limits.install(%{Limits.effective() | max_entries: 2})

    assert {:error, {:resource_limit_exceeded, count_limit}} = Split.by_page(source)
    assert count_limit.message =~ "max_entries"

    assert {:error, {:resource_limit_exceeded, diagnostic}} =
             SplitValidator.prepare_each_page(context)

    assert diagnostic.message =~ "split output count"

    assert {:error, {:resource_limit_exceeded, diagnostic}} =
             SplitValidator.prepare_ranges(context, [1..1, 2..2, oversized_range])

    assert diagnostic.message =~ "split output count"

    assert {:error, {:resource_limit_exceeded, range_count_limit}} =
             Split.by_ranges(source, [1..1, 2..2, oversized_range])

    assert range_count_limit.message =~ "max_entries"

    Limits.install(%{Limits.effective() | max_entries: 1})

    assert {:error, {:resource_limit_exceeded, after_page_limit}} =
             Split.after_page(source, 1)

    assert after_page_limit.message =~ "max_entries"

    assert {:error, {:resource_limit_exceeded, diagnostic}} =
             SplitValidator.prepare_after_page(context, 1)

    assert diagnostic.message =~ "split output count"
  end

  test "handles empty documents and validates internal preparation contexts" do
    empty =
      pdf([
        {1, "<< /Type /Catalog /Pages 2 0 R >>"},
        {2, "<< /Type /Pages /Kids [] /Count 0 >>"}
      ])

    assert {:ok, []} = Split.by_page(empty)

    assert {:error, {:invalid_page_selection, %{message: "rotation requires at least one page"}}} =
             Transform.rotate_pages(empty, 90)

    assert {:error, {:invalid_page_selection, _diagnostic}} = Transform.delete_pages(empty, [])

    assert {:error, {:invalid_pdf_input, %{stage: :validation}}} =
             TransformValidator.prepare_pick(%{}, [1])

    assert {:error, {:invalid_pdf_input, %{stage: :validation}}} =
             SplitValidator.prepare_each_page(%{})

    assert {:error, {:invalid_options, _diagnostic}} =
             Transform.rotate_pages(three_page_pdf(), 90, :invalid)

    assert {:error, {:invalid_page_selection, _diagnostic}} =
             TransformValidator.expand_page_selection(:invalid, 3, false)
  end

  test "omits absent rotation and annotations and handles indirect GoTo destinations" do
    no_optional_entries =
      pdf([
        {1, "<< /Type /Catalog /Pages 2 0 R >>"},
        {2, "<< /Type /Pages /Kids [3 0 R] /Count 1 /MediaBox [0 0 100 100] >>"},
        {3, "<< /Type /Page /Parent 2 0 R >>"}
      ])

    assert {:ok, rebuilt} = Transform.pick_pages(no_optional_entries, [1])
    assert {:ok, %{pages: [page]}} = Reader.read(rebuilt)
    assert page.rotate == nil

    named_only =
      three_page_pdf("/Annots [16 0 R]", [
        {16, "<< /Type /Annot /Subtype /Link /Rect [0 0 10 10] /Dest (chapter) >>"}
      ])

    assert {:ok, without_named_destination} = Transform.pick_pages(named_only, [1])
    refute without_named_destination =~ "/Annots"

    indirect_goto =
      three_page_pdf("/Annots [16 0 R]", [
        {16, "<< /Type /Annot /Subtype /Link /Rect [0 0 10 10] /A << /S /GoTo /D 17 0 R >> >>"},
        {17, "[5 0 R /Fit]"}
      ])

    assert {:ok, retained_goto} = Transform.pick_pages(indirect_goto, [3, 1])
    assert retained_goto =~ "/GoTo"
    assert {:ok, %{pages: [_, _]}} = Reader.read(retained_goto)
  end

  test "preserves valid legacy and name-tree link destinations across rebuilt PDFs" do
    source =
      three_page_pdf(
        "/Annots [16 0 R 17 0 R]",
        [
          {16, "<< /Type /Annot /Subtype /Link /Rect [0 0 10 10] /Dest /Legacy >>"},
          {17,
           "<< /Type /Annot /Subtype /Link /Rect [0 0 10 10] /A << /S /GoTo /D (modern) >> >>"},
          {18, "<< /Names [(modern) 19 0 R] >>"},
          {19, "<< /D [4 0 R /Fit] >>"}
        ],
        "/Dests << /Legacy [5 0 R /Fit] >> /Names << /Dests 18 0 R >>"
      )

    assert {:ok, merged} = Merge.merge([source, source])
    assert link_target_pages(merged, 1) == [3, 2]
    assert link_target_pages(merged, 4) == [6, 5]

    assert {:ok, picked} = Transform.pick_pages(source, [3, 2, 1])
    assert link_target_pages(picked, 3) == [1, 2]

    assert {:ok, deleted} = Transform.delete_pages(source, [2])
    assert link_target_pages(deleted, 1) == [2]

    assert {:ok, rotated} = Transform.rotate_pages(source, 90)
    assert link_target_pages(rotated, 1) == [3, 2]

    assert {:ok, [range]} = Split.by_ranges(source, [1..3])
    assert link_target_pages(range, 1) == [3, 2]

    assert {:ok, [first, _second, _third]} = Split.by_page(source)
    assert link_target_pages(first, 1) == []
  end

  test "chained local destinations follow their source pages and keep independent actions in order" do
    source =
      three_page_pdf(
        "/Annots [16 0 R]",
        [
          {16, "<< /Subtype /Link /A << /S /URI /URI (https://example.org/) /Next 17 0 R >> >>"},
          {17,
           "[18 0 R << /S /GoToR /F (other.pdf) /D (chapter) >> 18 0 R << /S /GoTo /D /First >>]"},
          {18, "<< /S 19 0 R /D 20 0 R >>"},
          {19, "/GoTo"},
          {20, "<63686170746572>"}
        ],
        "/Names << /Dests << /Names [(chapter) [5 0 R /XYZ 10 20 null]] >> >> /Dests << /First [3 0 R /Fit] >>"
      )

    check = fn pdf, link_page, chapter ->
      assert {:ok, context} = Reader.read_validated(pdf)
      owner = Enum.at(context.pages, link_page - 1)
      [annotation] = owner.dictionary["Annots"]

      assert {:ok, %{"A" => %{"URI" => {:string, "https://example.org/"}, "Next" => next}}} =
               Reader.resolve(context.document, annotation)

      assert {:ok, actions} = Reader.resolve(context.document, next)

      remote = %{
        "S" => {:name, "GoToR"},
        "F" => {:string, "other.pdf"},
        "D" => {:string, "chapter"}
      }

      self_jump = %{"S" => {:name, "GoTo"}, "D" => [{:ref, owner.ref}, {:name, "Fit"}]}

      if chapter do
        assert [shared, ^remote, duplicate, ^self_jump] = actions
        assert {:ref, _} = shared
        assert duplicate == shared
        target = Enum.at(context.pages, chapter - 1).ref

        assert {:ok, %{"D" => [{:ref, ^target}, {:name, "XYZ"}, 10, 20, nil]}} =
                 Reader.resolve(context.document, shared)
      else
        assert actions == [remote, self_jump]
      end
    end

    assert {:ok, merged} = Merge.merge([source, source])
    check.(merged, 1, 3)
    check.(merged, 4, 6)
    assert {:ok, reordered} = Transform.pick_pages(merged, [6, 4, 1])
    check.(reordered, 2, 1)
    check.(reordered, 3, nil)
    assert {:ok, [short, full]} = Split.by_ranges(source, [1..1, 1..3])
    check.(short, 1, nil)
    check.(full, 1, 3)
  end

  test "selection removes an unavailable follow-on jump and preserves the link that owns it" do
    for destination <- ["/Missing", "[5 0 R /Fit]"], direct <- [true, false] do
      action =
        "<< /S /URI /URI (guide.html) /Next [<< /S /GoTo /D #{destination} /Next << /S /URI /URI (after-jump) >> >>] >>"

      link = "<< /Subtype /Link /A #{action} >>"

      source =
        three_page_pdf(if(direct, do: "/Annots [#{link}]", else: "/Annots [16 0 R]"), [{16, link}])

      assert {:ok, output} = Transform.pick_pages(source, [1])
      assert {:ok, context} = Reader.read_validated(output)
      [annotation] = hd(context.pages).dictionary["Annots"]
      assert {:ok, %{"A" => action}} = Reader.resolve(context.document, annotation)
      assert action == %{"S" => {:name, "URI"}, "URI" => {:string, "guide.html"}}
    end
  end

  test "a chained action with an unresolvable action type returns its resolution diagnostic" do
    source =
      three_page_pdf("/Annots [16 0 R]", [
        {16, "<< /Subtype /Link /A << /S /URI /URI (guide) /Next << /S 17 0 R >> >> >>"},
        {17, "17 0 R"}
      ])

    assert {:error, {:invalid_pdf_input, %{operation: :merge, stage: :resolution}}} =
             Merge.merge([source])
  end

  test "an omitted or null Dest keeps the named GoTo action through page imports" do
    for {entry, target} <- [
          {"", 3},
          {"/Dest null", 3},
          {"/Dest 20 0 R", 3},
          {"/Dest [4 0 R /Fit]", 2}
        ] do
      source =
        three_page_pdf(
          "/Annots [16 0 R 17 0 R]",
          [
            {16, "<< /Subtype /Link /Rect [0 0 10 10] #{entry} /A << /S /GoTo /D (target) >> >>"},
            {17,
             "<< /Subtype /Link /Rect [0 20 10 30] /A << /S /URI /URI (https://example.org/) >> >>"},
            {18, "<< /Names [(target) [5 0 R /Fit]] >>"},
            {20, "null"}
          ],
          "/Names << /Dests 18 0 R >>"
        )

      assert {:ok, merged} = Merge.merge([source, source])
      assert link_target_pages(merged, 4) == [target + 3]
      assert {:ok, reordered} = Transform.pick_pages(source, [3, 2, 1])
      assert link_target_pages(reordered, 3) == [4 - target]
      assert {:ok, deleted} = Transform.pick_pages(source, [1])
      assert link_target_pages(deleted, 1) == []
      assert {:ok, context} = Reader.read_validated(deleted)
      assert [page] = context.pages
      assert {:ok, [uri]} = Reader.resolve(context.document, page.dictionary["Annots"])

      assert {:ok, %{"A" => %{"URI" => {:string, "https://example.org/"}}}} =
               Reader.resolve(context.document, uri)
    end
  end

  test "a cyclic explicit destination retains its resolution error even with a valid action" do
    source =
      three_page_pdf("/Annots [16 0 R]", [
        {16,
         "<< /Subtype /Link /Rect [0 0 10 10] /Dest 17 0 R /A << /S /GoTo /D [4 0 R /Fit] >> >>"},
        {17, "17 0 R"}
      ])

    assert {:error, {:invalid_pdf_input, diagnostic}} = Transform.pick_pages(source, [1, 2])
    assert diagnostic.operation == :pick_pages
    assert diagnostic.stage == :resolution
    assert diagnostic.message =~ "cycle"
  end

  test "catalog-only layer definitions preserve imported text and page order" do
    source =
      three_page_pdf(
        "",
        [
          {16, "<< /Type /OCG /Name (Unused layer) >>"},
          {17, "[16 0 R]"}
        ],
        "/OCProperties << /OCGs 17 0 R /D << /BaseState /OFF >> >>"
      )

    assert {:ok, merged} = Merge.merge([source])
    assert {:ok, "One\nTwo\nThree"} = Text.extract(merged, layout: false)
    assert {:ok, picked} = Transform.pick_pages(source, [3, 1])
    assert {:ok, "Three\nOne"} = Text.extract(picked, layout: false)
    assert {:ok, [_, second, _]} = Split.by_page(source)
    assert {:ok, "Two"} = Text.extract(second)
  end

  @tag :tmp_dir
  test "flattening preserves NoRotate and ordinary appearance pixels for each page rotation", %{
    tmp_dir: dir
  } do
    alias NativeElixirPdfUtilities.Forms
    alias NativeElixirPdfUtilities.TestSupport.PdfVisualCompare

    source = fn rotation, flags, retained_rect ->
      art = "1 0 0 rg 0 0 50 20 re f 0 0 1 rg 0 0 10 5 re f"

      pdf([
        {1, "<< /Type /Catalog /Pages 2 0 R /AcroForm << /Fields [6 0 R 4 0 R] >> >>"},
        {2, "<< /Type /Pages /Count 1 /Kids [3 0 R] /Rotate #{rotation} >>"},
        {3,
         "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 240 240] /Resources << >> /Annots [6 0 R 4 0 R] >>"},
        {4,
         "<< /Subtype /Widget /FT /Tx /T (selected) /Rect [95 100 145 120] /F #{flags} /AP << /N 5 0 R >> >>"},
        {5,
         "<< /Type /XObject /Subtype /Form /BBox [0 0 50 20] /Resources << >> /Length #{byte_size(art)} >>\nstream\n#{art}\nendstream"},
        {6,
         "<< /Subtype /Widget /FT /Tx /T (kept) /Rect #{retained_rect} /F 4 /AP << /N 5 0 R >> >>"}
      ])
    end

    for rotation <- [0, 90, 180, -90], flags <- [4, 20] do
      input = source.(rotation, flags, "[10 10 20 20]")
      assert {:ok, output} = Forms.flatten(input, fields: ["selected"])
      assert {:ok, [%{name: "kept", read_only: false}]} = Forms.fields(output)

      raster = fn pdf, kind ->
        PdfVisualCompare.rasterize_pdf!(pdf,
          artifact_dir: Path.join(dir, "#{rotation}-#{flags}-#{kind}")
        )
      end

      [live] = raster.(input, "live")
      [flat] = raster.(output, "flat")

      if flags == 4 or rotation == 0 do
        assert live == flat
      else
        # Poppler antialiases the boundary of a rotated live annotation
        # differently from the same path in page content. Compare every solid
        # artwork pixel, retaining its exact position and asymmetric color.
        solid = fn pixels ->
          for <<rgb::24 <- pixels>>, into: <<>> do
            case rgb do
              0xFF0000 -> <<1>>
              0x0000FF -> <<2>>
              _ -> <<0>>
            end
          end
        end

        assert solid.(live.pixels) == solid.(flat.pixels), "rotation #{rotation}"
      end
    end

    assert {:error, {:unsupported_form, _}} =
             Forms.flatten(source.(90, 20, "[100 130 110 140]"), fields: ["selected"])

    for rotation <- [45, "99 0 R"] do
      assert {:error, _} = Forms.flatten(source.(rotation, 20, "[10 10 20 20]"))
    end
  end

  test "page assembly resolves each relative annotation URI against its own catalog" do
    pdf = fn base ->
      three_page_pdf(
        "/Annots [16 0 R 10 0 R]",
        [
          {16, "<< /Subtype /Link /Rect [0 0 1 1] /A 17 0 R >>"},
          {17, "<< /S /URI /URI (help.html) /Next 18 0 R >>"},
          {18, "[19 0 R << /S /URI /URI (direct.html) /Next null >> 19 0 R]"},
          {19, "<< /S /URI /URI (chain.html) /Next 17 0 R >>"}
        ],
        "/URI << /Base (#{base}) >>"
      )
    end

    a = pdf.("https://one.example/docs/")
    b = pdf.("https://two.example/manual/")
    assert {:ok, merged} = Merge.merge([a, b])
    assert {:ok, picked} = Transform.pick_pages(merged, [4, 1])
    assert {:ok, context} = Reader.read_validated(picked)

    for {page, target} <-
          Enum.zip(context.pages, [
            "https://two.example/manual/help.html",
            "https://one.example/docs/help.html"
          ]) do
      assert {:ok, [relative, absolute]} =
               Reader.resolve(context.document, page.dictionary["Annots"])

      assert {:ok, %{"A" => start}} = Reader.resolve(context.document, relative)

      assert {:ok, %{"URI" => {:string, ^target}, "Next" => next}} =
               Reader.resolve(context.document, start)

      assert {:ok, [shared, %{"URI" => {:string, direct}}, shared]} =
               Reader.resolve(context.document, next)

      assert {:ok, %{"URI" => {:string, chained}, "Next" => ^start}} =
               Reader.resolve(context.document, shared)

      assert direct == String.replace_suffix(target, "help.html", "direct.html")
      assert chained == String.replace_suffix(target, "help.html", "chain.html")

      assert {:ok, %{"A" => %{"URI" => {:string, "https://example.com"}}}} =
               Reader.resolve(context.document, absolute)
    end
  end

  test "URI action chains respect depth and retain relative targets without a catalog base" do
    source = fn base ->
      actions = for id <- 17..40, do: {id, "<< /S /URI /URI (step) /Next #{id + 1} 0 R >>"}

      three_page_pdf(
        "/Annots [16 0 R]",
        [
          {16, "<< /Subtype /Link /Rect [0 0 1 1] /A 17 0 R >>"}
          | actions ++ [{41, "<< /S /URI /URI (last) >>"}]
        ],
        base
      )
    end

    assert {:ok, picked} = Transform.pick_pages(source.(""), [1])
    assert {:ok, context} = Reader.read_validated(picked)
    [link] = hd(context.pages).dictionary["Annots"]
    assert {:ok, %{"A" => action}} = Reader.resolve(context.document, link)
    assert {:ok, %{"Next" => next}} = Reader.resolve(context.document, action)
    assert {:ok, %{"URI" => {:string, "step"}}} = Reader.resolve(context.document, next)

    alias NativeElixirPdfUtilities.Limits
    original = Limits.effective()

    try do
      Limits.install(%{original | max_depth: 20})

      assert {:error, {:resource_limit_exceeded, %{message: message}}} =
               Merge.merge([source.("/URI << /Base (https://example.org/) >>")])

      assert message =~ "link action chain"
    after
      Limits.install(original)
    end
  end

  test "a URI-only document resolves its base and reports missing indirect URI entries" do
    source = fn catalog, target ->
      pdf([
        {1, "<< /Type /Catalog /Pages 2 0 R /URI #{catalog} >>"},
        {2, "<< /Type /Pages /Kids [3 0 R] /Count 1 >>"},
        {3, "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 100 100] /Annots [4 0 R] >>"},
        {4, "<< /Subtype /Link /Rect [0 0 10 10] /A << /S /URI /URI #{target} >> >>"}
      ])
    end

    base = "<< /Base (https://one.example/docs/) >>"
    assert {:ok, picked} = Transform.pick_pages(source.(base, "(help.html)"), [1])
    assert {:ok, context} = Reader.read_validated(picked)
    [link] = hd(context.pages).dictionary["Annots"]

    assert {:ok, %{"A" => %{"URI" => {:string, "https://one.example/docs/help.html"}}}} =
             Reader.resolve(context.document, link)

    for input <- [source.("99 0 R", "(help.html)"), source.(base, "99 0 R")] do
      assert {:error, {:invalid_pdf_input, %{stage: :resolution}}} =
               Transform.pick_pages(input, [1])
    end
  end

  test "ordinary PDF resource names may use the optional-content keyword" do
    for fonts <- ["<< /OC 15 0 R >>", "18 0 R"] do
      source =
        three_page_pdf(
          "/Resources << /Font #{fonts} >> /Contents 19 0 R",
          [
            {16, "<< /Type /OCG /Name (Unused) >>"},
            {18, "<< /OC 15 0 R >>"},
            {19, stream("BT /OC 12 Tf 20 100 Td (Visible) Tj ET")}
          ],
          "/OCProperties << /OCGs [16 0 R] >>"
        )

      assert {:ok, picked} = Transform.pick_pages(source, [1])
      assert {:ok, "Visible"} = Text.extract(picked)
      assert {:ok, merged} = Merge.merge([source])
      assert {:ok, [first | _]} = Split.by_page(merged)
      assert {:ok, "Visible"} = Text.extract(first)
    end
  end

  @tag :tmp_dir
  test "page imports retain normal, rollover and down appearance states named OC", %{tmp_dir: dir} do
    alias NativeElixirPdfUtilities.TestSupport.PdfVisualCompare

    paint = "0 0 1 rg 0 0 20 20 re f"
    form = "/Subtype /Form /BBox [0 0 20 20] /Resources << >>"
    states = "<< /OC 6 0 R /Off 7 0 R >>"

    stamps =
      for kind <- ~w(N R D),
          indirect <- [false, true],
          do: {kind, indirect, "/Subtype /Stamp", ""}

    checkbox =
      {"N", false, "/Subtype /Widget /FT /Btn /T (Consent) /V /OC",
       "/AcroForm << /Fields [5 0 R] >>"}

    for {kind, indirect, annotation, catalog} <- [checkbox | stamps] do
      state_map = if indirect, do: "8 0 R", else: states
      normal = if kind == "N", do: "", else: "/N 6 0 R"
      appearance = "<< #{normal} /#{kind} #{state_map} >>"
      ap = if indirect, do: "9 0 R", else: appearance

      source =
        layer_import_pdf(
          "/Annots [5 0 R]",
          [
            {5, "<< #{annotation} /Rect [10 10 30 30] /F 4 /AS /OC /AP #{ap} >>"},
            {6, stream(paint, form)},
            {7, stream("", form)},
            {8, states},
            {9, appearance}
          ],
          catalog
        )

      assert {:ok, merged} = Merge.merge([source])
      assert {:ok, picked} = Transform.pick_pages(source, [1])
      assert {:ok, [split]} = Split.by_page(source)

      for output <- [merged, picked, split] do
        assert {:ok, context} = Reader.read_validated(output)
        [page] = context.pages
        assert {:ok, [annot]} = Reader.resolve(context.document, page.dictionary["Annots"])

        assert {:ok, %{"AS" => {:name, "OC"}, "AP" => ap}} =
                 Reader.resolve(context.document, annot)

        assert {:ok, appearances} = Reader.resolve(context.document, ap)

        assert {:ok, %{"OC" => on, "Off" => off}} =
                 Reader.resolve(context.document, appearances[kind])

        assert {:ok, ^paint} = Reader.decoded_stream(context.document, on)
        assert {:ok, ""} = Reader.decoded_stream(context.document, off)
      end

      if kind == "N" do
        raster = fn pdf -> PdfVisualCompare.rasterize_pdf!(pdf, artifact_dir: dir) end
        assert [%{width: 100, pixels: pixels}] = expected = raster.(source)
        # Older Poppler versions paint only direct state dictionaries.
        unless indirect, do: assert(binary_part(pixels, (80 * 100 + 20) * 3, 3) == <<0, 0, 255>>)
        for pdf <- [merged, picked, split], do: assert(raster.(pdf) == expected)
      end
    end
  end

  @tag :tmp_dir
  test "spot inks named OC survive page assembly and artwork import", %{tmp_dir: dir} do
    alias NativeElixirPdfUtilities.{HtmlToPdf.PdfWriter, Stamp, TestSupport.PdfVisualCompare}

    tint = "<< /FunctionType 2 /Domain [0 1] /C0 [1] /C1 [0] /N 1 >>"
    gain = "<< /FunctionType 2 /Domain [0 1] /C0 [0] /C1 [1] /N 1 >>"

    device_n =
      for attributes <- [
            "/Colorants << /OC [/Separation /OC /DeviceGray 6 0 R] >>",
            "/MixingHints << /PrintingOrder [/OC] /Solidities << /OC 1 >> >>",
            "/MixingHints << /PrintingOrder [/OC] /DotGain << /OC 7 0 R >> >>"
          ] do
        {"/ColorSpace << /Spot [/DeviceN [/OC] /DeviceGray 6 0 R << #{attributes} >>] >>",
         "/Spot cs 1 scn", tint, gain}
      end

    halftone =
      {"/ExtGState << /G << /HT 6 0 R >> >>", "/G gs 0.5 g",
       "<< /HalftoneType 5 /Default 7 0 R /OC 7 0 R >>",
       "<< /HalftoneType 1 /Frequency 60 /Angle 45 /SpotFunction /Round >>"}

    assert {:ok, blank} = PdfWriter.render([%{size: {100, 100}, boxes: []}])
    raster = fn pdf -> PdfVisualCompare.rasterize_pdf!(pdf, artifact_dir: dir) end

    for {resources, color, definition, function} <- [halftone | device_n] do
      source =
        layer_import_pdf("/Resources << #{resources} >> /Contents 5 0 R", [
          {5, stream("#{color} 10 10 20 20 re f")},
          {6, definition},
          {7, function}
        ])

      assert [%{width: 100, pixels: pixels}] = expected = raster.(source)
      refute binary_part(pixels, (80 * 100 + 20) * 3, 3) == <<255, 255, 255>>

      for result <- [Merge.merge([source]), Stamp.overlay(blank, source)] do
        assert {:ok, output} = result
        assert raster.(output) == expected
      end
    end
  end

  @tag :tmp_dir
  test "page imports ignore deleted membership groups and preserve live layer switching", %{
    tmp_dir: dir
  } do
    alias NativeElixirPdfUtilities.{
      HtmlToPdf.PdfWriter,
      Pdf.IncrementalWriter,
      Stamp,
      TestSupport.PdfVisualCompare
    }

    assert {:ok, blank} = PdfWriter.render([%{size: {100, 100}, boxes: []}])

    pixel = fn pdf ->
      [page] = PdfVisualCompare.rasterize_pdf!(pdf, artifact_dir: dir)
      binary_part(page.pixels, (75 * 100 + 25) * 3, 3)
    end

    for {members, has_live?} <- [
          {"[null 4 0 R 6 0 R]", true},
          {"8 0 R", true},
          {"10 0 R", true},
          {"[6 0 R 9 0 R]", false},
          {"6 0 R", false}
        ],
        initially_off? <- [true, false] do
      source = edited_layer_pdf(members, initially_off?)
      assert {:ok, merged} = Merge.merge([source])
      assert {:ok, picked} = Transform.pick_pages(source, [1])
      assert {:ok, [split]} = Split.by_page(source)
      assert {:ok, overlay} = Stamp.overlay(blank, source)

      for output <- [merged, picked, split, overlay] do
        assert {:ok, ctx} = Reader.read_validated(output)
        properties = ctx.catalog["OCProperties"]
        assert {:ok, properties} = Reader.dictionary(ctx.document, properties)
        assert {:ok, [group]} = Reader.resolve(ctx.document, properties["OCGs"])

        assert pixel.(output) ==
                 if(has_live? and initially_off?, do: <<255, 255, 255>>, else: <<255, 0, 0>>)

        {id, gen} = ctx.catalog_ref

        config = %{
          "BaseState" => {:name, "ON"},
          "OFF" => if(initially_off?, do: [], else: [group])
        }

        catalog = Map.put(ctx.catalog, "OCProperties", Map.put(properties, "D", config))
        assert {:ok, switched} = IncrementalWriter.write(ctx, [{id, gen, {:value, catalog}}])

        assert pixel.(switched) ==
                 if(has_live? and not initially_off?, do: <<255, 255, 255>>, else: <<255, 0, 0>>)
      end
    end
  end

  test "an old layer reference cannot bind to a reused object number" do
    source = edited_layer_pdf("[4 0 R 6 0 R]", false)
    {:ok, original} = Reader.read_validated(source)
    offset = String.pad_leading(Integer.to_string(byte_size(source)), 10, "0")
    revision = source <> "6 1 obj\n(unrelated replacement)\nendobj\n"

    reused =
      revision <>
        "xref\n0 1\n0000000000 65535 f \n6 1\n#{offset} 00001 n \ntrailer\n<< /Size 11 /Root 1 0 R /Prev #{original.document.xref_offset} >>\nstartxref\n#{byte_size(revision)}\n%%EOF\n"

    assert {:ok, merged} = Merge.merge([reused])
    assert {:ok, ctx} = Reader.read_validated(merged)
    [page] = ctx.pages

    assert {:ok, membership} =
             Reader.dictionary(ctx.document, page.resources["Properties"]["Switch"])

    assert membership["OCGs"] == ctx.catalog["OCProperties"]["OCGs"]
    assert membership["Private"] == [0, 0.5, {:string, "x"}, {:hex, <<0xAC>>}, nil]
  end

  test "membership cleanup preserves diagnostics for missing and required objects" do
    alias NativeElixirPdfUtilities.{HtmlToPdf.PdfWriter, Stamp}
    assert {:ok, blank} = PdfWriter.render([%{size: {100, 100}, boxes: []}])

    for {members, extra} <- [
          {"[4 0 R 99 0 R]", ""},
          {"[4 0 R 6 1 R]", ""},
          {"[10 0 R]", ""},
          {"[6 0 R]", "/Required 6 0 R"},
          {"8 0 R", "/Required 8 0 R"}
        ] do
      source = edited_layer_pdf(members, false, extra)
      assert {:error, {:invalid_pdf_input, _}} = Merge.merge([source])
      assert {:error, {:invalid_pdf_input, _}} = Stamp.overlay(blank, source)
    end
  end

  test "a dangling layer-panel reference returns a merge diagnostic" do
    alias NativeElixirPdfUtilities.Pdf.IncrementalWriter
    source = layer_import_pdf("", [])
    assert {:ok, context} = Reader.read_validated(source)
    {id, gen} = context.catalog_ref
    catalog = put_in(context.catalog, ["OCProperties", "D", "Order"], [{:ref, {99, 0}}])
    assert {:ok, malformed} = IncrementalWriter.write(context, [{id, gen, {:value, catalog}}])

    assert {:error, {:invalid_pdf_input, %{stage: :reference_remapping, message: message}}} =
             Merge.merge([malformed])

    assert message =~ "99 0"
  end

  @tag :tmp_dir
  test "bookmarks switch only their own initially hidden layer after page assembly", %{
    tmp_dir: dir
  } do
    alias NativeElixirPdfUtilities.{Outlines, Pdf.IncrementalWriter, TestSupport.PdfVisualCompare}

    source =
      layer_bookmark_pdf("8 0 R", [
        {8, "<< /S /SetOCGState /State 9 0 R /PreserveRB false >>"},
        {9, "[/ON 4 0 R]"}
      ])

    assert {:ok, [public_item]} = Outlines.get(source)

    assert public_item == %{
             title: "Show dimensions",
             page: nil,
             view: :fit,
             open: true,
             children: []
           }

    assert {:ok, merged} = Merge.merge([source, source])
    assert {:ok, [split]} = Split.by_ranges(source, [1..1])
    assert {:ok, rotated} = Transform.rotate_pages(source, 180)
    assert {:ok, picked} = Transform.pick_pages(source, [1])
    assert {:ok, kept} = Transform.delete_pages(source, [])

    for output <- [merged, split, rotated, picked, kept] do
      assert {:ok, ctx} = Reader.read_validated(output)
      %{"OCGs" => groups, "D" => %{"OFF" => hidden, "Order" => []}} = ctx.catalog["OCProperties"]
      assert groups == Enum.uniq(groups)
      assert hidden == groups
      assert {:ok, %{"First" => first}} = Reader.dictionary(ctx.document, ctx.catalog["Outlines"])

      last_next =
        Enum.zip(ctx.pages, groups)
        |> Enum.reduce(first, fn {page, group}, bookmark ->
          assert page.resources["Properties"]["Dimensions"] == group
          assert {:ok, item} = Reader.dictionary(ctx.document, bookmark)

          assert {:ok, %{"S" => {:name, "SetOCGState"}, "State" => state, "PreserveRB" => false}} =
                   Reader.dictionary(ctx.document, item["A"])

          assert {:ok, [{:name, "ON"}, ^group]} = Reader.resolve(ctx.document, state)
          item["Next"]
        end)

      assert last_next == nil
    end

    assert {:ok, ctx} = Reader.read_validated(merged)
    {id, gen} = ctx.catalog_ref
    raster = fn pdf -> PdfVisualCompare.rasterize_pdf!(pdf, artifact_dir: dir) end
    [blank, same_blank] = raster.(merged)
    assert same_blank == blank

    for {group, index} <- Enum.with_index(ctx.catalog["OCProperties"]["OCGs"]) do
      catalog = update_in(ctx.catalog, ["OCProperties", "D", "OFF"], &List.delete(&1, group))
      assert {:ok, switched} = IncrementalWriter.write(ctx, [{id, gen, {:value, catalog}}])
      pages = raster.(switched)
      assert Enum.at(pages, 1 - index) == blank
      assert binary_part(Enum.at(pages, index).pixels, (75 * 100 + 25) * 3, 3) == <<255, 0, 0>>
    end
  end

  test "layer action sequences retain their order, local destinations and repeated references" do
    source =
      layer_bookmark_pdf("<< /S /GoTo /D /drawing /Next 10 0 R >>", [
        {8,
         "<< /S 9 0 R /State [/ON 4 0 R /OFF 4 0 R /Toggle 4 0 R] /Next << /S /URI /URI (guide) >> >>"},
        {9, "/SetOCGState"},
        {10, "[8 0 R 8 0 R]"}
      ])

    assert {:ok, result} = Transform.pick_pages(source, [1])
    assert {:ok, ctx} = Reader.read_validated(result)
    assert {:ok, %{"First" => first}} = Reader.dictionary(ctx.document, ctx.catalog["Outlines"])
    assert {:ok, item} = Reader.dictionary(ctx.document, first)
    [page] = ctx.pages
    assert %{"D" => [{:ref, dest}, {:name, "Fit"}], "Next" => next} = item["A"]
    assert {:ok, [switch, again]} = Reader.resolve(ctx.document, next)
    assert dest == page.ref and again == switch
    [group] = ctx.catalog["OCProperties"]["OCGs"]
    assert {:ok, action} = Reader.dictionary(ctx.document, switch)

    assert action["State"] == [
             {:name, "ON"},
             group,
             {:name, "OFF"},
             group,
             {:name, "Toggle"},
             group
           ]

    assert action["Next"]["URI"] == {:string, "https://example.com/guide"}
  end

  test "selecting pages cannot hide the loss of a shared bookmark action" do
    # Filtering the link drops its jump to the omitted page. The bookmark
    # shares the same action object and must preserve its entire sequence.
    source =
      pdf([
        {1,
         "<< /Type /Catalog /Pages 2 0 R /Outlines 6 0 R /OCProperties << /OCGs [4 0 R] /D << /OFF [4 0 R] >> >> >>"},
        {2, "<< /Type /Pages /Count 2 /Kids [3 0 R 5 0 R] /MediaBox [0 0 100 100] >>"},
        {3, "<< /Type /Page /Parent 2 0 R /Annots [9 0 R] >>"},
        {4, "<< /Type /OCG /Name (Dimensions) >>"},
        {5, "<< /Type /Page /Parent 2 0 R >>"},
        {6, "<< /Type /Outlines /First 7 0 R /Last 7 0 R >>"},
        {7, "<< /Title (Jump and reveal) /Parent 6 0 R /A 8 0 R >>"},
        {8, "<< /S /SetOCGState /State [/ON 4 0 R] /Next << /S /GoTo /D [5 0 R /Fit] >> >>"},
        {9, "<< /Type /Annot /Subtype /Link /Rect [0 0 20 20] /A 8 0 R >>"}
      ])

    assert {:ok, _reordered} = Transform.pick_pages(source, [2, 1])

    assert {:error, {:unsupported_pdf_feature, %{stage: :page_dependencies, message: message}}} =
             Transform.pick_pages(source, [1])

    assert message =~ "not selected"
  end

  test "a non-layer bookmark keeps its existing destinationless import behavior" do
    source = layer_bookmark_pdf("<< /S /Named /N /Print >>", [])
    assert {:ok, merged} = Merge.merge([source])
    assert {:ok, ctx} = Reader.read_validated(merged)
    assert {:ok, %{"First" => first}} = Reader.dictionary(ctx.document, ctx.catalog["Outlines"])
    assert {:ok, bookmark} = Reader.dictionary(ctx.document, first)
    assert bookmark["Title"] == {:string, "Show dimensions"}
    refute Map.has_key?(bookmark, "A")
    refute Map.has_key?(bookmark, "Dest")
  end

  test "a layer switch with a malformed named jump returns its destination diagnostic" do
    source =
      layer_bookmark_pdf(
        "<< /S /SetOCGState /State [/ON 4 0 R] /Next << /S /GoTo /D /bad >> >>",
        []
      )

    assert {:error, {:invalid_pdf_input, %{message: "named destination is malformed"}}} =
             Merge.merge([source])
  end

  test "unrepresentable layer bookmarks return a diagnostic and preserve public outline inspection" do
    alias NativeElixirPdfUtilities.Outlines

    for {action, reason} <- [
          {"<< /S /SetOCGState /State [/ON 4 0 R] /Next << /S /GoTo /D (missing) >> >>",
           :unsupported_pdf_feature},
          {"<< /S /SetOCGState /State [/ON 4 0 R] /Next << /S /GoTo /D null >> >>",
           :unsupported_pdf_feature},
          {"<< /S /SetOCGState /State [/ON 4 0 R] /Next << /S /Named /N /Print >> >>",
           :unsupported_pdf_feature},
          {"<< /S /SetOCGState /State [/ON 4 0 R] /Next [1] >>", :unsupported_pdf_feature},
          {"<< /S /SetOCGState /State [/ON 3 0 R] >>", :invalid_pdf_input},
          {"<< /S /SetOCGState /State [/ON] >>", :invalid_pdf_input},
          {"<< /S /SetOCGState /State [/ON 4 0 R] /PreserveRB /Wrong >>", :invalid_pdf_input}
        ] do
      source = layer_bookmark_pdf(action, [])
      assert {:ok, [%{page: nil}]} = Outlines.get(source)

      assert {:error, {^reason, %{reason: ^reason, operation: :merge, message: message}}} =
               Merge.merge([source])

      assert message =~ "bookmark"
    end
  end

  @tag :tmp_dir
  test "an unused layer resource keeps its catalog binding when a page is imported", %{
    tmp_dir: dir
  } do
    alias NativeElixirPdfUtilities.{Stamp, TestSupport.PdfVisualCompare}

    source =
      layer_import_pdf(
        "/Resources << /Properties << /Ghost 4 0 R >> >> /Contents 5 0 R",
        [{5, stream("0 g 20 20 20 20 re f")}]
      )

    assert {:ok, picked} = Transform.pick_pages(source, [1])
    assert {:ok, [split]} = Split.by_page(source)
    assert {:ok, merged} = Merge.merge([source])
    assert {:ok, overlay} = Stamp.overlay(source, source)
    raster = fn pdf -> PdfVisualCompare.rasterize_pdf!(pdf, artifact_dir: dir) end
    expected = raster.(source)

    for output <- [merged, picked, split, overlay] do
      assert raster.(output) == expected
      assert {:ok, context} = Reader.read_validated(output)
      assert %{"D" => %{"OFF" => hidden}, "OCGs" => groups} = context.catalog["OCProperties"]
      assert hidden == groups and groups != []
    end
  end

  @tag :tmp_dir
  test "imported annotations and their appearance streams retain their layer visibility", %{
    tmp_dir: dir
  } do
    for {on_annotation, on_form, paint} <- [
          {"/OC 4 0 R", "", "0 0 20 20 re f"},
          {"", "/OC << /Type /OCMD /OCGs 4 0 R >>", "0 0 20 20 re f"},
          {"", "/Resources << /Properties << /OC 4 0 R >> >>", "/OC /OC BDC 0 0 20 20 re f EMC"}
        ] do
      source =
        layer_import_pdf("/Annots 7 0 R", [
          {5,
           "<< /Subtype /Stamp /Rect [0 0 20 20] /AP << /N << /OC 6 0 R >> >> /AS /OC #{on_annotation} >>"},
          {6, stream(paint, "/Subtype /Form /BBox [0 0 20 20] #{on_form}")},
          {7, "[5 0 R]"}
        ])

      assert {:ok, picked} = Transform.pick_pages(source, [1])
      assert {:ok, [split]} = Split.by_page(source)
      assert {:ok, merged} = Merge.merge([source])

      raster = fn pdf ->
        NativeElixirPdfUtilities.TestSupport.PdfVisualCompare.rasterize_pdf!(pdf,
          artifact_dir: dir
        )
      end

      expected = raster.(source)
      for output <- [picked, split, merged], do: assert(raster.(output) == expected)
    end
  end

  @tag :tmp_dir
  test "Type 3 glyph names preserve their artwork across page imports", %{tmp_dir: dir} do
    alias NativeElixirPdfUtilities.{Stamp, HtmlToPdf.PdfWriter}
    alias NativeElixirPdfUtilities.TestSupport.PdfVisualCompare

    assert {:ok, blank} = PdfWriter.render([%{size: {144, 90}, boxes: []}])
    glyph = "600 0 0 0 600 700 d1 0 0 600 700 re f"

    source = fn glyphs, resources, paint ->
      pdf([
        {1,
         "<< /Type /Catalog /Pages 2 0 R /OCProperties << /OCGs [6 0 R] /D << /BaseState /OFF >> >> >>"},
        {2, "<< /Type /Pages /Count 1 /Kids [3 0 R] >>"},
        {3,
         "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 144 90] /Resources << /Font << /F 4 0 R >> >> /Contents 5 0 R >>"},
        {4,
         "<< /Type /Font /Subtype /Type3 /FontBBox [0 0 600 700] /FontMatrix [.001 0 0 .001 0 0] /Encoding << /Type /Encoding /Differences [65 /OC] >> /FirstChar 65 /LastChar 65 /Widths [600] /CharProcs #{glyphs} /Resources << #{resources} >> >>"},
        {5, stream("BT /F 18 Tf 12 20 Td (A) Tj ET")},
        {6, "<< /Type /OCG /Name (Unused) >>"},
        {7, stream(paint)},
        {8, "<< /OC 7 0 R >>"}
      ])
    end

    for glyphs <- ["<< /OC 7 0 R >>", "8 0 R"] do
      source = source.(glyphs, "", glyph)

      raster = fn pdf ->
        PdfVisualCompare.rasterize_pdf!(pdf, artifact_dir: Path.join(dir, "glyph"))
      end

      assert [%{width: 144, pixels: pixels}] = expected = raster.(source)
      assert binary_part(pixels, (65 * 144 + 16) * 3, 3) == <<0, 0, 0>>

      for result <- [
            Merge.merge([source]),
            Transform.pick_pages(source, [1]),
            Stamp.overlay(blank, source)
          ] do
        assert {:ok, output} = result
        assert {:ok, %{pages: [_]}} = Reader.read(output)
        assert raster.(output) == expected
      end
    end

    layered =
      source.(
        "8 0 R",
        "/Properties << /Layer 6 0 R >>",
        "600 0 0 0 600 700 d1 /OC /Layer BDC 0 0 600 700 re f EMC"
      )

    for result <- [
          Merge.merge([layered]),
          Transform.pick_pages(layered, [1]),
          Stamp.overlay(blank, layered)
        ] do
      assert {:ok, output} = result

      assert PdfVisualCompare.rasterize_pdf!(output, artifact_dir: dir) ==
               PdfVisualCompare.rasterize_pdf!(layered, artifact_dir: dir)
    end
  end

  test "preserves direct named annotations in direct and indirect arrays" do
    annotations =
      "[<< /Subtype /Link /Rect [0 0 10 10] /Dest /Legacy >> " <>
        "<< /Subtype /Link /Rect [0 0 10 10] /A << /S /GoTo /D (modern) >> >>]"

    for {entry, extra} <- [{annotations, []}, {"16 0 R", [{16, annotations}]}] do
      source =
        three_page_pdf(
          "/Annots #{entry}",
          extra ++
            [
              {18, "<< /Names [(modern) 19 0 R] >>"},
              {19, "<< /D [4 0 R /Fit] >>"}
            ],
          "/Dests << /Legacy [5 0 R /Fit] >> /Names << /Dests 18 0 R >>"
        )

      assert {:ok, merged} = Merge.merge([source, source])
      assert link_target_pages(merged, 1) == [3, 2]
      assert link_target_pages(merged, 4) == [6, 5]
      assert {:ok, "One\nTwo\nThree\nOne\nTwo\nThree"} = Text.extract(merged, layout: false)
      assert {:ok, %{pages: pages, trailer: trailer} = document} = Reader.read(merged)
      assert {:ok, catalog} = Reader.resolve(document, trailer["Root"])
      assert Enum.all?(pages, &(document.objects[&1.ref].value["Parent"] == catalog["Pages"]))

      assert {:ok, picked} = Transform.pick_pages(source, [3, 2, 1])
      assert link_target_pages(picked, 3) == [1, 2]
      assert {:ok, deleted} = Transform.delete_pages(source, [2])
      assert link_target_pages(deleted, 1) == [2]
      assert {:ok, rotated} = Transform.rotate_pages(source, 90)
      assert link_target_pages(rotated, 1) == [3, 2]
      assert {:ok, sizes} = Info.page_sizes(rotated)
      assert Enum.map(sizes, & &1.rotation) == [90, 180, 90]
      assert {:ok, [range]} = Split.by_ranges(source, [1..3])
      assert link_target_pages(range, 1) == [3, 2]
      assert {:ok, [first, _second, _third]} = Split.by_page(source)
      assert link_target_pages(first, 1) == []
    end
  end

  test "preserves named links with indirect subtype and action names across rebuild operations" do
    for subtype <- ["/Link", "20 0 R"],
        action_type <- ["/GoTo", "22 0 R"],
        annotation_form <- [:indirect, :direct, :indirect_array] do
      annotations =
        "[<< /Subtype #{subtype} /Rect [0 0 10 10] /Dest /Legacy >> " <>
          "<< /Subtype #{subtype} /Rect [0 0 10 10] /A 23 0 R >>]"

      {entry, objects} =
        case annotation_form do
          :indirect ->
            {"[16 0 R 17 0 R]",
             [
               {16, "<< /Subtype #{subtype} /Rect [0 0 10 10] /Dest /Legacy >>"},
               {17, "<< /Subtype #{subtype} /Rect [0 0 10 10] /A 23 0 R >>"}
             ]}

          :direct ->
            {annotations, []}

          :indirect_array ->
            {"16 0 R", [{16, annotations}]}
        end

      source =
        three_page_pdf(
          "/Annots #{entry}",
          objects ++
            [
              {18, "<< /Names [(modern) 19 0 R] >>"},
              {19, "<< /D [4 0 R /Fit] >>"},
              {20, "21 0 R"},
              {21, "/Link"},
              {22, "/GoTo"},
              {23, "<< /S #{action_type} /D (modern) >>"}
            ],
          "/Dests << /Legacy [5 0 R /Fit] >> /Names << /Dests 18 0 R >>"
        )

      assert {:ok, merged} = Merge.merge([source, source])
      assert link_target_pages(merged, 1) == [3, 2]
      assert link_target_pages(merged, 4) == [6, 5]
      assert {:ok, picked} = Transform.pick_pages(source, [3, 2, 1])
      assert link_target_pages(picked, 3) == [1, 2]
      assert {:ok, deleted} = Transform.delete_pages(source, [2])
      assert link_target_pages(deleted, 1) == [2]
      assert {:ok, rotated} = Transform.rotate_pages(source, 90)
      assert link_target_pages(rotated, 1) == [3, 2]
      assert {:ok, [range]} = Split.by_ranges(source, [1..3])
      assert link_target_pages(range, 1) == [3, 2]
      assert {:ok, [first, _second, _third]} = Split.by_page(source)
      assert link_target_pages(first, 1) == []
    end
  end

  test "indirect link names retain explicit targets and omit links to removed pages" do
    for subtype <- ["/Link", "20 0 R"],
        action_type <- ["/GoTo", "21 0 R"],
        destination <- ["/Dest [5 0 R /Fit]", "/A << /S #{action_type} /D [5 0 R /Fit] >>"] do
      source =
        three_page_pdf("/Annots [16 0 R]", [
          {16, "<< /Subtype #{subtype} /Rect [0 0 10 10] #{destination} >>"},
          {20, "/Link"},
          {21, "/GoTo"}
        ])

      assert {:ok, picked} = Transform.pick_pages(source, [3, 1])
      assert link_target_pages(picked, 2) == [1]
      assert {:ok, removed} = Transform.pick_pages(source, [1])
      assert link_target_pages(removed, 1) == []
      refute removed =~ "/Annots"
    end
  end

  test "indirect external actions and non-link annotations retain their original meaning" do
    source =
      three_page_pdf("/Annots [16 0 R 17 0 R]", [
        {16,
         "<< /Subtype 20 0 R /Rect [0 0 10 10] /A << /S 21 0 R /URI (https://example.com) >> >>"},
        {17, "<< /Subtype 22 0 R /Rect [0 0 10 10] /Contents (retained note) >>"},
        {20, "/Link"},
        {21, "/URI"},
        {22, "/Text"}
      ])

    for result <- [Merge.merge([source]), Transform.pick_pages(source, [1])] do
      assert {:ok, output} = result
      assert {:ok, document} = Reader.read(output)
      assert {:ok, page} = Reader.resolve(document, {:ref, hd(document.pages).ref})
      assert {:ok, [link, note]} = Reader.resolve(document, page["Annots"])
      assert {:ok, link} = Reader.resolve(document, link)
      assert {:ok, {:name, "Link"}} = Reader.resolve(document, link["Subtype"])
      assert {:ok, action} = Reader.resolve(document, link["A"])
      assert {:ok, {:name, "URI"}} = Reader.resolve(document, action["S"])
      assert action["URI"] == {:string, "https://example.com"}
      assert {:ok, note} = Reader.resolve(document, note)
      assert {:ok, {:name, "Text"}} = Reader.resolve(document, note["Subtype"])
      assert note["Contents"] == {:string, "retained note"}
    end
  end

  test "indirect link names retain malformed destination diagnostics" do
    for destination <- ["/Dest 42", "/A << /S 21 0 R /D 42 >>", "/A 42"] do
      source =
        three_page_pdf("/Annots [16 0 R]", [
          {16, "<< /Subtype 20 0 R /Rect [0 0 10 10] #{destination} >>"},
          {20, "/Link"},
          {21, "/GoTo"}
        ])

      assert {:error,
              {:invalid_pdf_input,
               %{stage: :annotations, reason: :invalid_pdf_input, message: message}}} =
               Transform.pick_pages(source, [1])

      assert message =~ "link"
      assert message =~ "malformed" or message =~ "dictionary"
    end
  end

  test "direct named annotation errors retain diagnostics and effective page inheritance" do
    annotation = "<< /Subtype /Link /Rect [0 0 10 10] /Dest /Target >>"
    source = three_page_pdf("/Annots [#{annotation}]", [], "/Dests << /Target (broken) >>")

    for result <- [Merge.merge([source]), Transform.pick_pages(source, [1])] do
      assert {:error, {:invalid_pdf_input, %{stage: stage, message: message}}} = result
      assert stage in [:merge, :annotations]
      assert message =~ "named destination"
    end

    source =
      pdf([
        {1, "<< /Type /Catalog /Pages 2 0 R /Dests << /Target [3 0 R /Fit] >> >>"},
        {2,
         "<< /Type /Pages /Kids [3 0 R] /Count 1 /MediaBox [0 0 300 200] /CropBox [10 10 290 190] /Rotate 90 /Resources << /Font << /F1 5 0 R >> >> >>"},
        {3, "<< /Type /Page /Parent 2 0 R /Contents 4 0 R /Annots [#{annotation}] >>"},
        {4, stream("BT /F1 12 Tf (Inherited) Tj ET")},
        {5, "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica /Encoding /WinAnsiEncoding >>"}
      ])

    assert {:ok, merged} = Merge.merge([source])
    assert {:ok, "Inherited"} = Text.extract(merged)
    assert {:ok, %{pages: [page]} = document} = Reader.read(merged)
    assert document.objects[page.ref].value["CropBox"] == [10, 10, 290, 190]
    assert document.objects[page.ref].value["Rotate"] == 90
    assert link_target_pages(merged, 1) == [1]
  end

  test "rejects malformed annotations instead of emitting dangling structures" do
    malformed_sources = [
      three_page_pdf("/Annots 42"),
      three_page_pdf("/Annots [42]"),
      three_page_pdf("/Annots [16 0 R]", [
        {16, "<< /Type /Annot /Subtype /Link /Rect [0 0 10 10] /A 42 >>"}
      ]),
      three_page_pdf("/Annots [16 0 R]", [
        {16, "<< /Type /Annot /Subtype /Link /Rect [0 0 10 10] /Dest [15 0 R /Fit] >>"}
      ]),
      three_page_pdf("/Annots [16 0 R]", [
        {16, "<< /Type /Annot /Subtype /Link /Rect [0 0 10 10] /Dest 42 >>"}
      ]),
      three_page_pdf("/Annots [16 0 R]"),
      three_page_pdf(
        "/Annots [16 0 R]",
        [{16, "<< /Type /Annot /Subtype /Link /Rect [0 0 10 10] /Dest /Broken >>"}],
        "/Dests << /Broken (not-an-array) >>"
      ),
      three_page_pdf(
        "/Annots [16 0 R]",
        [{16, "<< /Type /Annot /Subtype /Link /Rect [0 0 10 10] /Dest /Broken >>"}],
        "/Names 42"
      )
    ]

    for source <- malformed_sources do
      assert {:error, {:invalid_pdf_input, diagnostic}} = Transform.pick_pages(source, [1])
      assert diagnostic.stage == :annotations
    end
  end

  test "rejects retained non-navigation dependencies on removed pages" do
    source = three_page_pdf("/Private 4 0 R")

    assert {:error, {:unsupported_pdf_feature, diagnostic}} =
             Transform.pick_pages(source, [1])

    assert diagnostic.stage == :page_dependencies
    assert diagnostic.message =~ "page 4"

    assert {:error, {:unsupported_pdf_feature, split_diagnostic}} = Split.by_page(source)
    assert split_diagnostic.operation == :split_by_page
  end

  test "returns diagnostics for dangling references reached from retained pages" do
    source = three_page_pdf("/Private 16 0 R", [{17, "<< /Unused true >>"}])

    assert {:ok, _context} = Reader.read_validated(source)

    assert {:error, {:invalid_pdf_input, transform_diagnostic}} =
             Transform.pick_pages(source, [1])

    assert transform_diagnostic.stage == :page_dependencies
    assert transform_diagnostic.operation == :pick_pages
    assert transform_diagnostic.module == Transform
    assert transform_diagnostic.message =~ "missing indirect object 16 0"

    assert {:error, {:invalid_pdf_input, split_diagnostic}} = Split.by_page(source)
    assert split_diagnostic.stage == :page_dependencies
    assert split_diagnostic.operation == :split_by_page
    assert split_diagnostic.module == Split
    assert split_diagnostic.message =~ "missing indirect object 16 0"
  end

  test "split outputs share aggregate byte and object-write allowances" do
    source = three_page_pdf()
    original = Limits.effective()
    assert {:ok, {before, after_pdf}} = Split.after_page(source, 1)
    bytes = byte_size(before) + byte_size(after_pdf)
    Limits.install(%{original | max_output_bytes: bytes})
    assert {:ok, {^before, ^after_pdf}} = Split.after_page(source, 1)
    Limits.install(%{original | max_output_bytes: bytes - 1})
    assert {:error, {:resource_limit_exceeded, diagnostic}} = Split.after_page(source, 1)
    assert diagnostic.operation == :split_after_page and diagnostic.module == Split
    assert diagnostic.message =~ "aggregate split output bytes"
    Limits.install(original)
    assert {:ok, context} = Reader.read_validated(source)

    assert {:ok, [{[input], _metadata}, _]} =
             SplitValidator.prepare_ranges(context, [1..3, 1..3])

    writes = 2 * (length(input.objects) + 2)
    Limits.install(%{original | max_entries: writes})
    assert {:ok, [_, _]} = SplitValidator.prepare_ranges(context, [1..3, 1..3])
    Limits.install(%{original | max_entries: writes - 1})

    assert {:error, {:resource_limit_exceeded, diagnostic}} =
             SplitValidator.prepare_ranges(context, [1..3, 1..3])

    assert diagnostic.message =~ "split object writes"
    Limits.install(%{original | max_entries: 1})
    assert {:error, {:resource_limit_exceeded, diagnostic}} = Split.by_ranges(source, [1..1])
    assert diagnostic.message =~ "max_entries"
  end

  defp link_target_pages(pdf, page_number) do
    assert {:ok, document} = Reader.read(pdf)

    page_lookup =
      document.pages
      |> Enum.with_index(1)
      |> Map.new(fn {page, number} -> {page.ref, number} end)

    page = Enum.at(document.pages, page_number - 1)
    assert {:ok, dictionary} = Reader.resolve(document, {:ref, page.ref})
    assert {:ok, annotations} = Reader.resolve(document, Map.get(dictionary, "Annots", []))

    Enum.flat_map(annotations, fn annotation ->
      assert {:ok, annotation} = Reader.resolve(document, annotation)

      assert {:ok, explicit} = Reader.resolve(document, Map.get(annotation, "Dest"))

      destination =
        case explicit do
          nil ->
            case Reader.resolve(document, Map.get(annotation, "A")) do
              {:ok, action} when is_map(action) ->
                case Reader.resolve(document, Map.get(action, "S")) do
                  {:ok, {:name, "GoTo"}} -> Map.get(action, "D")
                  _ -> nil
                end

              _ ->
                nil
            end

          destination ->
            destination
        end

      case Reader.resolve(document, destination) do
        {:ok, [{:ref, page_ref}, {:name, _view} | _operands]} ->
          [Map.fetch!(page_lookup, page_ref)]

        _ ->
          []
      end
    end)
  end

  defp small_matrix_pdf() do
    form_content = "1000000000 0 0 1000000000 0 0 cm BT /F1 0.02 Tf 0.1 0.1 Td (Hello) Tj ET"

    pdf([
      {1, "<< /Type /Catalog /Pages 2 0 R >>"},
      {2, "<< /Type /Pages /Kids [3 0 R] /Count 1 >>"},
      {3,
       "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 600 800] /Resources << /XObject << /Fm 5 0 R >> >> /Contents 4 0 R >>"},
      {4, stream("1000 0 0 1000 50 50 cm /Fm Do")},
      {5,
       "<< /Type /XObject /Subtype /Form /BBox [0 0 1000000000 1000000000] /Matrix [0.0000000005 0 0 0.0000000005 0 0] /Resources << /Font << /F1 6 0 R >> >> /Length #{byte_size(form_content)} >>\nstream\n#{form_content}\nendstream"},
      {6, "<< /Type /Font /Subtype /Type1 /BaseFont /Courier >>"}
    ])
  end

  defp three_page_pdf(page_one_extra \\ "", extra_objects \\ [], catalog_extra \\ "") do
    content = fn text -> "BT /F1 12 Tf 20 100 Td (#{text}) Tj ET" end

    objects =
      [
        {1, "<< /Type /Catalog /Pages 2 0 R #{catalog_extra} >>"},
        {2,
         "<< /Type /Pages /Kids [3 0 R 4 0 R 5 0 R] /Count 3 /Resources << /Font << /F1 15 0 R >> >> /MediaBox [0.0 0 300 200] /Rotate 0 >>"},
        {3,
         "<< /Type /Page /Parent 2 0 R /Contents 6 0 R /Annots [9 0 R 10 0 R 12 0 R 13 0 R 14 0 R] /CustomNull null /CustomTrue true /CustomFalse false /CustomReal 1.5 /CustomString (x) /CustomHex <AB> #{page_one_extra} >>"},
        {4, "<< /Type /Page /Parent 2 0 R /Contents 7 0 R /Rotate 90 >>"},
        {5, "<< /Type /Page /Parent 2 0 R /Contents 8 0 R >>"},
        {6, stream(content.("One"))},
        {7, stream(content.("Two"))},
        {8, stream(content.("Three"))},
        {9, "<< /Type /Annot /Subtype /Link /Rect [0 0 10 10] /Dest [5 0 R /Fit] >>"},
        {10,
         "<< /Type /Annot /Subtype /Link /Rect [0 0 10 10] /A << /S /URI /URI (https://example.com) >> >>"},
        {11, "<< /Unused (not retained) >>"},
        {12, "<< /Type /Annot /Subtype /Text /Rect [0 0 10 10] /Contents (note) >>"},
        {13, "<< /Type /Annot /Subtype /Link /Rect [0 0 10 10] >>"},
        {14, "<< /Type /Annot /Subtype /Link /Rect [0 0 10 10] /Dest /Chapter >>"},
        {15, "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica /Encoding /WinAnsiEncoding >>"}
      ] ++ extra_objects

    pdf(Enum.sort_by(objects, &elem(&1, 0)))
  end

  # Append a real xref revision freeing object 6. Object 9 is an indirect null.
  defp edited_layer_pdf(members, off?, extra \\ "") do
    state = if off?, do: "/OFF [4 0 R]", else: ""

    catalog = fn groups ->
      "<< /Type /Catalog /Pages 2 0 R /OCProperties << /OCGs [#{groups}] /D << #{state} >> >> >>"
    end

    source =
      pdf([
        {1, catalog.("4 0 R 6 0 R")},
        {2,
         "<< /Type /Pages /Count 1 /Kids [3 0 R] /Resources << /Properties << /Switch 7 0 R >> >> >>"},
        {3, "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 100 100] /Contents 5 0 R >>"},
        {4, "<< /Type /OCG /Name (Live) >>"},
        {5,
         stream(
           "/OC /Switch BDC 1 0 0 rg 20 20 20 20 re f EMC",
           "/Private << /Type /OCMD /OCGs [6 0 R] >> /Other << /Type /Example /OCGs [4 0 R] >>"
         )},
        {6, "<< /Type /OCG /Name (Deleted) >>"},
        {7,
         "<< /Type /OCMD /OCGs #{members} /P /AnyOn #{extra} /Private [0 0.5 (x) <AC> null] >>"},
        {8, if(members in ["8 0 R", "10 0 R"], do: "[4 0 R 6 0 R]", else: "null")},
        {9, "null"},
        {10, %{"[10 0 R]" => "10 0 R", "10 0 R" => "8 0 R"} |> Map.get(members, "null")}
      ])

    {:ok, ctx} = Reader.read_validated(source)
    offset = String.pad_leading(Integer.to_string(byte_size(source)), 10, "0")
    revision = source <> "1 0 obj\n#{catalog.("4 0 R")}\nendobj\n"

    revision <>
      "xref\n0 2\n0000000006 65535 f \n#{offset} 00000 n \n6 1\n0000000000 00001 f \ntrailer\n<< /Size 11 /Root 1 0 R /Prev #{ctx.document.xref_offset} >>\nstartxref\n#{byte_size(revision)}\n%%EOF\n"
  end

  defp layer_bookmark_pdf(action, extra) do
    pdf([
      {1,
       "<< /Type /Catalog /Pages 2 0 R /Outlines 6 0 R /OCProperties << /OCGs [4 0 R] /D << /OFF [4 0 R] /Order [] >> >> /Dests << /drawing [3 0 R /Fit] /bad 17 >> /URI << /Base (https://example.com/) >> >>"},
      {2, "<< /Type /Pages /Count 1 /Kids [3 0 R] >>"},
      {3,
       "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 100 100] /Contents 5 0 R /Resources << /Properties << /Dimensions 4 0 R >> >> >>"},
      {4, "<< /Type /OCG /Name (Dimensions) >>"},
      {5, stream("/OC /Dimensions BDC 1 0 0 rg 20 20 20 20 re f EMC")},
      {6, "<< /Type /Outlines /First 7 0 R /Last 7 0 R /Count 1 >>"},
      {7, "<< /Title (Show dimensions) /Parent 6 0 R /A #{action} >>"}
      | extra
    ])
  end

  defp layer_import_pdf(page_entries, objects, catalog_entries \\ "") do
    pdf([
      {1,
       "<< /Type /Catalog /Pages 2 0 R #{catalog_entries} /OCProperties << /OCGs [4 0 R] /D << /BaseState /OFF >> >> >>"},
      {2, "<< /Type /Pages /Count 1 /Kids [3 0 R] /Resources << >> >>"},
      {3, "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 100 100] #{page_entries} >>"},
      {4, "<< /Type /OCG /Name (Layer) >>"}
      | objects
    ])
  end

  defp stream(content, entries \\ "") do
    "<< #{entries} /Length #{byte_size(content)} >>\nstream\n#{content}\nendstream"
  end

  defp pdf(objects) do
    header = "%PDF-1.7\n"

    {body, offsets} =
      Enum.reduce(objects, {header, %{}}, fn {id, source}, {body, offsets} ->
        rendered = "#{id} 0 obj\n#{source}\nendobj\n"
        {body <> rendered, Map.put(offsets, id, byte_size(body))}
      end)

    maximum = objects |> List.last() |> elem(0)
    xref_offset = byte_size(body)

    entries =
      Enum.map_join(0..maximum, fn object ->
        case Map.get(offsets, object) do
          nil -> "0000000000 " <> if(object == 0, do: "65535 f \n", else: "00000 f \n")
          offset -> String.pad_leading(Integer.to_string(offset), 10, "0") <> " 00000 n \n"
        end
      end)

    body <>
      "xref\n0 #{maximum + 1}\n" <>
      entries <>
      "trailer\n<< /Size #{maximum + 1} /Root 1 0 R >>\n" <>
      "startxref\n#{xref_offset}\n%%EOF\n"
  end
end
