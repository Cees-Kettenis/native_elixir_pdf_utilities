defmodule NativeElixirPdfUtilities.Validators.PdfVersionValidatorTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.Validators.{
    PdfAnnotationValidator,
    PdfImageValidator,
    PdfVersionValidator
  }

  test "keeps feature versions separate from the selected output target" do
    assert {:ok, {1, 7} = default} = PdfVersionValidator.target([])
    assert {:ok, ^default} = PdfVersionValidator.target(pdf_version: 1)
    assert {:ok, {2, 0} = newer} = PdfVersionValidator.target(pdf_version: 2)
    assert :ok = PdfVersionValidator.require_version(default, {1, 5}, "object streams")
    assert :ok = PdfVersionValidator.require_version(newer, {2, 0}, "page output intent")

    assert {:error, {:unsupported_pdf_feature, diagnostic}} =
             PdfVersionValidator.require_version(
               default,
               {2, 0},
               "page output intent",
               source: "page 2"
             )

    assert diagnostic.stage == :version
    assert diagnostic.source == "page 2"
    assert diagnostic.message =~ "page output intent requires PDF 2.0"
    assert diagnostic.message =~ "output target is PDF 1.7"
  end

  test "checks both image and soft mask depths against their PDF feature versions" do
    assert :ok = PdfImageValidator.validate_version(8, nil, {1, 3})
    assert :ok = PdfImageValidator.validate_version(8, 8, {1, 4})
    assert :ok = PdfImageValidator.validate_version(16, 16, {1, 5})

    for {image, mask, target, label} <- [
          {16, 8, {1, 4}, "16-bit image"},
          {8, 16, {1, 4}, "16-bit soft mask"},
          {8, 8, {1, 3}, "soft mask"}
        ] do
      assert {:error, {:unsupported_pdf_feature, %{message: message}}} =
               PdfImageValidator.validate_version(image, mask, target)

      assert message =~ label
    end
  end

  test "validates PDF quad version, perimeter and bounds after clipping" do
    quad = [{0, 3}, {4, 3}, {4, 0}, {0, 0}]

    assert {:ok, [0, 0, 4, 0, 4, 3, 0, 3]} ==
             PdfAnnotationValidator.prepare_link_quads([quad], {0, 0, 4, 3}, {1, 6})

    assert {:error, {:unsupported_pdf_feature, %{stage: :version}}} =
             PdfAnnotationValidator.prepare_link_quads([quad], {0, 0, 4, 3}, {1, 5})

    assert {:error, {:invalid_pdf_input, %{stage: :geometry}}} =
             PdfAnnotationValidator.prepare_link_quads([quad], {0, 0, 3, 3}, {2, 0})

    assert {:ok, []} =
             PdfAnnotationValidator.prepare_link_quads(
               [[{0, 0}, {1, 0}, {2, 0}, {2, 0}]],
               {0, 0, 4, 3},
               {2, 0}
             )
  end
end
