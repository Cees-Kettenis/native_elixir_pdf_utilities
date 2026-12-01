defmodule NativeElixirPdfUtilities.Validators.PdfColorValidatorTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.Validators.PdfColorValidator

  test "checks explicit graphics states and untyped graphics states in shading patterns" do
    state = %{"UseBlackPtComp" => {:name, "ON"}}

    for {value, key, type} <- [
          {state, "Type", {:name, "ExtGState"}},
          {%{"ExtGState" => state}, "PatternType", 2}
        ],
        indirect? <- [false, true] do
      objects =
        if indirect? do
          objects = %{{2, 0} => %{value: type}}
          Map.put(objects, {1, 0}, %{value: Map.put(value, key, {:ref, {2, 0}})})
        else
          %{{1, 0} => %{value: Map.put(value, key, type)}}
        end

      assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} =
               PdfColorValidator.validate_import(%{objects: objects}, {1, 7}, [])

      assert message =~ "/UseBlackPtComp requires PDF 2.0"
    end
  end

  test "preserves resource validation when a non-shading pattern has an ExtGState key" do
    state = %{"UseBlackPtComp" => {:name, "ON"}}
    pattern_type = {:ref, {2, 0}}
    value = %{"PatternType" => pattern_type, "ExtGState" => state}
    objects = %{{1, 0} => %{value: value}, {2, 0} => %{value: 1}}

    assert :ok = PdfColorValidator.validate_import(%{objects: objects}, {1, 7}, [])

    resources = %{"ExtGState" => %{"GS" => state}}
    objects = Map.put(objects, {1, 0}, %{value: Map.put(value, "Resources", resources)})

    assert {:error, {:unsupported_pdf_feature, %{stage: :version}}} =
             PdfColorValidator.validate_import(%{objects: objects}, {1, 7}, [])
  end

  test "reports missing references while resolving graphics-state resources" do
    missing = {:ref, {2, 0}}

    for value <- [
          %{"Resources" => missing},
          %{"Resources" => %{"ExtGState" => missing}},
          %{"Resources" => %{"ExtGState" => %{"GS" => missing}}},
          %{"PatternType" => missing, "ExtGState" => %{"UseBlackPtComp" => {:name, "ON"}}}
        ] do
      document = %{objects: %{{1, 0} => %{value: value}}}

      assert {:error, {:invalid_pdf_input, %{stage: :resolution, message: message}}} =
               PdfColorValidator.validate_import(document, {1, 7}, [])

      assert message =~ "indirect object reference is missing"
    end
  end
end
