defmodule NativeElixirPdfUtilities.DocumentRebuildValidationTest do
  use ExUnit.Case, async: false

  alias NativeElixirPdfUtilities.Limits

  alias NativeElixirPdfUtilities.Validators.{
    AssemblyCatalogValidator,
    PdfTreeValidator,
    ResourceBudgetValidator,
    TaggedStructureValidator
  }

  setup do
    limits = Limits.effective()
    on_exit(fn -> Limits.install(limits) end)
    %{limits: limits}
  end

  test "rejects invalid tree keys, duplicate keys, and mixed node data" do
    for root <- [
          %{"Nums" => [0, "one", 0, "two"]},
          %{"Kids" => [%{}], "Nums" => [0, "one"]},
          %{"Nums" => [0]},
          %{"Nums" => [-1, "one"]},
          %{"Kids" => true}
        ] do
      assert {:error, {:invalid_pdf_input, _}} =
               PdfTreeValidator.entries(%{objects: %{}}, root, "Nums")
    end

    ref = {:ref, {5, 0}}
    document = %{objects: %{{5, 0} => %{value: %{"Kids" => [ref]}}}}
    assert {:error, {:invalid_pdf_input, _}} = PdfTreeValidator.entries(document, ref, "Nums")
  end

  test "charges visits and pairs to the shared tree budget", %{limits: limits} do
    Limits.install(%{limits | max_entries: 1})
    document = %{objects: %{}}

    assert {:error, {:resource_limit_exceeded, _}} =
             PdfTreeValidator.entries(document, %{"Nums" => [1, nil, 2, nil]}, "Nums")

    Limits.install(%{limits | max_work: 1})

    assert :ok =
             ResourceBudgetValidator.with_budget(fn ->
               assert {:error, {:resource_limit_exceeded, _}} =
                        PdfTreeValidator.entries(document, %{"Nums" => [1, nil]}, "Nums")

               assert {:error, {:resource_limit_exceeded, _}} =
                        PdfTreeValidator.entries(document, %{"Nums" => [1, nil]}, "Nums")

               :ok
             end)

    Limits.install(%{limits | max_depth: 1})

    assert {:error, {:resource_limit_exceeded, _}} =
             PdfTreeValidator.entries(document, %{"Kids" => [%{"Kids" => [%{}]}]}, "Nums")
  end

  test "bounds projected structure depth", %{limits: limits} do
    root = {10, 0}
    one = {:ref, {11, 0}}
    two = {:ref, {12, 0}}
    page = {:ref, {3, 0}}

    objects = %{
      root => %{value: %{"K" => one}},
      {11, 0} => %{value: %{"S" => {:name, "Document"}, "K" => two}},
      {12, 0} => %{value: %{"S" => {:name, "P"}, "Pg" => page, "K" => 0}}
    }

    source = %{
      catalog: %{"StructTreeRoot" => {:ref, root}},
      document: %{objects: objects},
      declaration: %{version: {1, 7}}
    }

    Limits.install(%{limits | max_depth: 1})

    assert {:error, {:resource_limit_exceeded, %{stage: :structure}}} =
             TaggedStructureValidator.prepare(source, [{{3, 0}, 1, %{}}], nil, %{}, {1, 7}, [])
  end

  test "information and attachment text share the decoded metadata allowance", %{limits: limits} do
    Limits.install(%{limits | max_decoded_bytes: 1})

    info = %{
      catalog: %{},
      document: %{
        objects: %{},
        trailer: %{"Info" => %{"Title" => {:hex, <<0xEF, 0xBB, 0xBF, "ok">>}}}
      },
      declaration: %{version: {2, 0}}
    }

    attachment =
      %{
        info
        | catalog: %{
            "Names" => %{
              "EmbeddedFiles" => %{"Names" => [{:string, "item"}, %{"F" => {:string, "name"}}]}
            }
          },
          document: %{objects: %{}, trailer: %{}}
      }

    for source <- [info, attachment] do
      assert {:error, {:resource_limit_exceeded, _}} =
               AssemblyCatalogValidator.prepare(source, [], {1, 7}, [])
    end
  end
end
