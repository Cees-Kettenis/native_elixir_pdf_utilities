defmodule NativeElixirPdfUtilities.CompareLimitsTest do
  use ExUnit.Case, async: false

  alias NativeElixirPdfUtilities.{Compare, HtmlToPdf, Limits}

  @tag :tmp_dir
  test "both documents share one input allowance, even if byte identical", %{tmp_dir: dir} do
    assert {:ok, pdf} = HtmlToPdf.render("Shared budget")
    path = Path.join(dir, "input.pdf")
    File.write!(path, pdf)
    limits = Limits.effective()
    on_exit(fn -> Limits.install(limits) end)
    bytes = byte_size(pdf) * 2
    Limits.install(%{limits | max_input_bytes: bytes})
    assert {:ok, %{changed?: false}} = Compare.compare_files(path, path)
    Limits.install(%{limits | max_input_bytes: bytes - 1})

    assert {:error, {:resource_limit_exceeded, %{source: "revised", operation: :compare}}} =
             Compare.compare(pdf, pdf)

    assert {:error, {:resource_limit_exceeded, %{source: ^path, stage: :file}}} =
             Compare.compare_files(path, path)
  end
end
