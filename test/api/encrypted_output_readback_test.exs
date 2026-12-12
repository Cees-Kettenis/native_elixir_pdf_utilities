defmodule NativeElixirPdfUtilities.EncryptedOutputReadbackTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.{Attachments, HtmlToPdf, Info, Transform}

  @tag :tmp_dir
  test "independent readers open generated, incrementally edited and rebuilt AES documents", %{
    tmp_dir: dir
  } do
    text = "Independent encrypted page"
    html = "<p>#{text}</p>"
    payload = <<0, 10, 13, 0x80, 0xFF>> <> "attachment"
    file = %{filename: "report.bin", bytes: payload}

    protection = [
      owner_password: "owner",
      user_password: "reader",
      permissions: [:print, :assemble]
    ]

    for {target, version, revision, method} <- [{1, "1.7", 4, "AESv2"}, {2, "2.0", 6, "AESv3"}] do
      opts = [pdf_version: target]
      edit_opts = [password: "owner"] ++ opts
      assert {:ok, clear} = HtmlToPdf.render(html, opts)
      plain_path = Path.join(dir, "clear-#{version}.pdf")
      File.write!(plain_path, clear)
      expected = read!("pdftotext", [plain_path, "-"])
      assert String.trim(expected) == text

      assert {:ok, generated} = HtmlToPdf.render(html, [encryption: protection] ++ opts)
      assert {:ok, attached} = Attachments.embed(generated, [file], edit_opts)
      assert {:ok, edited} = Info.put(attached, %{title: "Reviewed output"}, edit_opts)
      assert binary_part(edited, 0, byte_size(generated)) == generated
      assert {:ok, rebuilt} = Transform.pick_pages(edited, [1], edit_opts)

      for {stage, bytes} <- [generated: generated, edited: edited, rebuilt: rebuilt] do
        path = Path.join(dir, "#{stage}-#{version}.pdf")
        File.write!(path, bytes)

        assert read!("pdfinfo", ["-opw", "owner", path]) =~
                 ~r/^PDF version:\s+#{Regex.escape(version)}$/m

        assert read!("pdftotext", ["-opw", "owner", path, "-"]) == expected

        for password <- ["", "incorrect"] do
          {diagnostic, status} =
            System.cmd("pdfinfo", ["-upw", password, path], stderr_to_stdout: true)

          assert status != 0
          assert String.downcase(diagnostic) =~ "password"
        end

        for password <- ["owner", "reader"] do
          %{"encrypt" => encryption} =
            read!("qpdf", ["--password=#{password}", "--json", "--json-key=encrypt", path])
            |> :json.decode()

          assert encryption["encrypted"]
          assert encryption["ownerpasswordmatched"] == (password == "owner")
          assert encryption["userpasswordmatched"] == (password == "reader")

          assert %{
                   "R" => ^revision,
                   "stringmethod" => ^method,
                   "streammethod" => ^method,
                   "filemethod" => ^method
                 } = encryption["parameters"]

          assert %{
                   "printhigh" => true,
                   "printlow" => true,
                   "modifyassembly" => true,
                   "extract" => false,
                   "modify" => false,
                   "modifyforms" => false,
                   "modifyannotations" => false,
                   "modifyother" => false
                 } = encryption["capabilities"]
        end

        if stage in [:edited, :rebuilt] do
          info_options = if target == 2, do: ["-meta"], else: []

          assert read!("pdfinfo", ["-opw", "owner"] ++ info_options ++ [path]) =~
                   "Reviewed output"

          assert read!("qpdf", ["--password=owner", "--show-attachment=report.bin", path]) ==
                   payload

          output = Path.join(dir, "#{stage}-#{version}.bin")
          read!("pdfdetach", ["-opw", "owner", "-save", "1", "-o", output, path])
          assert File.read!(output) == payload
        end
      end
    end
  end

  defp read!(tool, args) do
    {output, status} = System.cmd(tool, args, stderr_to_stdout: true)
    assert status == 0, "#{tool} exited with #{status}: #{inspect(output)}"
    output
  end
end
