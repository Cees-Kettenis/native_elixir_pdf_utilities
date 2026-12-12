defmodule ManualWeb.Page do
  @moduledoc "HTML pages for the PDF playground and standalone form results."

  @external_resource Path.join(__DIR__, "index.html")
  @index File.read!(@external_resource)

  @doc "Returns the playground with native forms for every tool."
  @spec index() :: binary()
  def index do
    version = Application.spec(:native_elixir_pdf_utilities, :vsn)

    document(
      "PDF Playground · Native Elixir PDF Utilities",
      String.replace(@index, "{{version}}", to_string(version))
    )
  end

  @doc "Returns a result page containing escaped plain text."
  @spec text_result(String.t(), String.t()) :: binary()
  def text_result(title, text) do
    result(title, ["<pre>", escape(text), "</pre>"])
  end

  @doc "Returns a result page containing pretty-printed JSON."
  @spec json_result(String.t(), term()) :: binary()
  def json_result(title, value) do
    json = Jason.encode_to_iodata!(value, pretty: true)
    result(title, ["<pre>", escape(json), "</pre>"])
  end

  @doc "Preserves comparison data as an Elixir term when PDF names contain non-UTF-8 bytes."
  @spec comparison_result(map()) :: binary()
  def comparison_result(report) do
    case Jason.encode(report, pretty: true) do
      {:ok, json} -> text_result("PDF comparison", json)
      {:error, _} -> term_result("PDF comparison · Elixir data (JSON unavailable)", report)
    end
  end

  @doc "Returns outlines as JSON accepted by the exact outline forms."
  @spec outline_result(String.t(), [map()]) :: binary()
  def outline_result(title, outlines) do
    json_result(title, outline_json(outlines))
  end

  @doc "Returns a result page containing an escaped Elixir term."
  @spec term_result(String.t(), term()) :: binary()
  def term_result(title, value) do
    rendered = inspect(value, pretty: true, limit: :infinity, printable_limit: :infinity)
    result(title, ["<pre>", escape(rendered), "</pre>"])
  end

  @doc "Returns an error page containing the complete structured failure."
  @spec error_result(term()) :: binary()
  def error_result(error) do
    rendered = inspect(error, pretty: true, limit: :infinity, printable_limit: :infinity)

    result(
      "Operation failed",
      [
        "<div class=\"error\"><h2>Operation failed</h2>",
        "<p>Here is the exact error returned by the library or form validator.</p><pre>",
        escape(rendered),
        "</pre></div>"
      ]
    )
  end

  @doc "Wraps trusted page content in the shared HTML document."
  @spec document(String.t(), iodata()) :: binary()
  def document(title, body) do
    IO.iodata_to_binary([
      "<!doctype html><html lang=\"en\"><head><meta charset=\"utf-8\">",
      "<meta name=\"viewport\" content=\"width=device-width,initial-scale=1\">",
      "<link rel=\"icon\" href=\"/favicon.ico\" sizes=\"any\">",
      "<title>",
      escape(title),
      "</title>",
      ~s(<link rel="stylesheet" href="/assets/app.css">),
      "</head><body>",
      body,
      "</body></html>"
    ])
  end

  defp result(title, content) do
    document(title, [
      "<main class=\"result\"><p><a href=\"/\">Back to PDF Playground</a></p><h1>",
      escape(title),
      "</h1>",
      content,
      "</main>"
    ])
  end

  defp outline_json(value) do
    case value do
      items when is_list(items) ->
        Enum.map(items, &outline_json/1)

      %{title: title, page: page, view: view, open: open, children: children} ->
        %{
          title: title,
          page: page,
          view: outline_json_view(view),
          open: open,
          children: outline_json(children)
        }
    end
  end

  defp outline_json_view(view) do
    case view do
      :fit -> "fit"
      :fit_b -> "fit_b"
      {:fit_h, top} -> ["fit_h", top]
      {:fit_v, left} -> ["fit_v", left]
      {:fit_bh, top} -> ["fit_bh", top]
      {:fit_bv, left} -> ["fit_bv", left]
      {:fit_r, left, bottom, right, top} -> ["fit_r", left, bottom, right, top]
      {:xyz, left, top, zoom} -> ["xyz", left, top, zoom]
    end
  end

  defp escape(value) do
    value
    |> IO.iodata_to_binary()
    |> Plug.HTML.html_escape()
    |> IO.iodata_to_binary()
  end
end
