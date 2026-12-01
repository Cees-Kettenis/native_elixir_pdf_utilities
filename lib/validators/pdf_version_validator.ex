defmodule NativeElixirPdfUtilities.Validators.PdfVersionValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Validators.PdfValidator

  @type version :: {non_neg_integer(), non_neg_integer()}
  @type target :: {1, 7} | {2, 0}
  @type declaration :: %{version: version() | nil, extensions: map()}
  @type result(value) :: {:ok, value} | {:error, Diagnostics.detailed_error()}

  @doc "Returns the supported version declared by an admitted PDF header."
  @spec header_version(term()) :: version() | nil
  def header_version(pdf) do
    case pdf do
      <<"%PDF-", major, ?., minor, separator, _::binary>>
      when separator in [?\s, ?\t, ?\r, ?\n, ?\v, ?\f] ->
        parse(<<major, ?., minor>>)

      _ ->
        nil
    end
  end

  @doc "Reads the effective base version and validates extension declarations from the active catalog."
  @spec read_declaration(map(), map(), keyword()) :: result(declaration())
  def read_declaration(document, catalog, opts) do
    header = header_version(Map.get(document, :binary))
    version_entry = Map.get(catalog, "Version")

    value =
      case version_entry do
        {:ref, _} ->
          PdfValidator.resolve(document, version_entry, [missing_reference: :null] ++ opts)

        direct ->
          {:ok, direct}
      end

    with {:ok, value} <- value,
         {:ok, version} <- catalog_version(header, value, opts),
         {:ok, extensions} <-
           extensions(Map.get(catalog, "Extensions"), {header, value, version}, opts) do
      {:ok, %{version: version, extensions: extensions}}
    else
      {:error, {:invalid_pdf_input, %{stage: :resolution}}} -> malformed("/Version", opts)
      error -> error
    end
  end

  @doc "Resolves the supported write version for the caller's output family."
  @spec target(keyword()) :: result(target())
  def target(opts) do
    case Keyword.get(opts, :pdf_version, 1) do
      1 -> {:ok, {1, 7}}
      2 -> {:ok, {2, 0}}
      _ -> Diagnostics.error(:options, :invalid_options, "pdf_version must be integer 1 or 2")
    end
  end

  @doc "Checks a feature's minimum version against the selected output version."
  @spec require_version(version(), version(), String.t(), keyword()) ::
          :ok | {:error, Diagnostics.detailed_error()}
  def require_version(target, minimum, feature, opts \\ []) do
    if target >= minimum do
      :ok
    else
      Diagnostics.error(
        :version,
        :unsupported_pdf_feature,
        "#{feature} requires PDF #{format(minimum)}; output target is PDF #{format(target)}",
        opts
      )
    end
  end

  @doc "Diagnoses a retained legacy text string whose meaning would change in PDF 2.0."
  @spec validate_legacy_text(PdfValidator.document(), PdfValidator.value(), binary(), keyword()) ::
          :ok | {:error, Diagnostics.detailed_error()}
  def validate_legacy_text(document, value, field, opts) do
    # ISO 32000-2, 7.9.2.2 adds a UTF-8 BOM that was PDFDocEncoding in 1.x.
    case PdfValidator.resolve(document, value, opts) do
      {:ok, {kind, <<0xEF, 0xBB, 0xBF, _::binary>>}} when kind in [:hex, :string] ->
        Diagnostics.error(
          :version,
          :unsupported_pdf_feature,
          "retained #{field} begins with PDFDocEncoding bytes that PDF 2.0 interprets as a UTF-8 marker"
        )

      {:ok, _} ->
        :ok

      {:error, _} = failure ->
        failure
    end
  end

  @doc "Reports the source extensions that an artwork import cannot retain."
  @spec unsupported_extension_import(declaration()) :: {:error, Diagnostics.detailed_error()}
  def unsupported_extension_import(%{extensions: extensions, version: version}) do
    prefixes = extensions |> Map.keys() |> Enum.sort()

    Diagnostics.error(
      :version,
      :unsupported_pdf_feature,
      "artwork import cannot preserve the effect of PDF #{format(version)} /Extensions #{inspect(prefixes)}"
    )
  end

  @doc "Formats a concrete PDF version for a declaration or diagnostic."
  @spec format(version()) :: String.t()
  def format({major, minor}), do: "#{major}.#{minor}"

  defp parse(value) do
    case value do
      <<"1.", minor>> when minor in ?0..?7 -> {1, minor - ?0}
      "2.0" -> {2, 0}
      _ -> nil
    end
  end

  # ISO 32000-1 and -2, 7.7.2: the active catalog may raise the header version.
  defp catalog_version(header, value, opts) do
    case value do
      nil ->
        {:ok, header}

      {:name, name} ->
        case parse(name) do
          nil -> malformed("/Version", opts)
          version -> {:ok, max(header, version)}
        end

      _ ->
        malformed("/Version", opts)
    end
  end

  # ISO 32000-2, 7.12: developer prefixes can have several declarations in 2.0.
  defp extensions(value, {header, catalog_version, version}, opts) do
    case value do
      nil ->
        {:ok, %{}}

      dictionary when is_map(dictionary) ->
        case Map.pop(dictionary, "Type") do
          {type, declarations} when type in [nil, {:name, "Extensions"}] ->
            # ISO 32000-1, 7.12.3 bounds the base by both declarations.
            # ISO 32000-2, 7.12.4 instead uses the effective document version.
            base_limit =
              case {version, catalog_version} do
                {{2, 0}, _} -> version
                {_, {:name, name}} -> min(header, parse(name))
                _ -> version
              end

            if Enum.all?(declarations, fn {_prefix, entries} ->
                 case entries do
                   [_ | _] when version == {2, 0} ->
                     Enum.all?(entries, &valid_extension?(&1, version, base_limit))

                   entry ->
                     valid_extension?(entry, version, base_limit)
                 end
               end) do
              {:ok, declarations}
            else
              malformed("/Extensions", opts)
            end

          _ ->
            malformed("/Extensions", opts)
        end

      _ ->
        malformed("/Extensions", opts)
    end
  end

  defp valid_extension?(entry, version, base_limit) do
    case entry do
      %{"BaseVersion" => {:name, name}, "ExtensionLevel" => level} when is_integer(level) ->
        base = parse(name)
        type = Map.get(entry, "Type")

        is_tuple(base) and is_tuple(base_limit) and base <= base_limit and
          type in [nil, {:name, "DeveloperExtensions"}] and
          (version != {2, 0} or byte_string?(Map.get(entry, "URL"))) and
          (is_nil(Map.get(entry, "ExtensionRevision")) or byte_string?(entry["ExtensionRevision"]))

      _ ->
        false
    end
  end

  defp byte_string?(value) do
    case value do
      {kind, bytes} when kind in [:string, :hex] and is_binary(bytes) -> true
      _ -> false
    end
  end

  defp malformed(key, opts) do
    Diagnostics.error(
      :version,
      :invalid_pdf_input,
      "catalog #{key} declaration is malformed",
      opts
    )
  end
end
