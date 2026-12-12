defmodule NativeElixirPdfUtilities.Validators.CompareFieldValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Validators.FormValidator

  @doc false
  @spec fields(map()) :: {:ok, [map()]} | {:error, Diagnostics.detailed_error()}
  def fields(context) do
    with {:ok, form} <- FormValidator.inspect_document(context) do
      # A signature can be an opaque, document-local reference. Object numbers
      # cannot establish whether signatures in different documents are equal.
      unsupported =
        Enum.find(form.fields, fn field ->
          field.type == :unsupported or (field.type == :signature and field.value != nil)
        end)

      if unsupported do
        Diagnostics.error(
          :forms,
          :unsupported_form,
          "Cannot compare this field type or signed signature. Set compare_forms: false to skip forms.",
          source: unsupported.name,
          module: __MODULE__
        )
      else
        {:ok, form.fields}
      end
    end
  end
end
