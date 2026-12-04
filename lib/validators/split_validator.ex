defmodule NativeElixirPdfUtilities.Validators.SplitValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Limits
  alias NativeElixirPdfUtilities.Validators.AssemblyValidator
  alias NativeElixirPdfUtilities.Validators.OutlineValidator
  alias NativeElixirPdfUtilities.Validators.PdfValidator
  alias NativeElixirPdfUtilities.Validators.TransformValidator

  @doc false
  @spec prepare_each_page(PdfValidator.context(), term()) ::
          {:ok, [TransformValidator.output()]} | {:error, {atom(), Diagnostics.diagnostic()}}
  def prepare_each_page(context, options \\ []) do
    with {:ok, target} <- AssemblyValidator.target(options),
         {:ok, page_count} <- page_count(context),
         :ok <- validate_output_count(page_count),
         groups = Enum.map(page_numbers(page_count), &[&1]) do
      prepare_groups(context, groups, target)
    end
  end

  @doc false
  @spec prepare_ranges(PdfValidator.context(), term(), term()) ::
          {:ok, [TransformValidator.output()]} | {:error, {atom(), Diagnostics.diagnostic()}}
  def prepare_ranges(context, ranges, options \\ []) do
    with {:ok, target} <- AssemblyValidator.target(options),
         {:ok, page_count} <- page_count(context),
         :ok <- validate_range_list(ranges) do
      prepare_range_groups(context, ranges, page_count, target)
    end
  end

  @doc false
  @spec prepare_after_page(PdfValidator.context(), term(), term()) ::
          {:ok, [TransformValidator.output()]} | {:error, {atom(), Diagnostics.diagnostic()}}
  def prepare_after_page(context, page_number, options \\ []) do
    with {:ok, target} <- AssemblyValidator.target(options),
         {:ok, page_count} <- page_count(context),
         :ok <- validate_split_point(page_number, page_count),
         :ok <- validate_output_count(2),
         groups = [Enum.to_list(1..page_number), Enum.to_list((page_number + 1)..page_count)] do
      prepare_groups(context, groups, target)
    end
  end

  @doc false
  @spec validate_aggregate_output_bytes(non_neg_integer()) ::
          :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_aggregate_output_bytes(bytes) do
    case bytes <= Limits.get(:max_output_bytes) do
      true -> :ok
      false -> limit_error("aggregate split output bytes exceed the limit")
    end
  end

  defp page_count(context) do
    case context do
      %{pages: pages} when is_list(pages) -> {:ok, length(pages)}
      _ -> error(:validation, :invalid_pdf_input, "shared PDF validation context is malformed")
    end
  end

  defp page_numbers(page_count) do
    case page_count do
      0 -> []
      page_count -> Enum.to_list(1..page_count)
    end
  end

  defp validate_range_list(ranges) do
    case NativeElixirPdfUtilities.Validators.CollectionValidator.bounded_length(
           ranges,
           Limits.get(:max_entries)
         ) do
      {:ok, count} when count > 0 -> :ok
      :limit_exceeded -> limit_error("split output count exceeds the limit")
      _ -> error(:page_range, :invalid_page_range, "split ranges must be a non-empty list")
    end
  end

  defp validate_range(range, page_count) do
    case range do
      %Range{} ->
        TransformValidator.expand_page_selection([range], page_count, false)

      _ ->
        error(:page_range, :invalid_page_range, "split ranges must be ascending Range values")
    end
  end

  defp validate_split_point(page_number, page_count) do
    case is_integer(page_number) and page_number >= 1 and page_number < page_count do
      true ->
        :ok

      false ->
        error(
          :page_selection,
          :invalid_page_selection,
          "split point must be between page 1 and page #{max(page_count - 1, 0)}"
        )
    end
  end

  defp validate_output_count(output_count) do
    case output_count <= Limits.get(:max_entries) do
      true -> :ok
      false -> limit_error("split output count exceeds the limit")
    end
  end

  defp prepare_groups(context, groups, target) do
    case groups do
      [] ->
        {:ok, []}

      _ ->
        with {:ok, source} <-
               AssemblyValidator.prepare_source(context, Stream.concat(groups), target) do
          groups
          |> Enum.with_index(1)
          |> Enum.reduce_while({:ok, [], 0}, fn {group, index}, {:ok, prepared, object_writes} ->
            case prepare_group(source, group, object_writes, target,
                   source: "split result #{index}"
                 ) do
              {:ok, input, object_writes} -> {:cont, {:ok, [input | prepared], object_writes}}
              {:error, _} = error -> {:halt, error}
            end
          end)
          |> case do
            {:ok, prepared, _object_writes} -> {:ok, Enum.reverse(prepared)}
            {:error, _} = error -> error
          end
        end
    end
  end

  defp prepare_range_groups(context, ranges, page_count, target) do
    ranges
    |> Enum.reduce_while({:ok, []}, fn range, {:ok, groups} ->
      case validate_range(range, page_count) do
        {:ok, group} -> {:cont, {:ok, [group | groups]}}
        {:error, _} = error -> {:halt, error}
      end
    end)
    |> case do
      {:ok, groups} -> prepare_groups(context, Enum.reverse(groups), target)
      {:error, _} = error -> error
    end
  end

  defp prepare_group(source, group, object_writes, target, opts) do
    with {:ok, input} <- AssemblyValidator.prepare_selection(source, group, %{}, target, opts),
         {:ok, {[input], _metadata} = output} <-
           AssemblyValidator.prepare_output([input], target, opts) do
      outline_items = OutlineValidator.count_items(input.outlines)
      outline_objects = if outline_items == 0, do: 0, else: outline_items + 1
      object_writes = object_writes + length(input.objects) + outline_objects + 2

      case object_writes <= Limits.get(:max_entries) do
        true -> {:ok, output, object_writes}
        false -> limit_error("split object writes exceed the limit")
      end
    end
  end

  defp limit_error(message) do
    Diagnostics.error(:limits, :resource_limit_exceeded, message,
      operation: :split,
      module: __MODULE__
    )
  end

  defp error(stage, reason, message) do
    Diagnostics.error(stage, reason, message, operation: :split, module: __MODULE__)
  end
end
