defmodule NativeElixirPdfUtilities.HtmlToPdf.FontCacheStore do
  @moduledoc false

  @doc false
  @spec lookup(atom(), term()) :: [tuple()]
  def lookup(table, key) do
    :ets.lookup(table, key)
  rescue
    # The supervisor can remove the named table between any two cache reads.
    ArgumentError -> []
  end

  @doc false
  @spec publish(pid(), term()) :: :ok
  def publish(cache, request) do
    GenServer.call(cache, request, :infinity)
  catch
    # Only publish to the process captured before loading. If it terminated,
    # the caller keeps the computed value and the replacement begins empty.
    :exit, {reason, {GenServer, :call, [^cache, ^request, :infinity]}}
    when reason != :calling_self ->
      :ok
  end
end
