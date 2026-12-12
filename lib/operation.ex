defmodule NativeElixirPdfUtilities.Operation do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Validators.{OperationValidator, ResourceBudgetValidator}

  @scope_key {__MODULE__, :request}

  @doc "Runs a public document operation in a disposable, bounded BEAM worker."
  @spec run(module(), atom(), (-> result)) ::
          result | {:error, {atom(), Diagnostics.diagnostic()}}
        when result: term()
  def run(module, operation, fun) do
    case Process.get(@scope_key) do
      nil ->
        request = OperationValidator.prepare(module, operation)
        sampled_overage = :atomics.new(1, signed: false)
        owner = self()
        metadata = Logger.metadata()

        {worker, monitor} =
          spawn_monitor(fn ->
            Process.put(@scope_key, request)
            Logger.metadata(metadata)
            worker = self()

            # Create the linked watcher inside the worker before document work
            # starts, so caller exit during setup cannot orphan an active job.
            # Sampling can wait for the worker to be scheduled; the caller's
            # independent receive deadline must never wait on that sampling.
            spawn_link(fn ->
              watch_memory(Process.monitor(owner), worker, request, sampled_overage)
            end)

            result =
              try do
                case OperationValidator.memory(self(), request) do
                  :exceeded ->
                    OperationValidator.failure(request, :memory)

                  :ok ->
                    # This runtime heap bound is checked at GC, with the VM's
                    # minimum heap size. Binaries are observed separately with
                    # deduplication, since the VM can count repeated references.
                    Process.flag(:max_heap_size, %{
                      size:
                        max(
                          div(request.memory, :erlang.system_info(:wordsize)),
                          elem(:erlang.system_info(:min_heap_size), 1)
                        ),
                      kill: true,
                      error_logger: false,
                      include_shared_binaries: false
                    })

                    value =
                      NativeElixirPdfUtilities.Validators.ResourceBudgetValidator.with_budget(fun)

                    case OperationValidator.memory(self(), request) do
                      :ok -> value
                      :exceeded -> OperationValidator.failure(request, :memory)
                    end
                end
              catch
                kind, reason -> {:operation_raise, kind, reason, __STACKTRACE__}
              end

            exit({:operation_result, result})
          end)

        try do
          outcome =
            receive do
              {:DOWN, ^monitor, :process, ^worker, reason} -> {:down, reason}
            after
              max(0, request.deadline - System.monotonic_time(:millisecond)) -> :timeout
            end

          case {:atomics.get(sampled_overage, 1), outcome} do
            {1, _} ->
              OperationValidator.failure(request, :memory)

            {0, :timeout} ->
              OperationValidator.failure(request, :timeout)

            {0, {:down, {:operation_result, {:operation_raise, kind, value, stacktrace}}}} ->
              :erlang.raise(kind, value, stacktrace)

            {0, {:down, {:operation_result, result}}} ->
              if System.monotonic_time(:millisecond) >= request.deadline,
                do: OperationValidator.failure(request, :timeout),
                else: result

            {0, {:down, reason}} ->
              OperationValidator.failure(request, :worker, reason)
          end
        after
          Process.exit(worker, :kill)
          Process.demonitor(monitor, [:flush])
        end

      _request ->
        fun.()
    end
  end

  @doc "Runs bounded work with the calling preparation's cumulative resource counters."
  @spec run_with_shared_budget(module(), atom(), (-> result)) ::
          result | {:error, {atom(), Diagnostics.diagnostic()}}
        when result: term()
  def run_with_shared_budget(module, operation, fun) do
    if Process.get(@scope_key) do
      fun.()
    else
      ResourceBudgetValidator.with_worker(fn scoped -> run(module, operation, scoped) end, fun)
    end
  end

  defp watch_memory(owner_monitor, worker, request, sampled_overage) do
    receive do
      {:DOWN, ^owner_monitor, :process, _owner, _reason} ->
        Process.exit(worker, :kill)
    after
      request.interval ->
        case OperationValidator.memory(worker, request) do
          :ok ->
            watch_memory(owner_monitor, worker, request, sampled_overage)

          :exceeded ->
            # A callback can trap linked exits. Record the cause before the
            # untrappable kill, whose DOWN reason is shared with other kills.
            :atomics.put(sampled_overage, 1, 1)
            Process.exit(worker, :kill)
        end
    end
  end
end
