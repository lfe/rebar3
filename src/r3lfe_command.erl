-module(r3lfe_command).

-export([run/3]).

-ifdef(TEST).
-export([collect_preflight/7]).
-endif.

-type inactivity_timeout() :: pos_integer() | infinity.
-type reason() ::
    {command_failed, non_neg_integer()} |
    command_timeout |
    {command_start_failed, term()} |
    {command_output_failed, term()} |
    {command_cleanup_failed, term()}.

-define(START_TIMEOUT, 30000).
-define(CLEANUP_TIMEOUT, 5000).
-define(PREFLIGHT_TIMEOUT, 3000).
-define(PREFLIGHT_OUTPUT_LIMIT, 1024).
-define(GROUP_KILL,
    "/bin/sh -c 'PATH=/dev/null; export PATH; command kill -s KILL -- -\"$CHILD_PID\"'").

-spec run(file:filename_all(), [string()], inactivity_timeout()) ->
    ok | {error, reason()}.
run(Executable, Args, Timeout) when is_list(Executable), is_list(Args) ->
    case valid_timeout(Timeout) of
        false ->
            {error, {command_start_failed, {invalid_command_timeout, Timeout}}};
        true ->
            case start_erlexec() of
                ok -> run_worker(Executable, Args, Timeout);
                {error, Reason} -> {error, {command_start_failed, Reason}}
            end
    end;
run(_Executable, _Args, Timeout) ->
    {error, {command_start_failed, {invalid_command_arguments, Timeout}}}.

-spec valid_timeout(term()) -> boolean().
valid_timeout(infinity) -> true;
valid_timeout(Timeout) when is_integer(Timeout), Timeout > 0 -> true;
valid_timeout(_) -> false.

-spec start_erlexec() -> ok | {error, term()}.
start_erlexec() ->
    case os:getenv("SHELL") of
        false -> {error, erlexec_requires_shell_environment};
        "" -> {error, erlexec_requires_shell_environment};
        _Shell ->
            case application:ensure_all_started(erlexec) of
                {ok, _Started} -> ok;
                {error, Reason} -> {error, {erlexec_start_failed, Reason}}
            end
    end.

-spec run_worker(file:filename_all(), [string()], inactivity_timeout()) ->
    ok | {error, reason()}.
run_worker(Executable, Args, Timeout) ->
    Parent = self(),
    Ref = make_ref(),
    {Worker, Monitor} = spawn_monitor(fun() ->
        worker(Parent, Ref, Executable, Args, Timeout)
    end),
    await_worker(Ref, Worker, Monitor).

-spec await_worker(reference(), pid(), reference()) -> ok | {error, reason()}.
await_worker(Ref, Worker, Monitor) ->
    receive
        {Ref, {result, Result}} ->
            receive
                {'DOWN', Monitor, process, Worker, normal} -> Result;
                {'DOWN', Monitor, process, Worker, Reason} ->
                    {error, {command_cleanup_failed, {worker_exit_after_result, Reason}}}
            end;
        {Ref, {raise, Class, Reason, Stack}} ->
            receive
                {'DOWN', Monitor, process, Worker, normal} -> erlang:raise(Class, Reason, Stack);
                {'DOWN', Monitor, process, Worker, WorkerReason} ->
                    erlang:raise(Class, {Reason, {worker_exit, WorkerReason}}, Stack)
            end;
        {'DOWN', Monitor, process, Worker, Reason} ->
            {error, {command_cleanup_failed, {worker_failed, Reason}}}
    end.

-spec worker(pid(), reference(), file:filename_all(), [string()], inactivity_timeout()) -> ok.
worker(Parent, Ref, Executable, Args, Timeout) ->
    process_flag(trap_exit, true),
    CallerMonitor = erlang:monitor(process, Parent),
    try
        Result = run_owned_child(Parent, CallerMonitor, Executable, Args, Timeout),
        Parent ! {Ref, {result, Result}}
    catch
        Class:Reason:Stack ->
            Parent ! {Ref, {raise, Class, Reason, Stack}}
    after
        erlang:demonitor(CallerMonitor, [flush])
    end,
    ok.

-spec run_owned_child(pid(), reference(), file:filename_all(), [string()], inactivity_timeout()) ->
    ok | {error, reason()}.
run_owned_child(Parent, CallerMonitor, Executable, Args, Timeout) ->
    case child_context() of
        {error, Reason} -> {error, {command_start_failed, Reason}};
        {ok, Context} ->
            case preflight_group_cleanup(Parent, CallerMonitor, Context) of
                ok -> run_command(Parent, CallerMonitor, Executable, Args, Timeout, Context);
                {error, Reason} ->
                    {error, {command_start_failed, {group_cleanup_unavailable, Reason}}}
            end
    end.

-spec child_context() -> {ok, [term()]} | {error, term()}.
child_context() ->
    case file:get_cwd() of
        {ok, Cwd} ->
            {ok, [{cd, Cwd}, {env, [clear | os:getenv()]}]};
        {error, Reason} ->
            {error, {cannot_capture_working_directory, Reason}}
    end.

-spec preflight_group_cleanup(pid(), reference(), [term()]) -> ok | {error, term()}.
preflight_group_cleanup(Parent, CallerMonitor, Context) ->
    Options = [stdout, {stderr, stdout}, {stdin, close}, {group, 0} | Context],
    Probe = "exec /bin/sh -c 'PATH=/dev/null; export PATH; command kill -s 0 -- -\"$$\" && exit 73'",
    case exec:run_link(Probe, Options, ?START_TIMEOUT) of
        {ok, LightPid, OsPid} ->
            Monitor = erlang:monitor(process, LightPid),
            Deadline = erlang:monotonic_time(millisecond) + ?PREFLIGHT_TIMEOUT,
            case collect_preflight(Parent, CallerMonitor, LightPid, OsPid,
                                   Monitor, Deadline, <<>>) of
                ok -> ok;
                {error, {caller_disconnected, _Cleanup}} -> {error, caller_disconnected};
                {error, Reason} -> {error, Reason}
            end;
        {error, Reason} -> {error, {probe_start_failed, Reason}}
    end.

-spec collect_preflight(pid(), reference(), pid(), integer(), reference(), integer(), binary()) ->
    ok | {error, term()}.
collect_preflight(Parent, CallerMonitor, LightPid, OsPid, Monitor, Deadline, Output) ->
    Remaining = max(0, Deadline - erlang:monotonic_time(millisecond)),
    case Remaining of
        0 ->
            preflight_timeout(LightPid, OsPid, Monitor, Output);
        _ ->
            receive
                {stdout, OsPid, Data} ->
                    collect_preflight(Parent, CallerMonitor, LightPid, OsPid, Monitor,
                                      Deadline, bounded_preflight_output(Output, Data));
                {'EXIT', LightPid, normal} ->
                    erlang:demonitor(Monitor, [flush]),
                    {error, {probe_status, 0, Output}};
                {'EXIT', LightPid, {exit_status, RawStatus}} ->
                    erlang:demonitor(Monitor, [flush]),
                    case exec:status(RawStatus) of
                        {status, 73} -> ok;
                        {status, Status} -> {error, {probe_status, Status, Output}};
                        {signal, Signal, _Core} ->
                            {error, {probe_signal, Signal, exec:signal_to_int(Signal), Output}}
                    end;
                {'EXIT', LightPid, Reason} ->
                    erlang:demonitor(Monitor, [flush]),
                    {error, {probe_exit, Reason, Output}};
                {'DOWN', Monitor, process, LightPid, Reason} ->
                    {error, {probe_down_without_status, Reason, Output}};
                {'DOWN', CallerMonitor, process, Parent, _Reason} = CallerDown ->
                    case cleanup_preflight(LightPid, OsPid, Monitor) of
                        ok -> {error, {caller_disconnected, CallerDown}};
                        {error, CleanupReason} ->
                            {error, {caller_disconnected, CleanupReason}}
                    end
            after Remaining ->
                preflight_timeout(LightPid, OsPid, Monitor, Output)
            end
    end.

-spec preflight_timeout(pid(), integer(), reference(), binary()) -> {error, term()}.
preflight_timeout(LightPid, OsPid, Monitor, Output) ->
        case cleanup_preflight(LightPid, OsPid, Monitor) of
            ok -> {error, {probe_timeout, Output}};
            {error, CleanupReason} -> {error, {probe_timeout, CleanupReason, Output}}
        end.

-spec bounded_preflight_output(binary(), binary()) -> binary().
bounded_preflight_output(Output, Data) ->
    Remaining = max(0, ?PREFLIGHT_OUTPUT_LIMIT - byte_size(Output)),
    Keep = min(Remaining, byte_size(Data)),
    Prefix = binary:part(Data, 0, Keep),
    <<Output/binary, Prefix/binary>>.

-spec cleanup_preflight(pid(), integer(), reference()) -> ok | {error, term()}.
cleanup_preflight(LightPid, OsPid, Monitor) ->
    KillResult = try exec:kill(LightPid, sigkill) of
        Result -> Result
    catch
        exit:Reason -> {error, {kill_call_exit, Reason}}
    end,
    await_preflight_exit(LightPid, OsPid, Monitor,
                         erlang:monotonic_time(millisecond) + ?CLEANUP_TIMEOUT,
                         KillResult).

-spec await_preflight_exit(pid(), integer(), reference(), integer(), term()) ->
    ok | {error, term()}.
await_preflight_exit(LightPid, OsPid, Monitor, Deadline, KillResult) ->
    Remaining = max(0, Deadline - erlang:monotonic_time(millisecond)),
    case Remaining of
        0 ->
            erlang:demonitor(Monitor, [flush]),
            {error, {preflight_child_termination_not_observed, KillResult}};
        _ ->
            receive
                {stdout, OsPid, _Data} ->
                    await_preflight_exit(LightPid, OsPid, Monitor, Deadline, KillResult);
                {'EXIT', LightPid, _Reason} ->
                    await_preflight_down(LightPid, Monitor, Deadline, KillResult);
                {'DOWN', Monitor, process, LightPid, _Reason} -> ok
            after Remaining ->
                erlang:demonitor(Monitor, [flush]),
                {error, {preflight_child_termination_not_observed, KillResult}}
            end
    end.

-spec await_preflight_down(pid(), reference(), integer(), term()) -> ok | {error, term()}.
await_preflight_down(LightPid, Monitor, Deadline, KillResult) ->
    Remaining = max(0, Deadline - erlang:monotonic_time(millisecond)),
    receive
        {'DOWN', Monitor, process, LightPid, _Reason} -> ok
    after Remaining ->
        erlang:demonitor(Monitor, [flush]),
        {error, {preflight_child_monitor_not_observed, KillResult}}
    end.

-spec command_options([term()]) -> [term()].
command_options(Context) ->
    [stdout, {stderr, stdout}, {stdin, close}, {group, 0},
     {kill, ?GROUP_KILL}, {kill_timeout, 1} | Context].

-spec run_command(pid(), reference(), file:filename_all(), [string()], inactivity_timeout(), [term()]) ->
    ok | {error, reason()}.
run_command(Parent, CallerMonitor, Executable, Args, Timeout, Context) ->
    Command = [filename:absname(Executable) | Args],
    case exec:run_link(Command, command_options(Context), ?START_TIMEOUT) of
        {ok, LightPid, OsPid} ->
            try collect(Parent, CallerMonitor, LightPid, OsPid, Timeout) of
                Result -> Result
            catch
                Class:Reason:Stack ->
                    case cleanup_child(LightPid) of
                        ok -> erlang:raise(Class, Reason, Stack);
                        {error, CleanupReason} ->
                            erlang:raise(Class,
                                         {Reason, {command_cleanup_failed, CleanupReason}},
                                         Stack)
                    end
            end;
        {error, Reason} ->
            {error, {command_start_failed, Reason}}
    end.

-spec collect(pid(), reference(), pid(), integer(), inactivity_timeout()) ->
    ok | {error, reason()}.
collect(Parent, CallerMonitor, LightPid, OsPid, Timeout) ->
    receive
        {stdout, OsPid, Data} ->
            case stream_output(Data) of
                ok -> collect(Parent, CallerMonitor, LightPid, OsPid, Timeout);
                {error, Reason} ->
                    case cleanup_child(LightPid) of
                        ok -> {error, {command_output_failed, Reason}};
                        {error, CleanupReason} ->
                            {error, {command_cleanup_failed,
                                     {output_failed, Reason, CleanupReason}}}
                    end
            end;
        {'EXIT', LightPid, normal} ->
            ok;
        {'EXIT', LightPid, {exit_status, RawStatus}} ->
            decode_status(RawStatus);
        {'EXIT', LightPid, Reason} ->
            {error, {command_cleanup_failed, {unclassified_child_exit, Reason}}};
        {'DOWN', CallerMonitor, process, Parent, _Reason} ->
            case cleanup_child(LightPid) of
                ok -> {error, {command_cleanup_failed, caller_disconnected}};
                {error, CleanupReason} ->
                    {error, {command_cleanup_failed,
                             {caller_disconnected, CleanupReason}}}
            end
    after Timeout ->
        case cleanup_child(LightPid) of
            ok -> {error, command_timeout};
            {error, CleanupReason} ->
                {error, {command_cleanup_failed, {timeout, CleanupReason}}}
        end
    end.

-spec stream_output(binary()) -> ok | {error, term()}.
stream_output(Data) ->
    try io:put_chars(Data) of
        ok -> ok;
        {error, Reason} -> {error, Reason}
    catch
        exit:terminated -> {error, terminated};
        error:terminated -> {error, terminated}
    end.

-spec decode_status(non_neg_integer()) -> ok | {error, reason()}.
decode_status(RawStatus) ->
    case exec:status(RawStatus) of
        {status, 0} -> ok;
        {status, Status} -> {error, {command_failed, Status}};
        {signal, Signal, _Core} ->
            {error, {command_failed, 128 + exec:signal_to_int(Signal)}}
    end.

-spec cleanup_child(pid()) -> ok | {error, term()}.
cleanup_child(LightPid) ->
    Deadline = erlang:monotonic_time(millisecond) + ?CLEANUP_TIMEOUT,
    Monitor = erlang:monitor(process, LightPid),
    Remaining = max(0, Deadline - erlang:monotonic_time(millisecond)),
    PhaseTimeout = max(1, Remaining div 2),
    StopResult = try exec:stop_and_wait(LightPid, PhaseTimeout) of
        Result -> Result
    catch
        exit:Reason -> {error, {stop_and_wait_exit, Reason}}
    end,
    wait_for_child_down(Monitor, LightPid, Deadline, StopResult).

-spec wait_for_child_down(reference(), pid(), integer(), term()) -> ok | {error, term()}.
wait_for_child_down(Monitor, LightPid, Deadline, StopResult) ->
    case StopResult of
        {error, _Reason} -> wait_for_monitored_child_down(Monitor, LightPid, Deadline, StopResult);
        _ExitStatus ->
            %% stop_and_wait returned only after consuming its DOWN notification.
            erlang:demonitor(Monitor, [flush]),
            ok
    end.

-spec wait_for_monitored_child_down(reference(), pid(), integer(), term()) ->
    ok | {error, term()}.
wait_for_monitored_child_down(Monitor, LightPid, Deadline, StopResult) ->
    Remaining = max(0, Deadline - erlang:monotonic_time(millisecond)),
    receive
        {'DOWN', Monitor, process, LightPid, _Reason} ->
            case StopResult of
                {error, not_found} -> ok;
                {error, timeout} -> ok;
                {error, Reason} -> {error, {child_down_after_stop_error, Reason}};
                _ -> ok
            end
    after Remaining ->
        erlang:demonitor(Monitor, [flush]),
        {error, {child_termination_not_observed, StopResult}}
    end.
