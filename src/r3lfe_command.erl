-module(r3lfe_command).

-export([run/3]).

-ifdef(TEST).
-export([collect_preflight/7, normalize_exception/3]).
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
                {error, Reason} ->
                    {error, {command_start_failed, safe_diagnostic(Reason)}}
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
                    {error, {command_cleanup_failed,
                             {worker_exit_after_result, safe_diagnostic(Reason)}}}
            end;
        {Ref, {raise, Class, Reason, Stack}} ->
            receive
                {'DOWN', Monitor, process, Worker, normal} ->
                    {SafeClass, SafeReason, SafeStack} =
                        normalize_exception(Class, Reason, Stack),
                    erlang:raise(SafeClass, SafeReason, SafeStack);
                {'DOWN', Monitor, process, Worker, WorkerReason} ->
                    {SafeClass, SafeReason, SafeStack} =
                        normalize_exception(
                            Class, {Reason, {worker_exit, WorkerReason}}, Stack),
                    erlang:raise(SafeClass, SafeReason, SafeStack)
            end;
        {'DOWN', Monitor, process, Worker, Reason} ->
            {error, {command_cleanup_failed, {worker_failed, safe_diagnostic(Reason)}}}
    end.

-spec worker(pid(), reference(), file:filename_all(), [string()], inactivity_timeout()) -> ok.
worker(Parent, Ref, Executable, Args, Timeout) ->
    process_flag(trap_exit, true),
    CallerMonitor = erlang:monitor(process, Parent),
    try
        Result = run_owned_child(Parent, CallerMonitor, Executable, Args, Timeout),
        Parent ! {Ref, {result, safe_diagnostic(Result)}}
    catch
        Class:Reason:Stack ->
            {SafeClass, SafeReason, SafeStack} = normalize_exception(Class, Reason, Stack),
            Parent ! {Ref, {raise, SafeClass, SafeReason, SafeStack}}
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
                        ok ->
                            {SafeClass, SafeReason, SafeStack} =
                                normalize_exception(Class, Reason, Stack),
                            erlang:raise(SafeClass, SafeReason, SafeStack);
                        {error, CleanupReason} ->
                            {SafeClass, SafeReason, SafeStack} = normalize_exception(
                                Class,
                                {Reason, {command_cleanup_failed, CleanupReason}},
                                Stack),
                            erlang:raise(SafeClass, SafeReason, SafeStack)
                    end
            end;
        {error, Reason} ->
            {error, {command_start_failed, Reason}}
    end.

-spec normalize_exception(term(), term(), term()) -> {atom(), term(), list()}.
normalize_exception(Class, Reason, Stack) ->
    SafeClass = case Class of
        error -> error;
        exit -> exit;
        throw -> throw;
        _ -> error
    end,
    {SafeClass, safe_diagnostic(Reason), safe_stacktrace(Stack)}.

-spec safe_diagnostic(term()) -> term().
safe_diagnostic(Diagnostic) ->
    try normalize_diagnostic(Diagnostic)
    catch
        _:_ -> {diagnostic_redacted, normalization_failed}
    end.

normalize_diagnostic({env, _Value}) ->
    {env, redacted};
normalize_diagnostic({gen_server, call, [Server, Request, Timeout]}) ->
    {gen_server, call,
     [safe_server(Server), {request, request_operation(Request)},
      safe_diagnostic(Timeout)]};
normalize_diagnostic({gen_server, call, [Server, Request]}) ->
    {gen_server, call,
     [safe_server(Server), {request, request_operation(Request)}]};
normalize_diagnostic(Tuple) when is_tuple(Tuple) ->
    list_to_tuple([safe_diagnostic(Element) || Element <- tuple_to_list(Tuple)]);
normalize_diagnostic(Map) when is_map(Map) ->
    maps:from_list([normalize_map_entry(Key, Value)
                    || {Key, Value} <- maps:to_list(Map)]);
normalize_diagnostic([Head | Tail]) ->
    [safe_diagnostic(Head) | safe_diagnostic(Tail)];
normalize_diagnostic([]) ->
    [];
normalize_diagnostic(Value) ->
    Value.

safe_server(Server) when is_atom(Server); is_pid(Server) ->
    Server;
safe_server({Name, Node}) when is_atom(Name), is_atom(Node) ->
    {Name, Node};
safe_server(_Server) ->
    unknown.

request_operation({port, {{run, _Command, _Options}, _Link, _Sync}}) ->
    {port, run};
request_operation({port, _Request}) ->
    port;
request_operation({request, Operation}) ->
    safe_request_operation(Operation);
request_operation({manage, _Request}) ->
    manage;
request_operation({signal, _Request}) ->
    signal;
request_operation({Operation, _Request}) when is_atom(Operation) ->
    safe_request_operation(Operation);
request_operation(Operation) ->
    safe_request_operation(Operation).

safe_request_operation({port, run}) ->
    {port, run};
safe_request_operation(Operation)
        when Operation =:= port; Operation =:= run; Operation =:= manage;
             Operation =:= signal; Operation =:= stop ->
    Operation;
safe_request_operation(_Request) ->
    unknown.

-spec safe_stacktrace(term()) -> list().
safe_stacktrace(Stack) ->
    try lists:filtermap(fun safe_stack_frame/1, Stack)
    catch
        _:_ -> []
    end.

safe_stack_frame({Module, Function, Args, Location})
        when is_atom(Module), is_atom(Function) ->
    case stack_arity(Args) of
        {ok, Arity} ->
            {true, {Module, Function, Arity, safe_stack_location(Location)}};
        error ->
            false
    end;
safe_stack_frame({Module, Function, Args})
        when is_atom(Module), is_atom(Function) ->
    case stack_arity(Args) of
        {ok, Arity} -> {true, {Module, Function, Arity, []}};
        error -> false
    end;
safe_stack_frame(_Frame) ->
    false.

stack_arity(Arity) when is_integer(Arity), Arity >= 0 ->
    {ok, Arity};
stack_arity(Args) when is_list(Args) ->
    try {ok, length(Args)} catch _:_ -> error end;
stack_arity(_Args) ->
    error.

normalize_map_entry(Key, _Value) when Key =:= env; Key =:= "env"; Key =:= <<"env">> ->
    {Key, redacted};
normalize_map_entry(Key, Value) ->
    {safe_diagnostic(Key), safe_diagnostic(Value)}.

safe_stack_location(Location) when is_list(Location) ->
    lists:filtermap(fun
        ({file, File}) when is_list(File); is_binary(File) -> {true, {file, File}};
        ({line, Line}) when is_integer(Line), Line >= 0 -> {true, {line, Line}};
        (_) -> false
    end, Location);
safe_stack_location(_) ->
    [].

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
