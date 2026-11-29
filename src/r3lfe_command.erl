-module(r3lfe_command).

-export([run/3]).

-type inactivity_timeout() :: pos_integer() | infinity.
-type reason() ::
    {command_failed, integer()} |
    command_timeout |
    {command_start_failed, term()} |
    {command_cleanup_failed, term()}.

-spec run(file:filename_all(), [string()], inactivity_timeout()) -> ok | {error, reason()}.
run(Executable, Args, Timeout) when is_list(Executable), is_list(Args) ->
    case valid_timeout(Timeout) of
        false ->
            {error, {command_start_failed, {invalid_command_timeout, Timeout}}};
        true ->
            start(Executable, Args, Timeout)
    end;
run(_Executable, _Args, Timeout) ->
    {error, {command_start_failed, {invalid_command_arguments, Timeout}}}.

-spec valid_timeout(term()) -> boolean().
valid_timeout(infinity) -> true;
valid_timeout(Timeout) when is_integer(Timeout), Timeout > 0 -> true;
valid_timeout(_) -> false.

-spec start(file:filename_all(), [string()], inactivity_timeout()) -> ok | {error, reason()}.
start(Executable, Args, Timeout) ->
    AbsoluteExecutable = filename:absname(Executable),
    case open_command_port(AbsoluteExecutable, Args) of
        {ok, Port} ->
            case erlang:port_info(Port, os_pid) of
                {os_pid, OsPid} ->
                    collect(Port, OsPid, Timeout, false, undefined);
                undefined ->
                    close_owned_port(Port),
                    {error, {command_start_failed, missing_os_pid}}
            end;
        {error, Reason} ->
            {error, {command_start_failed, Reason}}
    end.

-spec open_command_port(file:filename_all(), [string()]) -> {ok, port()} | {error, term()}.
open_command_port(Executable, Args) ->
    try open_port(
        {spawn_executable, Executable},
        [stream, exit_status, use_stdio, stderr_to_stdout, in, eof, {args, Args}]
    ) of
        Port -> {ok, Port}
    catch
        error:Reason -> {error, Reason}
    end.

-spec collect(port(), integer(), inactivity_timeout(), boolean(), undefined | integer()) ->
    ok | {error, reason()}.
collect(Port, _OsPid, _Timeout, Eof, Status)
    when Eof =:= true, is_integer(Status) ->
    close_owned_port(Port),
    case Status of
        0 -> ok;
        _ -> {error, {command_failed, Status}}
    end;
collect(Port, OsPid, Timeout, Eof, Status) ->
    receive
        {Port, {data, Data}} ->
            ok = io:put_chars(Data),
            collect(Port, OsPid, Timeout, Eof, Status);
        {Port, eof} ->
            collect(Port, OsPid, Timeout, true, Status);
        {Port, {exit_status, ExitStatus}} ->
            collect(Port, OsPid, Timeout, Eof, ExitStatus)
    after Timeout ->
        case collect_available(Port, OsPid, Timeout, Eof, Status, false) of
            {complete, Result} -> Result;
            {pending, true, Eof1, Status1} ->
                collect(Port, OsPid, Timeout, Eof1, Status1);
            {pending, false, _Eof1, _Status1} ->
                timeout(Port, OsPid)
        end
    end.

-spec collect_available(port(), integer(), inactivity_timeout(), boolean(), undefined | integer(), boolean()) ->
    {pending, boolean(), boolean(), undefined | integer()} |
        {complete, ok | {error, reason()}}.
collect_available(Port, OsPid, Timeout, Eof, Status, DataSeen) ->
    receive
        {Port, {data, Data}} ->
            ok = io:put_chars(Data),
            collect_available(Port, OsPid, Timeout, Eof, Status, true);
        {Port, eof} ->
            case Eof andalso is_integer(Status) of
                true -> {complete, result(Status, Port)};
                false -> collect_available(Port, OsPid, Timeout, true, Status, DataSeen)
            end;
        {Port, {exit_status, ExitStatus}} ->
            case Eof of
                true -> {complete, result(ExitStatus, Port)};
                false -> collect_available(Port, OsPid, Timeout, Eof, ExitStatus, DataSeen)
            end
    after 0 ->
        {pending, DataSeen, Eof, Status}
    end.

-spec result(integer(), port()) -> ok | {error, reason()}.
result(Status, Port) ->
    close_owned_port(Port),
    case Status of
        0 -> ok;
        _ -> {error, {command_failed, Status}}
    end.

-spec timeout(port(), integer()) -> {error, reason()}.
timeout(Port, OsPid) ->
    KillResult = terminate_child(OsPid),
    case collect_after_termination(Port, 5000, false, undefined) of
        {ok, _Status} ->
            close_owned_port(Port),
            {error, command_timeout};
        {error, ChildCleanupReason} ->
            close_owned_port(Port),
            {error, {command_cleanup_failed, {KillResult, ChildCleanupReason}}}
    end.

-spec terminate_child(integer()) -> ok | {error, term()}.
terminate_child(OsPid) ->
    case os:type() of
        {unix, _} ->
            start_kill_helper(OsPid);
        Other ->
            {error, {unsupported_os, Other}}
    end.

-spec start_kill_helper(integer()) -> ok | {error, term()}.
start_kill_helper(OsPid) ->
    case open_kill_port(OsPid) of
        {ok, Port} ->
            try wait_kill_helper(Port)
            after close_owned_port(Port)
            end;
        {error, Reason} ->
            {error, {kill_helper_start_failed, Reason}}
    end.

-spec open_kill_port(integer()) -> {ok, port()} | {error, term()}.
open_kill_port(OsPid) ->
    try open_port(
        {spawn_executable, "/bin/kill"},
        [exit_status, use_stdio, stderr_to_stdout, in,
         {args, ["-KILL", integer_to_list(OsPid)]}]
    ) of
        Port -> {ok, Port}
    catch
        error:Reason -> {error, Reason}
    end.

-spec wait_kill_helper(port()) -> ok | {error, term()}.
wait_kill_helper(Port) ->
    receive
        {Port, {exit_status, 0}} -> ok;
        {Port, {exit_status, Status}} -> {error, {kill_helper_failed, Status}}
    after 2000 ->
        {error, kill_helper_timeout}
    end.

-spec collect_after_termination(port(), pos_integer(), boolean(), undefined | integer()) ->
    {ok, integer()} | {error, term()}.
collect_after_termination(_Port, _Timeout, true, Status)
    when is_integer(Status) ->
    {ok, Status};
collect_after_termination(Port, Timeout, Eof, Status) ->
    receive
        {Port, {data, Data}} ->
            ok = io:put_chars(Data),
            collect_after_termination(Port, Timeout, Eof, Status);
        {Port, eof} ->
            collect_after_termination(Port, Timeout, true, Status);
        {Port, {exit_status, ExitStatus}} ->
            collect_after_termination(Port, Timeout, Eof, ExitStatus)
    after Timeout ->
        case collect_termination_available(Port, Eof, Status) of
            {complete, ExitStatus} -> {ok, ExitStatus};
            pending -> {error, child_exit_not_observed}
        end
    end.

-spec collect_termination_available(port(), boolean(), undefined | integer()) ->
    pending | {complete, integer()}.
collect_termination_available(Port, Eof, Status) ->
    receive
        {Port, {data, Data}} ->
            ok = io:put_chars(Data),
            collect_termination_available(Port, Eof, Status);
        {Port, eof} ->
            case is_integer(Status) of
                true -> {complete, Status};
                false -> collect_termination_available(Port, true, Status)
            end;
        {Port, {exit_status, ExitStatus}} ->
            case Eof of
                true -> {complete, ExitStatus};
                false -> collect_termination_available(Port, Eof, ExitStatus)
            end
    after 0 ->
        pending
    end.

-spec close_owned_port(port()) -> ok.
close_owned_port(Port) ->
    try port_close(Port) of
        true -> ok
    catch
        error:badarg -> ok
    end.
