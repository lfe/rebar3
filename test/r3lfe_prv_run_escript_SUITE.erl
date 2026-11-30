-module(r3lfe_prv_run_escript_SUITE).

-include_lib("common_test/include/ct.hrl").
-include_lib("stdlib/include/assert.hrl").
-include_lib("kernel/include/file.hrl").

%% CT callbacks
-export([
    all/0,
    init_per_suite/1,
    end_per_suite/1,
    init_per_testcase/2,
    end_per_testcase/2
]).

%% Test cases
-export([
    run_escript_provider_registers/1,
    find_escript_from_state/1,
    find_escript_from_config_atom/1,
    find_escript_from_config_string/1,
    find_escript_from_app_name/1,
    find_escript_fallback/1,
    parse_args_empty/1,
    parse_args_with_separator/1,
    parse_args_multiple_args/1,
    command_runner_preserves_argv_and_status/1,
    command_runner_eof_before_status/1,
    command_runner_invalid_timeout_and_spawn/1,
    command_preflight_expired_deadline_preempts_queued_output/1,
    command_runner_timeout_kills_child/1,
    command_runner_output_resets_timeout/1,
    command_runner_closed_output_device_cleans_child/1,
    command_runner_preserves_call_cwd_and_environment/1,
    command_runner_redacts_private_diagnostic_context/1,
    command_runner_caller_disconnect_cleans_child/1,
    command_runner_normal_exit_preserves_detached_child/1,
    run_escript_provider_reports_failure/1,
    determine_escript_path_from_config/1,
    format_error_escript_not_found/1,
    format_error_run_error/1,
    format_error_generic/1
]).

%%====================================================================
%% CT Callbacks
%%====================================================================

all() ->
    [
        run_escript_provider_registers,
        find_escript_from_state,
        find_escript_from_config_atom,
        find_escript_from_config_string,
        find_escript_from_app_name,
        find_escript_fallback,
        parse_args_empty,
        parse_args_with_separator,
        parse_args_multiple_args,
        command_runner_preserves_argv_and_status,
        command_runner_eof_before_status,
        command_runner_invalid_timeout_and_spawn,
        command_preflight_expired_deadline_preempts_queued_output,
        command_runner_timeout_kills_child,
        command_runner_output_resets_timeout,
        command_runner_closed_output_device_cleans_child,
        command_runner_preserves_call_cwd_and_environment,
        command_runner_redacts_private_diagnostic_context,
        command_runner_caller_disconnect_cleans_child,
        command_runner_normal_exit_preserves_detached_child,
        run_escript_provider_reports_failure,
        determine_escript_path_from_config,
        format_error_escript_not_found,
        format_error_run_error,
        format_error_generic
    ].

init_per_suite(Config) ->
    application:ensure_all_started(lfe),
    application:ensure_all_started(erlexec),
    Config.

end_per_suite(_Config) ->
    ok.

init_per_testcase(_TestCase, Config) ->
    TestDir = test_utils:create_temp_dir("run_escript"),
    [{test_dir, TestDir} | Config].

end_per_testcase(_TestCase, Config) ->
    TestDir = ?config(test_dir, Config),
    test_utils:cleanup_temp_dir(TestDir),
    ok.

%%====================================================================
%% Test Cases
%%====================================================================

run_escript_provider_registers(_Config) ->
    State = rebar_state:new(),

    {ok, State1} = r3lfe_prv_run_escript:init(State),

    Providers = rebar_state:providers(State1),
    ?assert(length(Providers) > 0),
    ok.

find_escript_from_state(_Config) ->
    %% Test when escript_path is set in state
    EscriptPath = "/path/to/my_escript",
    State = rebar_state:new(),
    State1 = rebar_state:escript_path(State, EscriptPath),

    Result = r3lfe_prv_run_escript:find_escript(State1),
    ?assertEqual(EscriptPath, Result),
    ok.

find_escript_from_config_atom(Config) ->
    TestDir = ?config(test_dir, Config),

    %% Create state with escript_name as atom
    BuildDir = filename:join(TestDir, "_build"),
    State = rebar_state:new(),
    State1 = rebar_state:set(State, escript_name, my_script),
    State2 = rebar_state:set(State1, base_dir, BuildDir),

    Result = r3lfe_prv_run_escript:determine_escript_path(State2),
    %% rebar_dir:base_dir appends the current profile (default)
    ?assert(string:str(Result, "my_script") > 0),
    ok.

find_escript_from_config_string(Config) ->
    TestDir = ?config(test_dir, Config),

    %% Create state with escript_name as string
    BuildDir = filename:join(TestDir, "_build"),
    State = rebar_state:new(),
    State1 = rebar_state:set(State, escript_name, "my_script"),
    State2 = rebar_state:set(State1, base_dir, BuildDir),

    Result = r3lfe_prv_run_escript:determine_escript_path(State2),
    %% rebar_dir:base_dir appends the current profile (default)
    ?assert(string:str(Result, "my_script") > 0),
    ok.

find_escript_from_app_name(Config) ->
    TestDir = ?config(test_dir, Config),

    %% Create app info
    {ok, AppInfo} = rebar_app_info:new(test_app, "0.1.0", TestDir),

    %% Create state with project apps
    BuildDir = filename:join(TestDir, "_build"),
    State = rebar_state:new(),
    State1 = rebar_state:project_apps(State, [AppInfo]),
    State2 = rebar_state:set(State1, base_dir, BuildDir),

    Result = r3lfe_prv_run_escript:determine_escript_path(State2),
    %% Should contain the app name
    ?assert(string:str(Result, "test_app") > 0),
    ok.

find_escript_fallback(Config) ->
    TestDir = ?config(test_dir, Config),

    %% Create state with no config and no apps
    BuildDir = filename:join(TestDir, "_build"),
    State = rebar_state:new(),
    State1 = rebar_state:set(State, base_dir, BuildDir),

    Result = r3lfe_prv_run_escript:determine_escript_path(State1),
    %% Should contain the fallback name "escript"
    ?assert(string:str(Result, "escript") > 0),
    ok.

parse_args_empty(_Config) ->
    %% Test with no arguments
    State = rebar_state:new(),
    State1 = rebar_state:command_args(State, []),

    Result = r3lfe_prv_run_escript:parse_args(State1),
    ?assertEqual([], Result),
    ok.

parse_args_with_separator(_Config) ->
    %% Test with -- separator but no args
    State = rebar_state:new(),
    State1 = rebar_state:command_args(State, ["--"]),

    Result = r3lfe_prv_run_escript:parse_args(State1),
    ?assertEqual([], Result),
    ok.

parse_args_multiple_args(_Config) ->
    %% Test with -- separator and multiple args
    State = rebar_state:new(),
    State1 = rebar_state:command_args(State, ["lfe", "run-escript", "--", "arg1", "arg2", "--verbose"]),

    Result = r3lfe_prv_run_escript:parse_args(State1),
    ?assertEqual(["arg1", "arg2", "--verbose"], Result),
    ok.

command_runner_preserves_argv_and_status(Config) ->
    TestDir = ?config(test_dir, Config),
    Script = filename:join(TestDir, "argv fixture.sh"),
    ArgvFile = filename:join(TestDir, "argv.bin"),
    Args = ["hello world", "", "quote'and\"", "123", ",", "; touch must-not-exist",
            "$(touch also-must-not-exist)"],
    ScriptText = [
        "#!/bin/sh\n",
        "printf '%s\\0' \"$@\" > '", ArgvFile, "'\n",
        "printf 'runner-stdout-marker\\n'\n",
        "printf 'runner-stderr-marker\\n' >&2\n",
        "exit 7\n"
    ],
    ok = write_executable(Script, ScriptText),
    ct:capture_start(),
    Result = r3lfe_command:run(Script, Args, infinity),
    Output = lists:flatten(ct:capture_get()),
    ct:capture_stop(),
    ExpectedArgv = iolist_to_binary(lists:join([0], Args) ++ [0]),
    {ok, ActualArgv} = file:read_file(ArgvFile),
    ?assertEqual(ExpectedArgv, ActualArgv),
    ?assertEqual({error, {command_failed, 7}}, Result),
    ?assert(string:find(Output, "runner-stdout-marker") =/= nomatch),
    ?assert(string:find(Output, "runner-stderr-marker") =/= nomatch),
    ?assertNot(filelib:is_file("must-not-exist")),
    ?assertNot(filelib:is_file("also-must-not-exist")),
    Exit73Script = filename:join(TestDir, "exit 73.sh"),
    ok = write_executable(Exit73Script, "#!/bin/sh\nexit 73\n"),
    ?assertEqual({error, {command_failed, 73}},
        r3lfe_command:run(Exit73Script, [], infinity)),
    ok.

command_runner_eof_before_status(Config) ->
    TestDir = ?config(test_dir, Config),
    Script = filename:join(TestDir, "eof first.sh"),
    ok = write_executable(Script,
        "#!/bin/sh\nexec 1>&- 2>&-\n/bin/sleep 0.2\nexit 7\n"),
    ?assertEqual({error, {command_failed, 7}}, r3lfe_command:run(Script, [], 3000)),
    ok.

command_runner_invalid_timeout_and_spawn(Config) ->
    TestDir = ?config(test_dir, Config),
    Marker = filename:join(TestDir, "must-not-run"),
    Script = filename:join(TestDir, "must-not-run.sh"),
    ok = write_executable(Script, ["#!/bin/sh\ntouch '", Marker, "'\n"]),
    ?assertMatch({error, {command_start_failed, {invalid_command_timeout, 0}}},
        r3lfe_command:run(Script, [], 0)),
    %% The native erlexec port reports an execve failure as child status 1 on
    %% this platform, so preserve the status it actually reports.
    ?assertEqual({error, {command_failed, 1}},
        r3lfe_command:run(filename:join(TestDir, "missing executable"), [], infinity)),
    NonExecutable = filename:join(TestDir, "real non-executable"),
    NonExecutableMarker = filename:join(TestDir, "non-executable-ran"),
    ok = test_utils:write_file(NonExecutable,
        ["#!/bin/sh\ntouch '", NonExecutableMarker, "'\n"]),
    ok = file:change_mode(NonExecutable, 8#644),
    {ok, BeforeInfo} = file:read_file_info(NonExecutable),
    ?assertEqual({error, {command_failed, 1}},
        r3lfe_command:run(NonExecutable, [], infinity)),
    {ok, AfterInfo} = file:read_file_info(NonExecutable),
    ?assertEqual(BeforeInfo#file_info.mode, AfterInfo#file_info.mode),
    ?assertEqual(8#644, AfterInfo#file_info.mode band 8#777),
    ?assertNot(filelib:is_file(NonExecutableMarker)),
    ?assertNot(filelib:is_file(Marker)),
    ok.

command_preflight_expired_deadline_preempts_queued_output(_Config) ->
    Parent = self(),
    Worker = spawn(fun() ->
        process_flag(trap_exit, true),
        {ok, LightPid, OsPid} = exec:run_link(["/bin/sleep", "30"],
            [stdout, {stderr, stdout}, {stdin, close}], 3000),
        Monitor = erlang:monitor(process, LightPid),
        CallerMonitor = erlang:monitor(process, Parent),
        lists:foreach(fun(_) ->
            self() ! {stdout, OsPid, <<"already queued output">>}
        end, lists:seq(1, 8)),
        Result = r3lfe_command:collect_preflight(
            Parent, CallerMonitor, LightPid, OsPid, Monitor,
            erlang:monotonic_time(millisecond) - 1, <<>>),
        erlang:demonitor(CallerMonitor, [flush]),
        Parent ! {preflight_deadline_regression, self(), OsPid, Result}
    end),
    {OsPid, Result} = receive
        {preflight_deadline_regression, Worker, ChildOsPid, ChildResult} ->
            {ChildOsPid, ChildResult}
    after 7000 -> ct:fail(preflight_deadline_regression_timed_out)
    end,
    ?assertEqual({error, {probe_timeout, <<>>}}, Result),
    ?assertNot(pid_alive(integer_to_list(OsPid))),
    ok.

command_runner_timeout_kills_child(Config) ->
    TestDir = ?config(test_dir, Config),
    Script = filename:join(TestDir, "silent child.sh"),
    PidFile = filename:join(TestDir, "child.pid"),
    ok = write_executable(Script, [
        "#!/bin/sh\n",
        "echo $$ > '", PidFile, "'\n",
        "echo child-ready\n",
        "exec /bin/sleep 30\n"
    ]),
    Parent = self(),
    Unrelated = spawn(fun() ->
        process_flag(trap_exit, true),
        {ok, LightPid, OsPid} = exec:run_link(["/bin/sleep", "30"],
            [stdout, {stderr, stdout}, {stdin, close}], 3000),
        Parent ! {unrelated_managed_child, self(), LightPid, OsPid},
        receive
            cleanup ->
                _ = exec:stop_and_wait(LightPid, 3000),
                Parent ! {unrelated_managed_child_cleaned, self()}
        end
    end),
    OtherOsPid = receive
        {unrelated_managed_child, Unrelated, _LightPid, OsPid} -> OsPid
    after 5000 -> ct:fail(unrelated_child_not_started)
    end,
    ProcessesBefore = lists:sort(exec:which_children()),
    TrapExitBefore = process_info(self(), trap_exit),
    ?assertEqual({error, command_timeout}, r3lfe_command:run(Script, [], 1500)),
    ?assertEqual(TrapExitBefore, process_info(self(), trap_exit)),
    ProcessesAfter = lists:sort(exec:which_children()),
    ?assertEqual(ProcessesBefore, ProcessesAfter),
    ?assert(lists:member(OtherOsPid, ProcessesAfter)),
    {ok, PidText} = file:read_file(PidFile),
    ChildPid = list_to_integer(string:trim(binary_to_list(PidText))),
    ?assertNot(pid_alive(integer_to_list(ChildPid))),
    ?assertEqual(undefined, exec:pid(ChildPid)),
    ?assert(is_process_alive(Unrelated)),
    Unrelated ! cleanup,
    receive {unrelated_managed_child_cleaned, Unrelated} -> ok
    after 5000 -> ct:fail(unrelated_child_cleanup_failed)
    end,
    ok.

command_runner_output_resets_timeout(Config) ->
    TestDir = ?config(test_dir, Config),
    Script = filename:join(TestDir, "steady output.sh"),
    ok = write_executable(Script,
        "#!/bin/sh\ni=0\nwhile [ $i -lt 4 ]; do echo steady-stdout; echo steady-stderr >&2; /bin/sleep 0.06; i=$((i + 1)); done\nexit 0\n"),
    ct:capture_start(),
    Result = r3lfe_command:run(Script, [], 150),
    Output = lists:flatten(ct:capture_get()),
    ct:capture_stop(),
    ?assertEqual(ok, Result),
    ?assert(string:find(Output, "steady-stdout") =/= nomatch),
    ?assert(string:find(Output, "steady-stderr") =/= nomatch),
    ok.

command_runner_closed_output_device_cleans_child(Config) ->
    TestDir = ?config(test_dir, Config),
    Script = filename:join(TestDir, "closed-device child.sh"),
    PidFile = filename:join(TestDir, "closed-device child.pid"),
    DevicePath = filename:join(TestDir, "closed-device.log"),
    ok = write_executable(Script, [
        "#!/bin/sh\n",
        "echo $$ > '", PidFile, "'\n",
        "echo output-before-block\n",
        "exec /bin/sleep 30\n"
    ]),
    {ok, Device} = file:open(DevicePath, [write]),
    Parent = self(),
    Worker = spawn(fun() ->
        group_leader(Device, self()),
        Parent ! {worker_has_closed_device, self()},
        receive close_now -> ok end,
        ok = file:close(Device),
        Result = r3lfe_command:run(Script, [], infinity),
        Parent ! {closed_device_result, self(), Result},
        receive stay_alive -> ok end
    end),
    receive {worker_has_closed_device, Worker} -> ok after 1000 -> ct:fail(worker_not_ready) end,
    Worker ! close_now,
    receive {closed_device_result, Worker, Result} ->
        ?assertMatch({error, {command_output_failed, terminated}}, Result)
    after 5000 ->
        ct:fail(closed_device_run_did_not_return)
    end,
    {ok, PidText} = file:read_file(PidFile),
    ChildPid = list_to_integer(string:trim(binary_to_list(PidText))),
    ?assertNot(pid_alive(integer_to_list(ChildPid))),
    ?assertEqual(undefined, exec:pid(ChildPid)),
    ?assert(is_process_alive(Worker)),
    Worker ! stay_alive,
    ok.

command_runner_preserves_call_cwd_and_environment(Config) ->
    TestDir = ?config(test_dir, Config),
    Script = filename:join(TestDir, "context fixture.sh"),
    FirstDir = filename:join(TestDir, "context one"),
    SecondDir = filename:join(TestDir, "context two"),
    EnvName = "ARC03_S02_CALL_CONTEXT",
    PreviousEnv = os:getenv(EnvName),
    {ok, OriginalCwd} = file:get_cwd(),
    ok = file:make_dir(FirstDir),
    ok = file:make_dir(SecondDir),
    ok = write_executable(Script, "#!/bin/sh\nprintf '%s\\n' \"$PWD\"\nprintf '%s\\n' \"$ARC03_S02_CALL_CONTEXT\"\n"),
    try
        lists:foreach(fun({Dir, Value}) ->
            ok = file:set_cwd(Dir),
            true = os:putenv(EnvName, Value),
            TrapExitBefore = process_info(self(), trap_exit),
            ct:capture_start(),
            Result = r3lfe_command:run(Script, [], infinity),
            Output = lists:flatten(ct:capture_get()),
            ct:capture_stop(),
            ?assertEqual(ok, Result),
            ?assert(string:find(Output, Dir) =/= nomatch),
            ?assert(string:find(Output, Value) =/= nomatch),
            ?assertEqual(TrapExitBefore, process_info(self(), trap_exit))
        end, [{FirstDir, "first owned value"}, {SecondDir, "second owned value"}])
    after
        ok = file:set_cwd(OriginalCwd),
        case PreviousEnv of
            false -> true = os:unsetenv(EnvName);
            Value -> true = os:putenv(EnvName, Value)
        end
    end,
    ok.

command_runner_redacts_private_diagnostic_context(_Config) ->
    Sentinel = "ARC03_S02_PRIVATE_SENTINEL=owned value with spaces",
    EnvOption = {env, [clear, Sentinel]},
    Options = [stdout, EnvOption, {cd, "/private/owned caller cwd"}],
    Request = {port, {{run, ["/bin/echo", "private argv sentinel"], Options}, link, false}},
    CallFailure = {noproc, {gen_server, call, [exec, Request, 30000]}},
    Reason = {command_cleanup_failed,
              {worker_failed, {exit, CallFailure}},
              #{context => [{env, [clear, Sentinel]},
                            #{env => Sentinel, nested => {env, Sentinel}}]}},
    Stack = [
        {exec, do_run, [{run, ["/bin/echo"], Options}, link, 30000],
         [{file, "exec.erl"}, {line, 1289}, {error_info, #{env => Sentinel}}]},
        {r3lfe_command, run_command, ["private command args", Options],
         [{file, "r3lfe_command.erl"}, {line, 250}]},
        malformed_stack_frame
    ],
    {error, SafeReason, SafeStack} =
        r3lfe_command:normalize_exception(error, Reason, Stack),
    Formatted = lists:flatten(io_lib:format("~tp~n~tp", [SafeReason, SafeStack])),
    ?assertEqual(nomatch, string:find(Formatted, Sentinel)),
    ?assertEqual(nomatch, string:find(Formatted, "private argv sentinel")),
    ?assertEqual(nomatch, string:find(Formatted, "private command args")),
    ?assertEqual(nomatch, string:find(Formatted, "owned caller cwd")),
    ?assert(string:find(Formatted, "gen_server") =/= nomatch),
    ?assert(string:find(Formatted, "{port,run}") =/= nomatch),
    ?assert(string:find(Formatted, "do_run") =/= nomatch),
    ?assert(string:find(Formatted, "1289") =/= nomatch),
    ?assertEqual([], lists:filter(fun(Frame) -> Frame =:= malformed_stack_frame end,
                                  SafeStack)),
    ?assertEqual({error, SafeReason, SafeStack},
        r3lfe_command:normalize_exception(error, SafeReason, SafeStack)),
    Caught = try erlang:raise(error, SafeReason, SafeStack) of
        _ -> unexpected_success
    catch error:CaughtReason:CaughtStack -> {error, CaughtReason, CaughtStack} end,
    ?assertMatch({error, SafeReason, _}, Caught),
    ?assertEqual(nomatch, string:find(
        lists:flatten(io_lib:format("~tp", [Caught])), Sentinel)),
    {exit, SafeExitReason, SafeExitStack} =
        r3lfe_command:normalize_exception(exit, CallFailure, Stack),
    CaughtExit = try erlang:raise(exit, SafeExitReason, SafeExitStack) of
        _ -> unexpected_success
    catch exit:ExitReason:ExitStack -> {exit, ExitReason, ExitStack} end,
    ?assertMatch({exit, SafeExitReason, _}, CaughtExit),
    ?assertEqual(nomatch, string:find(
        lists:flatten(io_lib:format("~tp", [CaughtExit])), Sentinel)),
    OpaqueRequest = {gen_server, call,
                     [exec, {request, {port, run, "opaque request sentinel"}}, 10]},
    {error, SafeOpaqueRequest, _} =
        r3lfe_command:normalize_exception(error, OpaqueRequest, []),
    SafeOpaqueText = lists:flatten(io_lib:format("~tp", [SafeOpaqueRequest])),
    ?assertEqual(nomatch, string:find(SafeOpaqueText, "opaque request sentinel")),
    ?assert(string:find(SafeOpaqueText, "unknown") =/= nomatch),
    ok.

command_runner_normal_exit_preserves_detached_child(Config) ->
    TestDir = ?config(test_dir, Config),
    Script = filename:join(TestDir, "detached child.sh"),
    PidFile = filename:join(TestDir, "detached child.pid"),
    StopFile = filename:join(TestDir, "detached child.stop"),
    ok = write_executable(Script, [
        "#!/bin/sh\n",
        "( count=0; while [ ! -e '", StopFile, "' ] && [ $count -lt 50 ]; do\n",
        "  /bin/sleep 0.1\n",
        "  count=$((count + 1))\n",
        "done ) </dev/null >/dev/null 2>&1 &\n",
        "child=$!\n",
        "echo $child > '", PidFile, "'\n",
        "exit 0\n"
    ]),
    ?assertEqual(ok, r3lfe_command:run(Script, [], infinity)),
    {ok, PidText} = file:read_file(PidFile),
    ChildPid = list_to_integer(string:trim(binary_to_list(PidText))),
    try
        ?assert(pid_alive(integer_to_list(ChildPid)))
    after
        ok = file:write_file(StopFile, <<"stop">>),
        ?assert(wait_for_pid_exit(integer_to_list(ChildPid), 2000))
    end,
    ?assertNot(pid_alive(integer_to_list(ChildPid))),
    ok.

command_runner_caller_disconnect_cleans_child(Config) ->
    TestDir = ?config(test_dir, Config),
    Script = filename:join(TestDir, "caller disconnect child.sh"),
    PidFile = filename:join(TestDir, "caller disconnect child.pid"),
    ok = write_executable(Script, [
        "#!/bin/sh\n",
        "echo $$ > '", PidFile, "'\n",
        "echo caller-disconnect-ready\n",
        "exec /bin/sleep 5\n"
    ]),
    Caller = spawn(fun() -> r3lfe_command:run(Script, [], infinity) end),
    {ok, PidText} = wait_for_file(PidFile, 5000),
    ChildPid = list_to_integer(string:trim(binary_to_list(PidText))),
    exit(Caller, kill),
    ?assert(wait_for_pid_exit(integer_to_list(ChildPid), 5000)),
    ?assertEqual(undefined, exec:pid(ChildPid)),
    ok.

run_escript_provider_reports_failure(Config) ->
    TestDir = ?config(test_dir, Config),
    Script = filename:join(TestDir, "provider failure.sh"),
    ok = write_executable(Script,
        "#!/bin/sh\necho provider-stdout\necho provider-stderr >&2\nexit 7\n"),
    State0 = rebar_state:escript_path(rebar_state:new(), Script),
    State = rebar_state:command_args(State0, ["--", "one arg"]),
    ct:capture_start(),
    Result = r3lfe_prv_run_escript:do(State),
    Output = lists:flatten(ct:capture_get()),
    ct:capture_stop(),
    ?assertMatch({error, _}, Result),
    {error, Error} = Result,
    ?assert(string:find(Error, "status: 7") =/= nomatch),
    ?assert(string:find(Output, "provider-stdout") =/= nomatch),
    ?assert(string:find(Output, "provider-stderr") =/= nomatch),
    SuccessScript = filename:join(TestDir, "provider success.sh"),
    ok = write_executable(SuccessScript,
        "#!/bin/sh\necho success-stdout\necho success-stderr >&2\nexit 0\n"),
    SuccessState = rebar_state:escript_path(rebar_state:new(), SuccessScript),
    ct:capture_start(),
    SuccessResult = r3lfe_prv_run_escript:do(SuccessState),
    SuccessOutput = lists:flatten(ct:capture_get()),
    ct:capture_stop(),
    ?assertMatch({ok, _}, SuccessResult),
    ?assert(string:find(SuccessOutput, "success-stdout") =/= nomatch),
    ?assert(string:find(SuccessOutput, "success-stderr") =/= nomatch),
    ok.

determine_escript_path_from_config(Config) ->
    TestDir = ?config(test_dir, Config),

    %% Create state with multiple apps
    {ok, AppInfo1} = rebar_app_info:new(app1, "0.1.0", TestDir),
    {ok, AppInfo2} = rebar_app_info:new(app2, "0.1.0", TestDir),

    BuildDir = filename:join(TestDir, "_build"),
    State = rebar_state:new(),
    State1 = rebar_state:project_apps(State, [AppInfo1, AppInfo2]),
    State2 = rebar_state:set(State1, base_dir, BuildDir),

    %% Should use first app's name
    Result = r3lfe_prv_run_escript:determine_escript_path(State2),
    ?assert(string:str(Result, "app1") > 0),
    ok.

format_error_escript_not_found(_Config) ->
    Path = "/path/to/missing_escript",
    Error = {escript_not_found, Path},

    Result = r3lfe_prv_run_escript:format_error(Error),
    ?assert(is_list(Result)),
    ?assert(string:str(lists:flatten(Result), "not found") > 0),
    ?assert(string:str(lists:flatten(Result), Path) > 0),
    ok.

format_error_run_error(_Config) ->
    Reason = {some_error, "details"},
    Error = {run_error, Reason},

    Result = r3lfe_prv_run_escript:format_error(Error),
    ?assert(is_list(Result)),
    ?assert(string:str(lists:flatten(Result), "execution failed") > 0),
    ok.

format_error_generic(_Config) ->
    Error = unknown_error,

    Result = r3lfe_prv_run_escript:format_error(Error),
    ?assert(is_list(Result)),
    ok.

write_executable(Path, Content) ->
    ok = test_utils:write_file(Path, Content),
    file:change_mode(Path, 8#755).

wait_for_pid_exit(Pid, Timeout) ->
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    wait_for_pid_exit_until(Pid, Deadline).

wait_for_file(Path, Timeout) ->
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    wait_for_file_until(Path, Deadline).

wait_for_file_until(Path, Deadline) ->
    case file:read_file(Path) of
        {ok, Contents} -> {ok, Contents};
        {error, enoent} ->
            case erlang:monotonic_time(millisecond) < Deadline of
                true -> timer:sleep(50), wait_for_file_until(Path, Deadline);
                false -> {error, timeout}
            end;
        Error -> Error
    end.

wait_for_pid_exit_until(Pid, Deadline) ->
    case pid_alive(Pid) of
        false -> true;
        true ->
            case erlang:monotonic_time(millisecond) < Deadline of
                true -> timer:sleep(50), wait_for_pid_exit_until(Pid, Deadline);
                false -> false
            end
    end.

pid_alive(Pid) ->
    Port = open_port({spawn_executable, "/bin/kill"},
                     [exit_status, {args, ["-0", string:trim(Pid)]}]),
    receive
        {Port, {exit_status, 0}} -> true;
        {Port, {exit_status, _Status}} -> false
    after 2000 ->
        port_close(Port),
        true
    end.
