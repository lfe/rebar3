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
    command_runner_timeout_kills_child/1,
    command_runner_output_resets_timeout/1,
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
        command_runner_timeout_kills_child,
        command_runner_output_resets_timeout,
        run_escript_provider_reports_failure,
        determine_escript_path_from_config,
        format_error_escript_not_found,
        format_error_run_error,
        format_error_generic
    ].

init_per_suite(Config) ->
    application:ensure_all_started(lfe),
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
    Args = ["hello world", "", "quote'and\"", "123", "; touch must-not-exist",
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
    ?assertMatch({error, {command_start_failed, _}},
        r3lfe_command:run(filename:join(TestDir, "missing executable"), [], infinity)),
    ?assertMatch({error, {command_start_failed, _}},
        r3lfe_command:run(filename:join(TestDir, "not executable"), [], infinity)),
    ?assertNot(filelib:is_file(Marker)),
    ok.

command_runner_timeout_kills_child(Config) ->
    TestDir = ?config(test_dir, Config),
    Script = filename:join(TestDir, "silent child.sh"),
    PidFile = filename:join(TestDir, "child.pid"),
    Marker = filename:join(TestDir, "late-marker"),
    ok = write_executable(Script, [
        "#!/bin/sh\n",
        "echo $$ > '", PidFile, "'\n",
        "echo child-ready\n",
        "exec /bin/sleep 30\n",
        "echo late > '", Marker, "'\n"
    ]),
    PortsBefore = lists:sort(erlang:ports()),
    ?assertEqual({error, command_timeout}, r3lfe_command:run(Script, [], 1500)),
    PortsAfter = lists:sort(erlang:ports()),
    ?assertEqual(PortsBefore, PortsAfter),
    {ok, PidText} = file:read_file(PidFile),
    ?assertNot(pid_alive(binary_to_list(PidText))),
    ?assertNot(filelib:is_file(Marker)),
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
