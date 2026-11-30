-module(r3lfe_prv_ltest).
-behaviour(provider).

-export([
    init/1,
    do/1,
    format_error/1
]).

%% Exported for testing
-ifdef(TEST).
-export([
    build_test_opts/1,
    add_test_paths/1,
    validate_test_option/1,
    validate_ltest_capabilities/1,
    validate_selector_capability/2
]).
-endif.

-include("r3lfe.hrl").

-define(PROVIDER, ltest).
-define(DEPS, [{default, compile}]).

%%====================================================================
%% Provider API
%%====================================================================

-spec init(rebar_state:t()) -> {ok, rebar_state:t()}.
init(State) ->
    Description = "Run LFE tests using ltest",

    Opts = [
        {module, $m, "module", string,
         "Test module(s) to run"},
        {suite, $s, "suite", string,
         "Alias for --module"},
        {'test-type', $T, "test-type", string,
         "Test group: unit, system, integration, or all"},
        {test, $t, "test", string,
         "Function selection is unsupported"},
        {verbose, $v, "verbose", boolean,
         "Verbose output"},
        {listener, $l, "listener", atom,
         "Test listener (ltest or eunit)"}
    ],

    Provider = providers:create([
        {namespace, ?NAMESPACE},
        {name, ?PROVIDER},
        {module, ?MODULE},
        {bare, true},
        {deps, ?DEPS},
        {example, "rebar3 lfe ltest"},
        {opts, Opts},
        {short_desc, Description},
        {desc, info(Description)}
    ]),

    {ok, rebar_state:add_provider(State, Provider)}.

-spec do(rebar_state:t()) -> {ok, rebar_state:t()} | {error, string()}.
do(State) ->
    ?DEBUG("LFE ltest provider starting", []),
    run_tests(State).

-spec format_error(term()) -> iolist().
format_error(Reason) ->
    case Reason of
        List when is_list(List) ->
            Flat = lists:flatten(List),
            case io_lib:printable_unicode_list(Flat) of
                true -> Flat;
                false -> io_lib:format("~p", [Reason])
            end;
        _ -> io_lib:format("~p", [Reason])
    end.

%%====================================================================
%% Internal functions
%%====================================================================

-spec run_tests(rebar_state:t()) -> {ok, rebar_state:t()} | {error, iolist()}.
run_tests(State) ->
    %% Set up code paths (deps, plugins, and project apps for testing)
    rebar_paths:set_paths([deps, plugins, runtime], State),
    add_test_paths(State),

    %% Get test options
    {Opts, _Args} = rebar_state:command_parsed_args(State),

    TestOpts = build_test_opts(Opts),
    case validate_test_option(TestOpts) of
        {error, Reason} ->
            {error, Reason};
        ok ->
            run_with_ltest(State, TestOpts)
    end.

-spec run_with_ltest(rebar_state:t(), map()) -> {ok, rebar_state:t()} | {error, iolist()}.
run_with_ltest(State, TestOpts) ->
    case code:ensure_loaded(ltest) of
        {module, ltest} ->
            Exports = ltest:module_info(exports),
            case validate_ltest_capabilities(Exports) of
                ok ->
                    case validate_selector_capability(TestOpts, Exports) of
                        ok -> run_ltest(State, TestOpts);
                        {error, Reason} -> {error, Reason}
                    end;
                {error, Reason} -> {error, Reason}
            end;
        {error, _Reason} ->
            {error,
             "ltest not found. Add {ltest, \"~> 0.14\"} to the test profile dependencies."}
    end.

-spec validate_ltest_capabilities([{atom(), arity()}]) -> ok | {error, string()}.
validate_ltest_capabilities(Exports) ->
    Required = [{run, 1}, {'adapt-run-result', 1}],
    Missing = [Capability || Capability <- Required,
                             not lists:member(Capability, Exports)],
    case Missing of
        [] -> ok;
        _ ->
            {error,
             "ltest 0.14.0 or newer is required: the loaded ltest module lacks "
             "run/1 or adapt-run-result/1. Upgrade the test dependency."}
    end.

-spec validate_test_option(map()) -> ok | {error, string()}.
validate_test_option(TestOpts) ->
    case maps:get(test, TestOpts, undefined) of
        undefined -> ok;
        _Value ->
            {error,
             "--test/-t function selection is unsupported; ltest has no supported function-selector API."}
    end.

-spec validate_selector_capability(map(), [{atom(), arity()}]) -> ok | {error, string()}.
validate_selector_capability(TestOpts, Exports) ->
    SelectorRequested = lists:any(
        fun(Key) -> maps:get(Key, TestOpts, undefined) =/= undefined end,
        [module, suite]
    ),
    case SelectorRequested andalso
        not lists:member({'normalize-selectors', 1}, Exports) of
        true ->
            {error,
             "module/suite selection requires a selector-capable ltest library; "
             "published ltest 0.14.0 supports ordinary runs but not selectors."};
        false -> ok
    end.

-spec run_ltest(rebar_state:t(), map()) -> {ok, rebar_state:t()} | {error, iolist()}.
run_ltest(State, TestOpts) ->
    ?INFO("Running LFE tests...", []),
    case ltest:run(TestOpts) of
        ok ->
            {ok, State};
        {error, Reason} ->
            {error, format_error(Reason)};
        Other ->
            {error, format_error({unexpected_ltest_result, Other})}
    end.

-spec add_test_paths(rebar_state:t()) -> ok.
add_test_paths(State) ->
    Apps = rebar_state:project_apps(State),

    lists:foreach(
        fun(AppInfo) ->
            AppDir = rebar_app_info:dir(AppInfo),
            TestDir = filename:join(AppDir, "test"),
            case filelib:is_dir(TestDir) of
                true ->
                    code:add_patha(TestDir);
                false ->
                    ok
            end
        end,
        Apps
    ),

    ok.

-spec build_test_opts(proplists:proplist()) -> map().
build_test_opts(Opts) ->
    TestOpts = translate_test_type(maps:from_list(Opts)),

    %% Map listener shorthand to actual listener module
    %% Users specify 'ltest' or 'eunit', we convert to 'ltest-listener' or 'eunit_surefire'
    case proplists:get_value(listener, Opts) of
        undefined ->
            TestOpts;
        ltest ->
            maps:put('test-listener', 'ltest-listener', TestOpts);
        eunit ->
            maps:put('test-listener', eunit_surefire, TestOpts);
        Other ->
            ?WARN("Unknown listener '~p', using default", [Other]),
            TestOpts
    end.

-spec translate_test_type(map()) -> map().
translate_test_type(Opts) ->
    case maps:find('test-type', Opts) of
        {ok, "unit"} -> maps:put('test-type', unit, Opts);
        {ok, "system"} -> maps:put('test-type', system, Opts);
        {ok, "integration"} -> maps:put('test-type', integration, Opts);
        {ok, "all"} -> maps:put('test-type', all, Opts);
        {ok, _Invalid} -> Opts;
        error -> Opts
    end.

-spec info(string()) -> iolist().
info(Description) ->
    io_lib:format(
        "~n~s~n"
        "~n"
        "Runs LFE tests using the ltest framework.~n"
        "~n"
        "Requires ltest 0.14.0 or newer in the test profile dependencies.~n"
        "  {deps, [{ltest, \"~~> 0.14\"}]}.~n"
        "~n"
        "Options:~n"
        "  --module MODULE  Select module(s) (requires selector-capable ltest)~n"
        "  --suite MODULE   Alias for --module~n"
        "  --test-type TYPE Select unit, system, integration, or all~n"
        "  --test TEST      Function selection is unsupported~n"
        "  --verbose        Enable verbose output~n",
        [Description]
    ).
