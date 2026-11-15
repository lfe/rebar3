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
    add_test_paths/1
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
         "Function selector (currently unsupported by ltest)"},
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

    %% Ensure ltest is available
    case code:ensure_loaded(ltest) of
        {module, ltest} ->
            run_tests(State);
        {error, _} ->
            {error, "ltest not found. Add ltest to deps in rebar.config"}
    end.

-spec format_error(term()) -> iolist().
format_error(Reason) ->
    io_lib:format("~p", [Reason]).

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

    %% Run ltest
    TestOpts = build_test_opts(Opts),

    case needs_selector_support(TestOpts) andalso
        not erlang:function_exported(ltest, 'normalize-selectors', 1) of
        true ->
            {error,
             "ltest selection requires a selector-capable ltest library; "
             "published ltest 0.14.0 does not support selectors"};
        false ->
            ?INFO("Running LFE tests...", []),

            Result = ltest:run(TestOpts),

            case Result of
                ok ->
                    {ok, State};
                {error, Reason} ->
                    {error, format_error(Reason)}
            end
    end.

-spec needs_selector_support(map()) -> boolean().
needs_selector_support(Opts) ->
    lists:any(
        fun(Key) -> maps:get(Key, Opts, undefined) =/= undefined end,
        [modules, module, suite, test]
    ).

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
        {ok, _Unknown} -> Opts;
        error -> Opts
    end.

-spec info(string()) -> iolist().
info(Description) ->
    io_lib:format(
        "~n~s~n"
        "~n"
        "Runs LFE tests using the ltest framework.~n"
        "~n"
        "Requires ltest as a dependency.~n"
        "~n"
        "Options:~n"
        "  --module MODULE  Run one or more test modules~n"
        "  --suite MODULE   Alias for --module~n"
        "  --test-type TYPE Select unit, system, integration, or all~n"
        "  --test TEST      Function selection is unsupported by ltest~n"
        "  --verbose        Enable verbose output~n",
        [Description]
    ).
