-module(r3lfe_prv_ltest_SUITE).

-include_lib("common_test/include/ct.hrl").
-include_lib("stdlib/include/assert.hrl").

-export([
    all/0,
    init_per_suite/1,
    end_per_suite/1,
    init_per_testcase/2,
    end_per_testcase/2
]).

-export([
    ltest_provider_registers/1,
    ltest_provider_parses_selector_options/1,
    build_test_opts_default/1,
    build_test_opts_preserves_listener_options/1,
    build_test_opts_translates_known_test_types/1,
    build_test_opts_preserves_invalid_test_type/1,
    unsupported_function_selector_is_rejected/1,
    empty_function_selector_is_rejected/1,
    undefined_function_selector_is_ignored/1,
    ltest_minimum_capabilities_are_required/1,
    ltest_selector_capability_is_negotiated/1,
    add_test_paths_adds_test_dir/1,
    add_test_paths_no_test_dir/1,
    add_test_paths_multiple_apps/1,
    ltest_format_error_messages/1
]).

all() ->
    [
        ltest_provider_registers,
        ltest_provider_parses_selector_options,
        build_test_opts_default,
        build_test_opts_preserves_listener_options,
        build_test_opts_translates_known_test_types,
        build_test_opts_preserves_invalid_test_type,
        unsupported_function_selector_is_rejected,
        empty_function_selector_is_rejected,
        undefined_function_selector_is_ignored,
        ltest_minimum_capabilities_are_required,
        ltest_selector_capability_is_negotiated,
        add_test_paths_adds_test_dir,
        add_test_paths_no_test_dir,
        add_test_paths_multiple_apps,
        ltest_format_error_messages
    ].

init_per_suite(Config) ->
    application:ensure_all_started(lfe),
    Config.

end_per_suite(_Config) ->
    ok.

init_per_testcase(_TestCase, Config) ->
    TestDir = test_utils:create_temp_dir("ltest"),
    [{test_dir, TestDir}, {code_path_before, code:get_path()} | Config].

end_per_testcase(_TestCase, Config) ->
    TestDir = ?config(test_dir, Config),
    Paths = ?config(code_path_before, Config),
    lists:foreach(
        fun(Path) ->
            case lists:member(Path, Paths) of
                true -> ok;
                false -> true = code:del_path(Path)
            end
        end,
        code:get_path()
    ),
    ok = test_utils:cleanup_temp_dir(TestDir),
    ok.

ltest_provider_registers(_Config) ->
    State = rebar_state:new(),
    {ok, State1} = r3lfe_prv_ltest:init(State),
    Provider = get_ltest_provider(State1),
    Opts = providers:opts(Provider),
    ?assert(lists:keymember(module, 1, Opts)),
    ?assert(lists:keymember(suite, 1, Opts)),
    ?assert(lists:keymember('test-type', 1, Opts)),
    ?assert(lists:keymember(test, 1, Opts)),
    ok.

ltest_provider_parses_selector_options(_Config) ->
    Opts = providers:opts(get_ltest_provider_from_new_state()),
    {ok, {Parsed, []}} = getopt:parse(
        Opts,
        ["--module=alpha,beta", "--suite=beta,alpha", "--test-type=all"]
    ),
    ?assertEqual(
        [
            {module, "alpha,beta"},
            {suite, "beta,alpha"},
            {'test-type', "all"}
        ],
        Parsed
    ),
    {ok, {EmptyTest, []}} = getopt:parse(Opts, ["--test="]),
    ?assertEqual([{test, ""}], EmptyTest),
    ?assertMatch({error, _}, getopt:parse(Opts, ["--test"])),
    ok.

build_test_opts_default(_Config) ->
    ?assertEqual(#{}, r3lfe_prv_ltest:build_test_opts([])),
    ok.

build_test_opts_preserves_listener_options(_Config) ->
    ?assertEqual(
        #{listener => ltest, 'test-listener' => 'ltest-listener', verbose => true},
        r3lfe_prv_ltest:build_test_opts([{listener, ltest}, {verbose, true}])
    ),
    ?assertEqual(
        #{listener => eunit, 'test-listener' => eunit_surefire},
        r3lfe_prv_ltest:build_test_opts([{listener, eunit}])
    ),
    ?assertEqual(
        #{listener => unknown},
        r3lfe_prv_ltest:build_test_opts([{listener, unknown}])
    ),
    ok.

build_test_opts_translates_known_test_types(_Config) ->
    ?assertEqual(
        [{"unit", unit}, {"system", system}, {"integration", integration}, {"all", all}],
        [
            {Value, maps:get('test-type', r3lfe_prv_ltest:build_test_opts([
                {'test-type', Value}
            ]))}
         || Value <- ["unit", "system", "integration", "all"]
        ]
    ),
    ?assertEqual(
        #{module => "one", suite => "two"},
        r3lfe_prv_ltest:build_test_opts([{module, "one"}, {suite, "two"}])
    ),
    ok.

build_test_opts_preserves_invalid_test_type(_Config) ->
    Opts = r3lfe_prv_ltest:build_test_opts([{'test-type', "ALL"}]),
    ?assertEqual("ALL", maps:get('test-type', Opts)),
    ok.

unsupported_function_selector_is_rejected(_Config) ->
    ?assertMatch(
        {error, "--test/-t function selection is unsupported; ltest has no supported function-selector API."},
        r3lfe_prv_ltest:validate_test_option(#{test => "known_test"})
    ),
    ok.

empty_function_selector_is_rejected(_Config) ->
    ?assertMatch(
        {error, "--test/-t function selection is unsupported; ltest has no supported function-selector API."},
        r3lfe_prv_ltest:validate_test_option(#{test => ""})
    ),
    ok.

undefined_function_selector_is_ignored(_Config) ->
    ?assertEqual(ok, r3lfe_prv_ltest:validate_test_option(#{test => undefined})),
    ?assertEqual(ok, r3lfe_prv_ltest:validate_test_option(#{})),
    ok.

ltest_minimum_capabilities_are_required(_Config) ->
    ?assertMatch(
        {error, "ltest 0.14.0 or newer is required: the loaded ltest module lacks run/1 or adapt-run-result/1. Upgrade the test dependency."},
        r3lfe_prv_ltest:validate_ltest_capabilities([])
    ),
    ?assertEqual(
        ok,
        r3lfe_prv_ltest:validate_ltest_capabilities([
            {run, 1}, {'adapt-run-result', 1}
        ])
    ),
    ?assertMatch(
        {error, _},
        r3lfe_prv_ltest:validate_ltest_capabilities([{run, 1}])
    ),
    ok.

ltest_selector_capability_is_negotiated(_Config) ->
    Basic = [{run, 1}, {'adapt-run-result', 1}],
    ?assertEqual(ok, r3lfe_prv_ltest:validate_selector_capability(#{}, Basic)),
    ?assertMatch(
        {error, "module/suite selection requires a selector-capable ltest library; published ltest 0.14.0 supports ordinary runs but not selectors."},
        r3lfe_prv_ltest:validate_selector_capability(#{module => ""}, Basic)
    ),
    ?assertEqual(
        ok,
        r3lfe_prv_ltest:validate_selector_capability(
            #{suite => "sample"}, Basic ++ [{'normalize-selectors', 1}]
        )
    ),
    ok.

add_test_paths_adds_test_dir(Config) ->
    TestDir = ?config(test_dir, Config),
    TestSubDir = filename:join(TestDir, "test"),
    ok = filelib:ensure_dir(filename:join(TestSubDir, "dummy")),
    ok = file:write_file(filename:join(TestSubDir, "dummy"), <<>>),
    {ok, AppInfo} = rebar_app_info:new(test_app, "0.1.0", TestDir),
    State1 = rebar_state:project_apps(rebar_state:new(), [AppInfo]),
    ok = r3lfe_prv_ltest:add_test_paths(State1),
    ?assert(lists:member(TestSubDir, code:get_path())),
    ok.

add_test_paths_no_test_dir(Config) ->
    {ok, AppInfo} = rebar_app_info:new(test_app, "0.1.0", ?config(test_dir, Config)),
    State1 = rebar_state:project_apps(rebar_state:new(), [AppInfo]),
    ?assertEqual(ok, r3lfe_prv_ltest:add_test_paths(State1)),
    ok.

add_test_paths_multiple_apps(Config) ->
    TestDir = ?config(test_dir, Config),
    AppDirs = [filename:join(TestDir, Name) || Name <- ["app1", "app2"]],
    TestDirs = [filename:join(AppDir, "test") || AppDir <- AppDirs],
    lists:foreach(
        fun(Dir) ->
            ok = filelib:ensure_dir(filename:join(Dir, "dummy")),
            ok = file:write_file(filename:join(Dir, "dummy"), <<>>)
        end,
        TestDirs
    ),
    Apps = [
        begin
            {ok, App} = rebar_app_info:new(Name, "0.1.0", Dir),
            App
        end
     || {Name, Dir} <- lists:zip([app1, app2], AppDirs)
    ],
    State1 = rebar_state:project_apps(rebar_state:new(), Apps),
    ok = r3lfe_prv_ltest:add_test_paths(State1),
    lists:foreach(fun(Dir) -> ?assert(lists:member(Dir, code:get_path())) end, TestDirs),
    ok.

ltest_format_error_messages(_Config) ->
    ?assert(is_list(r3lfe_prv_ltest:format_error({test_failed, "module_test"}))),
    ?assertEqual("clear reason", r3lfe_prv_ltest:format_error("clear reason")),
    ?assertEqual("clear reason", r3lfe_prv_ltest:format_error(["clear ", "reason"])),
    ?assert(is_list(r3lfe_prv_ltest:format_error(unexpected_result))),
    ok.

get_ltest_provider_from_new_state() ->
    get_ltest_provider(element(2, r3lfe_prv_ltest:init(rebar_state:new()))).

get_ltest_provider(State) ->
    providers:get_provider(ltest, rebar_state:providers(State), lfe).
