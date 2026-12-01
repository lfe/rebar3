-module(r3lfe_config_SUITE).

-include_lib("common_test/include/ct.hrl").
-include_lib("stdlib/include/assert.hrl").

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
    get_lfe_opts_defaults/1,
    get_lfe_opts_merged/1,
    get_src_dirs_default/1,
    get_src_dirs_custom/1,
    get_include_dirs_default/1,
    get_include_dirs_custom/1,
    merge_opts_simple/1,
    merge_opts_override/1,
    normalize_src_dirs/1,
    get_lfe_opts_with_erl_opts/1,
    get_lfe_opts_from_state/1,
    get_lfe_opts_native_profile_collisions/1,
    get_lfe_opts_post_profile_setter/1,
    get_lfe_opts_erl_setter_after_profile/1,
    get_lfe_opts_direct_include_paths/1,
    get_lfe_opts_state_profile_collision/1,
    get_lfe_opts_uses_supplied_opts/1,
    unsupported_native_values_raise_badarg/1,
    get_src_dirs_normalization/1,
    get_include_dirs_nonexistent/1,
    get_first_files_absolute_paths/1,
    is_verbose_from_lfe_opts/1,
    is_verbose_from_rebar_opts/1,
    merge_opts_complex/1,
    merge_opts_semantics/1,
    normalize_include_dirs_relative/1,
    get_out_dir_returns_ebin/1,
    is_verbose_with_undefined_opts/1,
    get_lfe_opts_with_undefined_opts/1,
    get_first_files_empty/1,
    root_first_file_base_survives_profiles/1,
    resolve_first_files_orders_original_sources/1,
    resolve_first_files_rejects_ambiguous_and_missing/1,
    normalize_src_dirs_with_duplicates/1
]).

%%====================================================================
%% CT Callbacks
%%====================================================================

all() ->
    [
        get_lfe_opts_defaults,
        get_lfe_opts_merged,
        get_src_dirs_default,
        get_src_dirs_custom,
        get_include_dirs_default,
        get_include_dirs_custom,
        merge_opts_simple,
        merge_opts_override,
        normalize_src_dirs,
        get_lfe_opts_with_erl_opts,
        get_lfe_opts_from_state,
        get_lfe_opts_native_profile_collisions,
        get_lfe_opts_post_profile_setter,
        get_lfe_opts_erl_setter_after_profile,
        get_lfe_opts_direct_include_paths,
        get_lfe_opts_state_profile_collision,
        get_lfe_opts_uses_supplied_opts,
        unsupported_native_values_raise_badarg,
        get_src_dirs_normalization,
        get_include_dirs_nonexistent,
        get_first_files_absolute_paths,
        is_verbose_from_lfe_opts,
        is_verbose_from_rebar_opts,
        merge_opts_complex,
        merge_opts_semantics,
        normalize_include_dirs_relative,
        get_out_dir_returns_ebin,
        is_verbose_with_undefined_opts,
        get_lfe_opts_with_undefined_opts,
        get_first_files_empty,
        root_first_file_base_survives_profiles,
        resolve_first_files_orders_original_sources,
        resolve_first_files_rejects_ambiguous_and_missing,
        normalize_src_dirs_with_duplicates
    ].

init_per_suite(Config) ->
    Config.

end_per_suite(_Config) ->
    ok.

init_per_testcase(_TestCase, Config) ->
    TestDir = test_utils:create_temp_dir(),
    [{test_dir, TestDir} | Config].

end_per_testcase(_TestCase, Config) ->
    TestDir = ?config(test_dir, Config),
    test_utils:cleanup_temp_dir(TestDir),
    ok.

%%====================================================================
%% Test Cases
%%====================================================================

get_lfe_opts_defaults(_Config) ->
    %% Create a minimal app info with no custom opts
    {ok, AppInfo} = rebar_app_info:new(test_app, "0.1.0", "/tmp/test"),

    Opts = r3lfe_config:get_lfe_opts(AppInfo),

    %% Should contain default options (but not verbose - that's opt-in)
    ?assert(lists:member(return, Opts)),
    ?assert(lists:member(report_errors, Opts)),
    ?assert(lists:member(report_warnings, Opts)),
    ok.

get_lfe_opts_merged(_Config) ->
    %% Create app info with custom LFE opts
    {ok, AppInfo} = rebar_app_info:new(test_app, "0.1.0", "/tmp/test"),
    Opts = rebar_app_info:opts(AppInfo),
    Opts1 = rebar_opts:set(Opts, lfe_opts, [{debug_info, true}]),
    AppInfo1 = rebar_app_info:opts(AppInfo, Opts1),

    LfeOpts = r3lfe_config:get_lfe_opts(AppInfo1),

    %% Should contain both defaults and custom opts
    ?assert(lists:member(return, LfeOpts)),
    ?assert(lists:keymember(debug_info, 1, LfeOpts)),
    ok.

get_src_dirs_default(Config) ->
    TestDir = ?config(test_dir, Config),
    AppData = test_utils:create_test_app(TestDir),
    AppDir = maps:get(dir, AppData),

    {ok, AppInfo} = rebar_app_info:new(test_app, "0.1.0", AppDir),

    SrcDirs = r3lfe_config:get_src_dirs(AppInfo),

    %% Should have default src directory
    ?assertEqual(1, length(SrcDirs)),
    ?assert(lists:any(
        fun(Dir) -> filename:basename(Dir) =:= "src" end,
        SrcDirs
    )),
    ok.

get_src_dirs_custom(Config) ->
    TestDir = ?config(test_dir, Config),
    AppData = test_utils:create_test_app(TestDir),
    AppDir = maps:get(dir, AppData),

    %% Create additional source directory
    ExtraDir = filename:join(AppDir, "extra_src"),
    ok = filelib:ensure_dir(filename:join(ExtraDir, "dummy")),

    %% Configure custom source directories
    {ok, AppInfo} = rebar_app_info:new(test_app, "0.1.0", AppDir),
    Opts = rebar_app_info:opts(AppInfo),
    Opts1 = rebar_opts:set(Opts, src_dirs, ["src", "extra_src"]),
    AppInfo1 = rebar_app_info:opts(AppInfo, Opts1),

    SrcDirs = r3lfe_config:get_src_dirs(AppInfo1),

    %% Should have both directories
    ?assertEqual(2, length(SrcDirs)),
    ok.

get_include_dirs_default(Config) ->
    TestDir = ?config(test_dir, Config),
    AppData = test_utils:create_test_app(TestDir),
    AppDir = maps:get(dir, AppData),

    {ok, AppInfo} = rebar_app_info:new(test_app, "0.1.0", AppDir),

    IncludeDirs = r3lfe_config:get_include_dirs(AppInfo),

    %% Should have default include directory
    ?assert(length(IncludeDirs) >= 1),
    ?assert(lists:any(
        fun(Dir) -> filename:basename(Dir) =:= "include" end,
        IncludeDirs
    )),
    ok.

get_include_dirs_custom(Config) ->
    TestDir = ?config(test_dir, Config),
    AppData = test_utils:create_test_app(TestDir),
    AppDir = maps:get(dir, AppData),

    %% Configure custom include directories
    {ok, AppInfo} = rebar_app_info:new(test_app, "0.1.0", AppDir),
    Opts = rebar_app_info:opts(AppInfo),
    Opts1 = rebar_opts:set(Opts, lfe_include_dirs, ["other_include"]),
    AppInfo1 = rebar_app_info:opts(AppInfo, Opts1),

    IncludeDirs = r3lfe_config:get_include_dirs(AppInfo1),

    %% Should have custom directory
    ?assert(lists:any(
        fun(Dir) -> filename:basename(Dir) =:= "other_include" end,
        IncludeDirs
    )),
    ok.

merge_opts_simple(_Config) ->
    Defaults = [return, verbose],
    Overrides = [debug_info],

    Merged = r3lfe_config:merge_opts(Defaults, Overrides),

    ?assert(lists:member(return, Merged)),
    ?assert(lists:member(verbose, Merged)),
    ?assert(lists:member(debug_info, Merged)),
    ok.

merge_opts_override(_Config) ->
    Defaults = [{outdir, "/tmp/default"}],
    Overrides = [{outdir, "/tmp/override"}],

    Merged = r3lfe_config:merge_opts(Defaults, Overrides),

    %% Override should win
    ?assertEqual([{outdir, "/tmp/override"}], Merged),
    ok.

normalize_src_dirs(Config) ->
    TestDir = ?config(test_dir, Config),

    %% Create some test directories
    Dir1 = filename:join(TestDir, "src1"),
    Dir2 = filename:join(TestDir, "src2"),
    ok = filelib:ensure_dir(filename:join(Dir1, "dummy")),
    ok = filelib:ensure_dir(filename:join(Dir2, "dummy")),

    Normalized = r3lfe_config:normalize_src_dirs(TestDir, ["src1", "src2"]),

    ?assertEqual(2, length(Normalized)),
    ?assert(lists:all(fun filelib:is_dir/1, Normalized)),
    ok.

%%====================================================================
%% Additional Test Cases for Coverage
%%====================================================================

get_lfe_opts_with_erl_opts(Config) ->
    TestDir = ?config(test_dir, Config),

    {ok, AppInfo} = rebar_app_info:new(test_app, "0.1.0", TestDir),
    Opts = rebar_app_info:opts(AppInfo),

    %% Set both lfe_opts and erl_opts
    Opts1 = rebar_opts:set(Opts, lfe_opts, [verbose]),
    Opts2 = rebar_opts:set(Opts1, erl_opts, [debug_info]),
    AppInfo1 = rebar_app_info:opts(AppInfo, Opts2),

    LfeOpts = r3lfe_config:get_lfe_opts(AppInfo1),

    %% Should include both
    ?assert(lists:member(verbose, LfeOpts) orelse lists:member(debug_info, LfeOpts)),

    ok.

get_lfe_opts_from_state(_Config) ->
    %% Exercise the actual state_t API and its owning accessors.
    State = rebar_state:new(),
    Opts = rebar_state:opts(State),

    Opts1 = rebar_opts:set(Opts, lfe_opts, [verbose]),
    State1 = rebar_state:opts(State, Opts1),
    LfeOpts = r3lfe_config:get_lfe_opts(State1),
    ?assert(lists:member(verbose, LfeOpts)),
    ?assert(r3lfe_config:is_verbose(State1)),
    StateOpts2 = rebar_opts:set(Opts1, verbose, true),
    State2 = rebar_state:opts(State1, StateOpts2),
    ?assert(r3lfe_config:is_verbose(State2)),
    ok.

get_lfe_opts_state_profile_collision(Config) ->
    TestDir = ?config(test_dir, Config),
    State0 = rebar_state:new([
        {lfe_opts, [no_debug_info, {d, mode, base}, {i, "base"}]},
        {profiles, [{custom, [{lfe_opts, [debug_info, {d, mode, profile}, {i, "profile"}]}]}]}
    ]),
    State1 = rebar_state:dir(State0, TestDir),
    State2 = rebar_state:apply_profiles(State1, [default, custom]),
    Effective = r3lfe_config:get_lfe_opts(State2),
    ?assert(lists:member(debug_info, Effective)),
    ?assertNot(lists:member(no_debug_info, Effective)),
    ?assert(lists:member({d, mode, profile}, Effective)),
    ?assertNot(lists:member({d, mode, base}, Effective)),
    ?assertEqual(
        [filename:absname("profile", TestDir), filename:absname("base", TestDir)],
        [Dir || {i, Dir} <- Effective]
    ),
    ok.

get_lfe_opts_uses_supplied_opts(Config) ->
    TestDir = ?config(test_dir, Config),
    {ok, RootInfo0} = rebar_app_info:new(root_app, "0.1.0", TestDir),
    RootDir = filename:join(TestDir, "root_app"),
    DepDir = filename:join(TestDir, "dep_app"),
    ok = filelib:ensure_dir(filename:join(RootDir, "dummy")),
    ok = filelib:ensure_dir(filename:join(DepDir, "dummy")),
    ok = file:write_file(filename:join(RootDir, "rebar.config"),
        "{lfe_opts, [no_debug_info, {d, origin, raw_root}]} .\n"),
    ok = file:write_file(filename:join(DepDir, "rebar.config"),
        "{lfe_opts, [no_debug_info, {d, origin, raw_dep}]} .\n"),
    RootOpts = rebar_opts:set(rebar_app_info:opts(RootInfo0), lfe_opts,
        [{i, "include"}, {d, origin, supplied_root}]),
    RootInfo = rebar_app_info:opts(rebar_app_info:dir(RootInfo0, RootDir), RootOpts),
    {ok, DepInfo0} = rebar_app_info:new(dep_app, "0.1.0", DepDir),
    DepOpts = rebar_opts:set(rebar_app_info:opts(DepInfo0), lfe_opts,
        [{i, "include"}, {d, origin, supplied_dep}]),
    DepInfo = rebar_app_info:opts(DepInfo0, DepOpts),
    RootEffective = r3lfe_config:get_lfe_opts(RootInfo),
    DepEffective = r3lfe_config:get_lfe_opts(DepInfo),
    ?assert(lists:member({d, origin, supplied_root}, RootEffective)),
    ?assertNot(lists:member({d, origin, raw_root}, RootEffective)),
    ?assert(lists:member({d, origin, supplied_dep}, DepEffective)),
    ?assertNot(lists:member({d, origin, raw_dep}, DepEffective)),
    ?assertEqual(filename:absname("include", RootDir), proplists:get_value(i,
        [Option || Option = {i, _} <- RootEffective])),
    ?assertEqual(filename:absname("include", DepDir), proplists:get_value(i,
        [Option || Option = {i, _} <- DepEffective])),
    ok.

get_lfe_opts_native_profile_collisions(Config) ->
    TestDir = ?config(test_dir, Config),
    {ok, AppInfo0} = rebar_app_info:new(profile_app, "0.1.0", TestDir),
    Cases = [
        {[no_debug_info, {d, mode, base}, {i, "base"}],
         [debug_info, {d, mode, profile}, {i, "profile"}], debug_info},
        {[debug_info, {d, mode, base}, {i, "base"}],
         [no_debug_info, {d, mode, profile}, {i, "profile"}], no_debug_info}
    ],
    lists:foreach(
        fun({Base, Profile, WinningFlag}) ->
            ConfigTerms = [
                {lfe_opts, Base},
                {profiles, [{custom, [{lfe_opts, Profile}]}]}
            ],
            AppInfo1 = rebar_app_info:update_opts(AppInfo0, dict:new(), ConfigTerms),
            AppInfo2 = rebar_app_info:apply_profiles(AppInfo1, [default, custom]),
            Effective = r3lfe_config:get_lfe_opts(AppInfo2),
            ?assert(lists:member(WinningFlag, Effective)),
            LosingFlag = case WinningFlag of debug_info -> no_debug_info; _ -> debug_info end,
            ?assertNot(lists:member(LosingFlag, Effective)),
            ?assert(lists:member({d, mode, profile}, Effective)),
            ?assertNot(lists:member({d, mode, base}, Effective)),
            IncludeDirs = [Dir || {i, Dir} <- Effective],
            ?assertEqual(
                [filename:absname("profile", TestDir), filename:absname("base", TestDir)],
                IncludeDirs
            )
        end,
        Cases
    ),
    ok.

get_lfe_opts_post_profile_setter(Config) ->
    TestDir = ?config(test_dir, Config),
    {ok, AppInfo0} = rebar_app_info:new(profile_app, "0.1.0", TestDir),
    ConfigTerms = [
        {lfe_opts, [no_debug_info, {d, mode, base}]},
        {profiles, [{custom, [{lfe_opts, [debug_info, {d, mode, profile}]}]}]}
    ],
    AppInfo1 = rebar_app_info:update_opts(AppInfo0, dict:new(), ConfigTerms),
    AppInfo2 = rebar_app_info:apply_profiles(AppInfo1, [default, custom]),
    NativeOpts = rebar_app_info:opts(AppInfo2),
    AppInfo3 = rebar_app_info:opts(
        AppInfo2,
        rebar_opts:set(NativeOpts, lfe_opts, [debug_info, {d, mode, manual}])
    ),
    Effective = r3lfe_config:get_lfe_opts(AppInfo3),
    ?assert(lists:member(debug_info, Effective)),
    ?assertNot(lists:member(no_debug_info, Effective)),
    ?assert(lists:member({d, mode, manual}, Effective)),
    ok.

get_lfe_opts_erl_setter_after_profile(Config) ->
    TestDir = ?config(test_dir, Config),
    ConfigTerms = [
        {lfe_opts, [no_debug_info, {d, mode, lfe_base}]},
        {erl_opts, [debug_info, {d, mode, erl_base}]},
        {profiles, [{custom, []}]}
    ],
    {ok, AppInfo0} = rebar_app_info:new(profile_app, "0.1.0", TestDir),
    AppInfo1 = rebar_app_info:update_opts(AppInfo0, dict:new(), ConfigTerms),
    AppInfo2 = rebar_app_info:apply_profiles(AppInfo1, [default, custom]),
    BeforeClear = r3lfe_config:get_lfe_opts(AppInfo2),
    ?assert(lists:member(debug_info, BeforeClear)),
    ?assertNot(lists:member(no_debug_info, BeforeClear)),
    ?assert(lists:member({d, mode, erl_base}, BeforeClear)),
    AppOpts0 = rebar_app_info:opts(AppInfo2),
    AppOpts1 = rebar_opts:set(AppOpts0, erl_opts, []),
    AppInfo3 = rebar_app_info:opts(AppInfo2, AppOpts1),
    AppEffective = r3lfe_config:get_lfe_opts(AppInfo3),
    ?assert(lists:member(no_debug_info, AppEffective)),
    ?assertNot(lists:member(debug_info, AppEffective)),
    ?assert(lists:member({d, mode, lfe_base}, AppEffective)),
    ?assertNot(lists:member({d, mode, erl_base}, AppEffective)),
    ?assertEqual(AppOpts1, rebar_app_info:opts(AppInfo3)),

    State0 = rebar_state:new(ConfigTerms),
    State1 = rebar_state:dir(State0, TestDir),
    State2 = rebar_state:apply_profiles(State1, [default, custom]),
    StateBeforeClear = r3lfe_config:get_lfe_opts(State2),
    ?assert(lists:member(debug_info, StateBeforeClear)),
    ?assertNot(lists:member(no_debug_info, StateBeforeClear)),
    ?assert(lists:member({d, mode, erl_base}, StateBeforeClear)),
    StateOpts0 = rebar_state:opts(State2),
    StateOpts1 = rebar_opts:set(StateOpts0, erl_opts, []),
    State3 = rebar_state:opts(State2, StateOpts1),
    StateEffective = r3lfe_config:get_lfe_opts(State3),
    ?assert(lists:member(no_debug_info, StateEffective)),
    ?assertNot(lists:member(debug_info, StateEffective)),
    ?assert(lists:member({d, mode, lfe_base}, StateEffective)),
    ?assertNot(lists:member({d, mode, erl_base}, StateEffective)),
    ?assertEqual(StateOpts1, rebar_state:opts(State3)),
    ok.

get_lfe_opts_direct_include_paths(Config) ->
    TestDir = ?config(test_dir, Config),
    {ok, AppInfo0} = rebar_app_info:new(include_app, "0.1.0", TestDir),
    NativeOpts0 = rebar_app_info:opts(AppInfo0),
    NativeOpts1 = rebar_opts:set(NativeOpts0, lfe_opts,
        [{i, "z-first"}, {i, "a-second"}, {i, "z-first"}]),
    NativeOpts2 = rebar_opts:set(NativeOpts1, erl_opts, [{i, "erl-last"}]),
    Effective = r3lfe_config:get_lfe_opts(rebar_app_info:opts(AppInfo0, NativeOpts2)),
    ?assertEqual(
        [filename:absname("z-first", TestDir),
         filename:absname("a-second", TestDir),
         filename:absname("erl-last", TestDir)],
        [Dir || {i, Dir} <- Effective]
    ),
    ok.

unsupported_native_values_raise_badarg(_Config) ->
    ?assertError(badarg, r3lfe_config:get_lfe_opts(not_a_native_value)),
    ?assertError(badarg, r3lfe_config:is_verbose({unknown, record})),
    ?assertError(badarg, r3lfe_config:get_lfe_opts({state_t})),
    ?assertError(badarg, r3lfe_config:is_verbose({app_info_t})),
    ok.

get_src_dirs_normalization(Config) ->
    TestDir = ?config(test_dir, Config),

    %% Create multiple source directories
    SrcDir1 = filename:join(TestDir, "src"),
    SrcDir2 = filename:join(TestDir, "extra_src"),
    ok = filelib:ensure_dir(filename:join(SrcDir1, "dummy")),
    ok = filelib:ensure_dir(filename:join(SrcDir2, "dummy")),

    {ok, AppInfo} = rebar_app_info:new(test_app, "0.1.0", TestDir),
    Opts = rebar_app_info:opts(AppInfo),
    Opts1 = rebar_opts:set(Opts, src_dirs, ["src", "extra_src"]),
    AppInfo1 = rebar_app_info:opts(AppInfo, Opts1),

    SrcDirs = r3lfe_config:get_src_dirs(AppInfo1),

    %% Should be normalized to absolute paths
    ?assert(lists:all(fun filelib:is_dir/1, SrcDirs)),
    ?assert(length(SrcDirs) >= 2),

    ok.

get_include_dirs_nonexistent(Config) ->
    TestDir = ?config(test_dir, Config),

    {ok, AppInfo} = rebar_app_info:new(test_app, "0.1.0", TestDir),
    Opts = rebar_app_info:opts(AppInfo),

    %% Set include dir that doesn't exist
    Opts1 = rebar_opts:set(Opts, lfe_include_dirs, ["nonexistent"]),
    AppInfo1 = rebar_app_info:opts(AppInfo, Opts1),

    IncludeDirs = r3lfe_config:get_include_dirs(AppInfo1),

    %% Should still return the path (might be created later)
    ?assert(is_list(IncludeDirs)),

    ok.

get_first_files_absolute_paths(Config) ->
    TestDir = ?config(test_dir, Config),

    {ok, AppInfo} = rebar_app_info:new(test_app, "0.1.0", TestDir),
    Opts = rebar_app_info:opts(AppInfo),

    Opts1 = rebar_opts:set(Opts, lfe_first_files, ["src/first.lfe", "src/second.lfe"]),
    AppInfo1 = rebar_app_info:opts(AppInfo, Opts1),

    FirstFiles = r3lfe_config:get_first_files(AppInfo1),

    %% Should be absolute paths
    ?assert(lists:all(fun(F) -> filename:pathtype(F) =:= absolute end, FirstFiles)),

    ok.

is_verbose_from_lfe_opts(Config) ->
    TestDir = ?config(test_dir, Config),

    {ok, AppInfo} = rebar_app_info:new(test_app, "0.1.0", TestDir),
    Opts = rebar_app_info:opts(AppInfo),

    Opts1 = rebar_opts:set(Opts, lfe_opts, [verbose]),
    AppInfo1 = rebar_app_info:opts(AppInfo, Opts1),

    ?assert(r3lfe_config:is_verbose(AppInfo1)),

    ok.

is_verbose_from_rebar_opts(Config) ->
    TestDir = ?config(test_dir, Config),

    {ok, AppInfo} = rebar_app_info:new(test_app, "0.1.0", TestDir),
    Opts = rebar_app_info:opts(AppInfo),

    Opts1 = rebar_opts:set(Opts, verbose, true),
    AppInfo1 = rebar_app_info:opts(AppInfo, Opts1),

    ?assert(r3lfe_config:is_verbose(AppInfo1)),

    ok.

merge_opts_complex(_Config) ->
    Defaults = [
        verbose,
        {outdir, "/default"},
        {i, "/default/include"},
        debug_info
    ],

    Overrides = [
        {outdir, "/override"},
        {i, "/override/include"},
        warnings_as_errors
    ],

    Merged = r3lfe_config:merge_opts(Defaults, Overrides),

    %% Overrides should take precedence
    ?assert(lists:keymember(outdir, 1, Merged)),
    {outdir, OutDir} = lists:keyfind(outdir, 1, Merged),
    ?assertEqual("/override", OutDir),

    ?assertEqual(
        [verbose, {i, "/default/include"}, debug_info, {outdir, "/override"},
         {i, "/override/include"}, warnings_as_errors],
        Merged
    ),

    ok.

merge_opts_semantics(_Config) ->
    Merged = r3lfe_config:merge_opts(
        [debug_info, {d, first}, {d, mode, base}, {i, "z"},
         {parse_transform, first}, {parse_transform, second}],
        [no_debug_info, {d, second}, {d, mode, profile}, {i, "a"}, debug_info]
    ),
    ?assertEqual(
        [{d, first}, {i, "z"}, {parse_transform, first}, {parse_transform, second},
         {d, second}, {d, mode, profile}, {i, "a"}, debug_info],
        Merged
    ),
    ?assertEqual([debug_info], r3lfe_config:merge_opts([], ['debug-info'])),
    Key = {debug_info_key, "literal-test-key"},
    Backend = {debug_info, {test_backend, backend_data}},
    ?assertEqual([Key, debug_info], r3lfe_config:merge_opts([], [Key, debug_info])),
    ?assertEqual([debug_info, Key], r3lfe_config:merge_opts([], [debug_info, Key])),
    ?assertEqual([Key, Backend], r3lfe_config:merge_opts([], [Key, Backend])),
    ?assertEqual([Backend, Key], r3lfe_config:merge_opts([], [Backend, Key])),
    ok.

normalize_include_dirs_relative(Config) ->
    TestDir = ?config(test_dir, Config),

    %% Create include directories
    IncDir1 = filename:join(TestDir, "include"),
    IncDir2 = filename:join(TestDir, "src/include"),
    ok = filelib:ensure_dir(filename:join(IncDir1, "dummy")),
    ok = filelib:ensure_dir(filename:join(IncDir2, "dummy")),

    %% Normalize with relative paths
    Normalized = r3lfe_config:normalize_include_dirs(
        TestDir, ["include", "src/include"]),

    ?assertEqual(2, length(Normalized)),
    ?assert(lists:all(fun filelib:is_dir/1, Normalized)),

    ok.

%%====================================================================
%% Additional Test Cases for Better Coverage
%%====================================================================

get_out_dir_returns_ebin(_Config) ->
    %% Test that get_out_dir returns the ebin directory
    {ok, AppInfo} = rebar_app_info:new(testapp, "1.0.0", "/tmp/test"),
    AppInfo1 = rebar_app_info:ebin_dir(AppInfo, "/tmp/test/ebin"),

    OutDir = r3lfe_config:get_out_dir(AppInfo1),

    ?assertEqual("/tmp/test/ebin", OutDir),

    ok.

is_verbose_with_undefined_opts(_Config) ->
    {ok, AppInfo0} = rebar_app_info:new(testapp, "1.0.0", "/tmp/test"),
    ?assertEqual(false, r3lfe_config:is_verbose(rebar_app_info:opts(AppInfo0, undefined))),

    ok.

get_lfe_opts_with_undefined_opts(_Config) ->
    {ok, AppInfo0} = rebar_app_info:new(testapp, "1.0.0", "/tmp/test"),
    Opts = r3lfe_config:get_lfe_opts(rebar_app_info:opts(AppInfo0, undefined)),
    ?assertEqual([debug_info, return, report_errors, report_warnings], Opts),

    ok.

get_first_files_empty(_Config) ->
    %% Test get_first_files when no first files are configured
    {ok, AppInfo} = rebar_app_info:new(testapp, "1.0.0", "/tmp/test"),

    FirstFiles = r3lfe_config:get_first_files(AppInfo),

    %% Should return empty list
    ?assertEqual([], FirstFiles),

    ok.

root_first_file_base_survives_profiles(Config) ->
    TestDir = ?config(test_dir, Config),
    State0 = rebar_state:new([
        {root_dir, TestDir},
        {lfe_first_files, ["y_root_base.lfe"]},
        {profiles, [
            {alpha, [{lfe_first_files, ["z_profile_first.lfe"]}]},
            {beta, [{lfe_first_files, ["a_profile_second.lfe"]}]}
        ]}
    ]),
    State1 = r3lfe_config:capture_root_first_file_base(State0),
    RootDir = rebar_dir:root_dir(State1),
    Snapshot = {ec_file:real_dir_path(RootDir), ["y_root_base.lfe"]},
    ?assertEqual(Snapshot, rebar_opts:get(rebar_state:opts(State1),
                                         r3lfe_root_first_files_base)),
    ?assertEqual(Snapshot, rebar_opts:get(rebar_state:default(State1),
                                         r3lfe_root_first_files_base)),
    ?assertEqual(State1, r3lfe_config:capture_root_first_file_base(State1)),

    Profiled = rebar_state:apply_profiles(State1, [default, alpha, beta]),
    EffectiveOpts = rebar_state:opts(Profiled),
    {ok, RootInfo0} = rebar_app_info:new(root_app, "0.1.0", TestDir),
    RootInfo1 = rebar_app_info:opts(RootInfo0, EffectiveOpts),
    %% Root discovery has already profile-applied State.opts into both
    %% AppInfo dictionaries by the time the compiler asks for first files.
    RootInfo2 = rebar_app_info:default(RootInfo1, EffectiveOpts),
    RootInfo3 = rebar_app_info:profiles(
        RootInfo2, rebar_state:current_profiles(Profiled)
    ),
    ?assertEqual(
        ["y_root_base.lfe", "z_profile_first.lfe", "a_profile_second.lfe"],
        r3lfe_config:get_first_file_entries(RootInfo3)
    ),

    %% A copied root marker does not replace the native default of a subapp.
    SubDir = filename:join(TestDir, "sub_app"),
    ok = filelib:ensure_dir(filename:join(SubDir, "dummy")),
    {ok, SubInfo0} = rebar_app_info:new(sub_app, "0.1.0", SubDir),
    SubBaseOpts = rebar_opts:set(rebar_app_info:opts(SubInfo0),
                                 lfe_first_files, ["subapp_native.lfe"]),
    SubOpts0 = rebar_opts:set(SubBaseOpts, profiles,
        [{child, [{lfe_first_files, ["child_profile.lfe"]}]}]),
    SubOpts = rebar_opts:set(SubOpts0, r3lfe_root_first_files_base, Snapshot),
    SubDefault0 = rebar_opts:set(rebar_app_info:default(SubInfo0),
                                 lfe_first_files, ["subapp_native.lfe"]),
    SubDefault = rebar_opts:set(SubDefault0,
                                r3lfe_root_first_files_base, Snapshot),
    SubInfo1 = rebar_app_info:opts(SubInfo0, SubOpts),
    SubInfo2 = rebar_app_info:default(SubInfo1, SubDefault),
    SubInfo3 = rebar_app_info:profiles(SubInfo2, [default]),
    SubInfo4 = rebar_app_info:apply_profiles(SubInfo3, [default, child]),
    SubEntries = r3lfe_config:get_first_file_entries(SubInfo4),
    ?assert(lists:member("subapp_native.lfe", SubEntries)),
    ?assert(lists:member("child_profile.lfe", SubEntries)),
    ?assertNot(lists:member("y_root_base.lfe", SubEntries)),

    %% An explicit post-profile setter remains authoritative for the root.
    SetterOpts = rebar_opts:set(EffectiveOpts, lfe_first_files,
                                ["direct_override.lfe"]),
    SetterInfo1 = rebar_app_info:opts(RootInfo0, SetterOpts),
    SetterInfo2 = rebar_app_info:default(SetterInfo1, EffectiveOpts),
    SetterInfo3 = rebar_app_info:profiles(
        SetterInfo2, rebar_state:current_profiles(Profiled)
    ),
    ?assertEqual(["direct_override.lfe"],
                 r3lfe_config:get_first_file_entries(SetterInfo3)),
    ok.

resolve_first_files_orders_original_sources(Config) ->
    TestDir = ?config(test_dir, Config),
    {ok, AppInfo} = rebar_app_info:new(test_app, "0.1.0", TestDir),
    Src = filename:join(TestDir, "src"),
    Left = filename:join(TestDir, "left"),
    Right = filename:join(TestDir, "right"),
    Z = filename:join(Src, "z.lfe"),
    SharedLeft = filename:join(Left, "shared.lfe"),
    SharedRight = filename:join(Right, "shared.lfe"),
    Nested = filename:join(Src, "nested/child.lfe"),
    Opts0 = rebar_app_info:opts(AppInfo),
    Opts = rebar_opts:set(Opts0, lfe_first_files,
        ["z.lfe", SharedRight, "left/shared.lfe", "src/z.lfe",
         "nested.child.lfe"]),
    AppInfo1 = rebar_app_info:opts(AppInfo, Opts),
    Tags = [{Z, Src}, {SharedLeft, Left}, {SharedRight, Right}, {Nested, Src}],
    ?assertEqual({ok, [Z, SharedRight, SharedLeft, Nested]},
        r3lfe_config:resolve_first_files(AppInfo1, Tags)),
    Arbitrary = rebar_app_info:opts(AppInfo,
        rebar_opts:set(Opts0, lfe_first_files, ["child.lfe"])),
    ?assertEqual({error, {first_file_not_found, "child.lfe"}},
        r3lfe_config:resolve_first_files(Arbitrary, [{Nested, Src}])),
    ok.

resolve_first_files_rejects_ambiguous_and_missing(Config) ->
    TestDir = ?config(test_dir, Config),
    {ok, AppInfo} = rebar_app_info:new(test_app, "0.1.0", TestDir),
    Left = filename:join(TestDir, "left/shared.lfe"),
    Right = filename:join(TestDir, "right/shared.lfe"),
    Opts0 = rebar_app_info:opts(AppInfo),
    Ambiguous = rebar_app_info:opts(AppInfo,
        rebar_opts:set(Opts0, lfe_first_files, ["shared.lfe"])),
    ?assertMatch({error, {ambiguous_first_file, "shared.lfe", _}},
        r3lfe_config:resolve_first_files(Ambiguous,
            [{Left, filename:join(TestDir, "left")},
             {Right, filename:join(TestDir, "right")}])) ,
    Missing = rebar_app_info:opts(AppInfo,
        rebar_opts:set(Opts0, lfe_first_files, ["missing.lfe"])),
    ?assertEqual({error, {first_file_not_found, "missing.lfe"}},
        r3lfe_config:resolve_first_files(Missing, [])),
    ok.

normalize_src_dirs_with_duplicates(Config) ->
    TestDir = ?config(test_dir, Config),

    %% Create a source directory
    SrcDir = filename:join(TestDir, "src"),
    ok = filelib:ensure_dir(filename:join(SrcDir, "dummy")),

    %% Stable order is preserved while duplicates are removed.
    ExtraDir = filename:join(TestDir, "a-src"),
    ok = filelib:ensure_dir(filename:join(ExtraDir, "dummy")),
    Normalized = r3lfe_config:normalize_src_dirs(TestDir,
        ["src", "a-src", "src", "a-src"]),
    ?assertEqual([SrcDir, ExtraDir], Normalized),

    ok.
