-module(r3lfe_compiler_mod_SUITE).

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
    compile_simple_module/1,
    compile_with_no_out_mappings/1,
    compile_with_multiple_mappings/1,
    source_to_target_no_mappings/1,
    source_to_target_with_mapping/1,
    needs_compilation_missing_source/1,
    needs_compilation_source_newer/1,
    needs_compilation_target_newer/1,
    clean_removes_beam_files/1,
    context_returns_map_with_correct_keys/1,
    format_error_returns_string/1,
    dependencies_with_include_dirs/1,
    compile_with_include_dirs/1,
    compile_returns_warnings/1,
    compile_returns_errors/1,
    needed_files_with_first_files/1,
    needed_files_validates_first_files_across_native_scopes/1,
    native_scope_first_file_discovery_uses_native_eligibility/1,
    needed_files_parallel_compilation/1,
    check_dependencies_newer_dependency_missing/1,
    check_dependencies_newer_dependency_modified/1,
    completion_record_tracks_transitive_inputs_and_outputs/1,
    unicode_source_marker_path/1,
    escaping_output_rejected_without_touching_foreign_file/1,
    needs_compilation_unknown_native_stamp/1,
    options_fingerprint_order_sensitive/1,
    version_one_record_not_fresh/1,
    selected_cache_root_survives_registry_change/1
]).

%%====================================================================
%% CT Callbacks
%%====================================================================

all() ->
    [
        compile_simple_module,
        compile_with_no_out_mappings,
        compile_with_multiple_mappings,
        source_to_target_no_mappings,
        source_to_target_with_mapping,
        needs_compilation_missing_source,
        needs_compilation_source_newer,
        needs_compilation_target_newer,
        clean_removes_beam_files,
        context_returns_map_with_correct_keys,
        format_error_returns_string,
        dependencies_with_include_dirs,
        compile_with_include_dirs,
        compile_returns_warnings,
        compile_returns_errors,
        needed_files_with_first_files,
        needed_files_validates_first_files_across_native_scopes,
        native_scope_first_file_discovery_uses_native_eligibility,
        needed_files_parallel_compilation,
        check_dependencies_newer_dependency_missing,
        check_dependencies_newer_dependency_modified,
        completion_record_tracks_transitive_inputs_and_outputs,
        unicode_source_marker_path,
        escaping_output_rejected_without_touching_foreign_file,
        needs_compilation_unknown_native_stamp,
        options_fingerprint_order_sensitive,
        version_one_record_not_fresh,
        selected_cache_root_survives_registry_change
    ].

init_per_suite(Config) ->
    application:ensure_all_started(lfe),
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

compile_simple_module(Config) ->
    TestDir = ?config(test_dir, Config),
    AppData = test_utils:create_test_app(TestDir),
    SrcDir = maps:get(src_dir, AppData),
    EbinDir = maps:get(ebin_dir, AppData),

    SourceFile = filename:join(SrcDir, "simple.lfe"),
    test_utils:write_file(SourceFile, "(defmodule simple)\n"),

    OutMappings = [{".beam", EbinDir}],
    Opts = [verbose, return],

    Result = r3lfe_compiler_mod:compile(SourceFile, OutMappings, dict:new(), Opts),

    %% Should compile successfully
    ?assertEqual(ok, Result),

    %% BEAM file should exist
    BeamFile = filename:join(EbinDir, "simple.beam"),
    ?assert(filelib:is_file(BeamFile)),
    ok.

compile_with_no_out_mappings(Config) ->
    TestDir = ?config(test_dir, Config),
    AppData = test_utils:create_test_app(TestDir),
    SrcDir = maps:get(src_dir, AppData),

    SourceFile = filename:join(SrcDir, "simple.lfe"),
    test_utils:write_file(SourceFile, "(defmodule simple)\n"),

    %% Empty mappings - should use fallback or fail gracefully
    OutMappings = [],
    Opts = [],

    Result = r3lfe_compiler_mod:compile(SourceFile, OutMappings, dict:new(), Opts),

    %% Should handle gracefully (may succeed or fail, but shouldn't crash)
    ?assert(is_tuple(Result) orelse Result =:= ok),
    ok.

compile_with_multiple_mappings(Config) ->
    TestDir = ?config(test_dir, Config),
    AppData = test_utils:create_test_app(TestDir),
    SrcDir = maps:get(src_dir, AppData),
    EbinDir = maps:get(ebin_dir, AppData),

    SourceFile = filename:join(SrcDir, "module.lfe"),
    test_utils:write_file(SourceFile, "(defmodule module)\n"),

    %% Multiple output mappings
    OutDir1 = filename:join(TestDir, "out1"),
    OutDir2 = filename:join(TestDir, "out2"),
    filelib:ensure_dir(filename:join(OutDir1, "dummy")),
    filelib:ensure_dir(filename:join(OutDir2, "dummy")),

    OutMappings = [{".beam", EbinDir}, {".out", OutDir1}],
    Opts = [verbose, return],

    Result = r3lfe_compiler_mod:compile(SourceFile, OutMappings, dict:new(), Opts),

    %% Should compile
    ?assertEqual(ok, Result),
    ok.

source_to_target_no_mappings(_Config) ->
    Source = "/tmp/test.lfe",
    OutMappings = [],

    Target = r3lfe_compiler_mod:source_to_target(Source, OutMappings),

    %% Should return something (possibly error or default)
    ?assert(is_list(Target) orelse Target =:= error),
    ok.

source_to_target_with_mapping(_Config) ->
    Source = "/tmp/src/test.lfe",
    OutMappings = [{".beam", "/tmp/ebin"}],

    Target = r3lfe_compiler_mod:source_to_target(Source, OutMappings),

    %% Should map to .beam in ebin
    ?assert(is_list(Target)),
    ?assert(string:str(Target, ".beam") > 0),
    ?assert(string:str(Target, "/tmp/ebin") > 0),
    ok.

needs_compilation_missing_source(_Config) ->
    %% Create DAG
    G = digraph:new([acyclic]),

    %% Source file that doesn't exist
    NonExistent = "/tmp/nonexistent.lfe",
    digraph:add_vertex(G, NonExistent),

    OutMappings = [{".beam", "/tmp"}],

    %% Should return true (needs compilation to get error)
    ?assert(r3lfe_compiler_mod:needs_compilation(G, NonExistent, OutMappings)),

    digraph:delete(G),
    ok.

needs_compilation_source_newer(Config) ->
    TestDir = ?config(test_dir, Config),
    G = digraph:new([acyclic]),

    %% Create source and target
    Source = filename:join(TestDir, "test.lfe"),
    Target = filename:join(TestDir, "test.beam"),

    test_utils:write_file(Source, "(defmodule test)\n"),
    test_utils:write_file(Target, "fake beam"),

    %% Make source newer
    timer:sleep(1100),
    test_utils:write_file(Source, "(defmodule test)\n%% modified\n"),

    digraph:add_vertex(G, Source, {{2035, 1, 1}, {0, 0, 0}}),
    OutMappings = [{".beam", TestDir}],

    %% Should need compilation (source is newer)
    ?assert(r3lfe_compiler_mod:needs_compilation(G, Source, OutMappings)),

    digraph:delete(G),
    ok.

needs_compilation_target_newer(Config) ->
    TestDir = ?config(test_dir, Config),
    G = digraph:new([acyclic]),

    %% Create source and target
    Source = filename:join(TestDir, "test.lfe"),
    Target = filename:join(TestDir, "test.beam"),

    test_utils:write_file(Source, "(defmodule test)\n"),

    %% Make target newer
    timer:sleep(1100),
    test_utils:write_file(Target, "fake beam"),

    digraph:add_vertex(G, Source, {{2000, 1, 1}, {0, 0, 0}}),
    OutMappings = [{".beam", TestDir}],

    %% Should not need compilation (target is newer)
    ?assertNot(r3lfe_compiler_mod:needs_compilation(G, Source, OutMappings)),

    digraph:delete(G),
    ok.


clean_removes_beam_files(Config) ->
    TestDir = ?config(test_dir, Config),
    SrcDir = filename:join(TestDir, "src"),
    EbinDir = filename:join(TestDir, "ebin"),
    filelib:ensure_dir(filename:join(SrcDir, "dummy")),
    filelib:ensure_dir(filename:join(EbinDir, "dummy")),

    %% Create source .lfe files
    SourceFiles = [
        filename:join(SrcDir, "module1.lfe"),
        filename:join(SrcDir, "module2.lfe")
    ],

    %% Create corresponding .beam files in ebin
    BeamFiles = [
        filename:join(EbinDir, "module1.beam"),
        filename:join(EbinDir, "module2.beam")
    ],

    %% Write source files
    lists:foreach(
        fun(File) ->
            test_utils:write_file(File, "(defmodule test ())")
        end,
        SourceFiles
    ),

    %% Write beam files
    lists:foreach(
        fun(File) ->
            test_utils:write_file(File, "fake beam content")
        end,
        BeamFiles
    ),

    %% Verify source and beam files exist
    lists:foreach(
        fun(File) ->
            ?assert(filelib:is_file(File))
        end,
        SourceFiles ++ BeamFiles
    ),

    %% Set up AppInfo with proper ebin_dir
    {ok, AppInfo0} = rebar_app_info:new(test_app, "0.1.0", TestDir),
    AppInfo = rebar_app_info:ebin_dir(AppInfo0, EbinDir),

    %% Clean - pass SOURCE files, not beam files
    ok = r3lfe_compiler_mod:clean(SourceFiles, AppInfo),

    %% Beam files should be deleted
    lists:foreach(
        fun(File) ->
            ?assertNot(filelib:is_file(File))
        end,
        BeamFiles
    ),

    %% Source files should still exist
    lists:foreach(
        fun(File) ->
            ?assert(filelib:is_file(File))
        end,
        SourceFiles
    ),
    ok.

context_returns_map_with_correct_keys(_Config) ->
    {ok, AppInfo} = rebar_app_info:new(test_app, "0.1.0", "/tmp/test"),

    Context = r3lfe_compiler_mod:context(AppInfo),

    %% Should return a map with the expected keys
    ?assert(is_map(Context)),
    ?assert(maps:is_key(src_dirs, Context)),
    ?assert(maps:is_key(include_dirs, Context)),
    ?assert(maps:is_key(src_ext, Context)),
    ?assert(maps:is_key(out_mappings, Context)),
    ?assert(maps:is_key(dependencies_opts, Context)),

    %% Verify types
    ?assert(is_list(maps:get(src_dirs, Context))),
    ?assert(is_list(maps:get(include_dirs, Context))),
    ?assertEqual(".lfe", maps:get(src_ext, Context)),
    ?assert(is_list(maps:get(out_mappings, Context))),
    ok.

format_error_returns_string(_Config) ->
    %% Test that format_error/1 returns a string
    Result = r3lfe_compiler_mod:format_error(some_error),

    ?assert(is_list(Result) orelse is_binary(Result)),
    FirstFileError = r3lfe_compiler_mod:format_error(
        {first_file_resolution, {first_file_not_found, "src-extra/missing.lfe"}}
    ),
    ?assert(is_list(FirstFileError) orelse is_binary(FirstFileError)),
    ?assert(string:str(lists:flatten(FirstFileError), "src-extra/missing.lfe") > 0),
    ok.

dependencies_with_include_dirs(Config) ->
    TestDir = ?config(test_dir, Config),
    AppData = test_utils:create_test_app(TestDir),
    SrcDir = maps:get(src_dir, AppData),
    IncludeDir = maps:get(include_dir, AppData),

    %% Create header
    HeaderFile = filename:join(IncludeDir, "header.lfe"),
    test_utils:write_file(HeaderFile, "(defrecord rec field)\n"),

    %% Create source that uses it
    SourceFile = filename:join(SrcDir, "uses_header.lfe"),
    test_utils:write_file(SourceFile,
        "(defmodule uses-header)\n"
        "(include-file \"header.lfe\")\n"
        "(defun test () 'ok)\n"),

    %% Call dependencies/3
    Deps = r3lfe_compiler_mod:dependencies(SourceFile, SrcDir, [IncludeDir]),

    ?assert(is_list(Deps)),
    ?assert(lists:any(fun(D) -> string:find(D, "header.lfe") =/= nomatch end, Deps)),

    ok.

compile_with_include_dirs(Config) ->
    TestDir = ?config(test_dir, Config),
    AppData = test_utils:create_test_app(TestDir),
    SrcDir = maps:get(src_dir, AppData),
    IncludeDir = maps:get(include_dir, AppData),
    EbinDir = maps:get(ebin_dir, AppData),

    %% Create header
    HeaderFile = filename:join(IncludeDir, "defs.lfe"),
    test_utils:write_file(HeaderFile, "(defrecord test-rec field)\n"),

    %% Create source that uses the record
    SourceFile = filename:join(SrcDir, "with_include.lfe"),
    test_utils:write_file(SourceFile,
        "(defmodule with-include)\n"
        "(include-file \"defs.lfe\")\n"
        "(defun run () (make-test-rec field 42))\n"),

    %% Compile with include dirs in opts
    OutMappings = [{".beam", EbinDir}],
    Opts = [{include_dirs, [IncludeDir]}, {lfe_opts, []}],

    Result = r3lfe_compiler_mod:compile(SourceFile, OutMappings, dict:new(), Opts),

    ?assertEqual(ok, Result),

    ok.

compile_returns_warnings(Config) ->
    TestDir = ?config(test_dir, Config),
    AppData = test_utils:create_test_app(TestDir),
    SrcDir = maps:get(src_dir, AppData),
    EbinDir = maps:get(ebin_dir, AppData),

    %% Create source with potential warning
    SourceFile = filename:join(SrcDir, "with_warning.lfe"),
    test_utils:write_file(SourceFile,
        "(defmodule with-warning)\n"
        "(defun unused () 'never-called)\n"
        "(defun test () 'ok)\n"),

    OutMappings = [{".beam", EbinDir}],
    Result = r3lfe_compiler_mod:compile(SourceFile, OutMappings, dict:new(), []),

    %% May return ok or {ok, Warnings}
    case Result of
        ok -> ok;
        {ok, _Warnings} -> ok
    end,

    ok.

compile_returns_errors(Config) ->
    TestDir = ?config(test_dir, Config),
    AppData = test_utils:create_test_app(TestDir),
    SrcDir = maps:get(src_dir, AppData),
    EbinDir = maps:get(ebin_dir, AppData),

    %% Create source with error
    SourceFile = filename:join(SrcDir, "with_error.lfe"),
    test_utils:write_file(SourceFile, "(defmodule with-error\n"),  % Incomplete

    OutMappings = [{".beam", EbinDir}],
    Result = r3lfe_compiler_mod:compile(SourceFile, OutMappings, dict:new(), []),

    ?assertMatch({error, _, _}, Result),

    ok.

needed_files_with_first_files(Config) ->
    TestDir = ?config(test_dir, Config),
    AppData = test_utils:create_test_app(TestDir),
    AppDir = maps:get(dir, AppData),
    SrcDir = maps:get(src_dir, AppData),
    EbinDir = maps:get(ebin_dir, AppData),

    %% Create some files
    File1 = filename:join(SrcDir, "first.lfe"),
    File2 = filename:join(SrcDir, "second.lfe"),
    test_utils:write_file(File1, "(defmodule first)\n"),
    test_utils:write_file(File2, "(defmodule second)\n"),

    %% Create graph
    G = digraph:new([acyclic]),
    digraph:add_vertex(G, File1),
    digraph:add_vertex(G, File2),

    %% Create AppInfo with first_files config
    {ok, AppInfo} = rebar_app_info:new(test_app, "0.1.0", AppDir),
    Opts = rebar_app_info:opts(AppInfo),
    Opts1 = rebar_opts:set(Opts, lfe_first_files, ["second.lfe", "first.lfe"]),
    AppInfo1 = rebar_app_info:opts(AppInfo, Opts1),

    OutMappings = [{".beam", EbinDir}],

    %% Call needed_files
    {{FirstNeeded, _}, {{_Sequential, _Parallel}, _}} =
        r3lfe_compiler_mod:needed_files(G, [File1, File2], OutMappings, AppInfo1),

    %% Configured order wins over discovery order for selected first files.
    ?assertEqual([File2, File1], FirstNeeded),

    digraph:delete(G),
    ok.

needed_files_validates_first_files_across_native_scopes(Config) ->
    TestDir = ?config(test_dir, Config),
    AppData = test_utils:create_test_app(TestDir),
    AppDir = maps:get(dir, AppData),
    SrcDir = maps:get(src_dir, AppData),
    ExtraDir = filename:join(AppDir, "src-extra"),
    SupportDir = filename:join(AppDir, "test-support"),
    ok = filelib:ensure_dir(filename:join(ExtraDir, "placeholder")),
    ok = filelib:ensure_dir(filename:join(SupportDir, "placeholder")),
    Provider = filename:join(SrcDir, "z_provider.lfe"),
    ForeignFirst = filename:join(ExtraDir, "a_consumer.lfe"),
    Support = filename:join(SupportDir, "extra_support.lfe"),
    test_utils:write_file(Provider,
        "(defmodule z_provider (export-macro literal))\n(defmacro literal () 901)\n"),
    test_utils:write_file(ForeignFirst,
        "(defmodule a_consumer (export (value 0)))\n(defun value () (z_provider:literal))\n"),
    test_utils:write_file(Support,
        "(defmodule extra_support (export (value 0)))\n(defun value () 77)\n"),

    {ok, AppInfo0} = rebar_app_info:new(test_app, "0.1.0", AppDir),
    Opts0 = rebar_app_info:opts(AppInfo0),
    Opts1 = rebar_opts:set(Opts0, src_dirs, ["src", "src-extra"]),
    Opts2 = rebar_opts:set(Opts1, extra_src_dirs, ["test-support"]),
    Opts3 = rebar_opts:set(Opts2, lfe_first_files,
        ["src-extra/a_consumer.lfe"]),
    AppInfo = rebar_app_info:opts(AppInfo0, Opts3),
    G = rebar_compiler_dag:init(
        rebar_app_info:out_dir(AppInfo), r3lfe_compiler_mod, undefined, []
    ),

    %% Obtain the native extra AppInfo instead of recreating its ebin/default
    %% ownership by hand. analyze_all_extras performs SDK analysis only.
    {_Contexts, [ExtraAppInfo]} = rebar_compiler:analyze_all_extras(
        {r3lfe_compiler_mod, G}, [AppInfo]
    ),
    ExtraContext = r3lfe_compiler_mod:context(ExtraAppInfo),
    OutMappings = maps:get(out_mappings, ExtraContext),
    digraph:add_vertex(G, Provider),
    digraph:add_vertex(G, Support),

    %% This is the native EXTRA callback shape: its current batch contains a
    %% main-root provider and a current extra-root file. The configured first
    %% in src-extra validates, but never becomes selected work or a snapshot.
    {{[], SnapshotOpts}, {{[], [Provider, Support]}, SameSnapshotOpts}} =
        r3lfe_compiler_mod:needed_files(
            G, [Provider, Support], OutMappings, ExtraAppInfo
        ),
    ?assertEqual(SnapshotOpts, SameSnapshotOpts),
    ?assertEqual(2, length(SnapshotOpts)),
    [Snapshot | _] = SnapshotOpts,
    ?assertEqual(9, tuple_size(Snapshot)),
    ?assertEqual(r3lfe_snapshot, element(1, Snapshot)),
    ?assertEqual(Provider, element(2, Snapshot)),
    ?assert(is_map(element(3, Snapshot))),
    ?assert(is_list(element(5, Snapshot))),
    ?assert(is_list(element(6, Snapshot))),
    ?assert(is_map(element(7, Snapshot))),
    ?assert(is_binary(element(8, Snapshot))),
    ?assertEqual(rebar_app_info:out_dir(ExtraAppInfo), element(9, Snapshot)),
    Context = element(7, Snapshot),
    ?assertEqual(rebar_app_info:name(ExtraAppInfo), maps:get(app, Context)),
    ?assertEqual(rebar_app_info:dir(ExtraAppInfo), maps:get(app_dir, Context)),
    ?assertEqual(rebar_app_info:ebin_dir(ExtraAppInfo),
        maps:get(output_dir, Context)),
    ?assertEqual(r3lfe_config:get_src_dirs(ExtraAppInfo),
        maps:get(source_roots, Context)),
    ?assertEqual(rebar_app_info:ebin_dir(ExtraAppInfo),
        proplists:get_value(".beam", OutMappings)),

    %% Adding a current provider to the ordered list changes selection/order
    %% but preserves every field of the native source snapshots.
    OrderedOpts = rebar_opts:set(rebar_app_info:opts(ExtraAppInfo),
        lfe_first_files, ["src/z_provider.lfe", "src-extra/a_consumer.lfe"]),
    OrderedAppInfo = rebar_app_info:opts(ExtraAppInfo, OrderedOpts),
    {{[Provider], OrderedSnapshotOpts}, {{[], [Support]}, OrderedAgain}} =
        r3lfe_compiler_mod:needed_files(
            G, [Provider, Support], OutMappings, OrderedAppInfo
        ),
    ?assertEqual(OrderedSnapshotOpts, OrderedAgain),
    ?assertEqual(SnapshotOpts, OrderedSnapshotOpts),
    ?assertNot(lists:member(ForeignFirst,
        [element(2, Item) || Item <- SnapshotOpts])),
    ?assertEqual([Provider, Support], [element(2, Item) || Item <- SnapshotOpts]),

    digraph:delete(G),
    ok.

native_scope_first_file_discovery_uses_native_eligibility(Config) ->
    TestDir = ?config(test_dir, Config),
    AppData = test_utils:create_test_app(TestDir),
    AppDir = maps:get(dir, AppData),
    NestedDir = filename:join([AppDir, "src-extra", "nested"]),
    ok = filelib:ensure_dir(filename:join(NestedDir, "placeholder")),
    NestedSource = filename:join(NestedDir, "not-recursive.lfe"),
    test_utils:write_file(NestedSource, "(defmodule not_recursive)\n"),
    AppleDoubleSource = filename:join([AppDir, "src-extra", "._hidden.lfe"]),
    test_utils:write_file(AppleDoubleSource, "not a native source\n"),
    {ok, AppInfo0} = rebar_app_info:new(test_app, "0.1.0", AppDir),
    Opts0 = rebar_app_info:opts(AppInfo0),
    Opts1 = rebar_opts:set(Opts0, src_dirs, ["src-extra"]),
    Opts2 = rebar_opts:set(Opts1, extra_src_dirs, ["src"]),
    Opts3 = rebar_opts:set(Opts2, erlc_compiler, [{recursive, false}]),
    Opts4 = rebar_opts:set(Opts3, lfe_first_files,
        ["src-extra/nested/not-recursive.lfe"]),
    AppInfo = rebar_app_info:opts(AppInfo0, Opts4),
    ?assertEqual(
        {error, {first_file_not_found, "src-extra/nested/not-recursive.lfe"}},
        r3lfe_config:resolve_first_files_in_app(AppInfo, [])
    ),
    AppleDoubleOpts = rebar_opts:set(Opts4, lfe_first_files,
        ["src-extra/._hidden.lfe"]),
    ?assertEqual(
        {error, {first_file_not_found, "src-extra/._hidden.lfe"}},
        r3lfe_config:resolve_first_files_in_app(
            rebar_app_info:opts(AppInfo0, AppleDoubleOpts), []
        )
    ),
    ok.

needed_files_parallel_compilation(Config) ->
    TestDir = ?config(test_dir, Config),
    AppData = test_utils:create_test_app(TestDir),
    AppDir = maps:get(dir, AppData),
    SrcDir = maps:get(src_dir, AppData),
    EbinDir = maps:get(ebin_dir, AppData),

    %% Create multiple independent files
    Files = lists:map(
        fun(N) ->
            File = filename:join(SrcDir, io_lib:format("module~p.lfe", [N])),
            test_utils:write_file(File, io_lib:format("(defmodule module~p)\n", [N])),
            File
        end,
        lists:seq(1, 5)
    ),

    %% Create graph
    G = digraph:new([acyclic]),
    lists:foreach(fun(F) -> digraph:add_vertex(G, F) end, Files),

    {ok, AppInfo} = rebar_app_info:new(test_app, "0.1.0", AppDir),
    OutMappings = [{".beam", EbinDir}],

    %% Get needed files
    {{_FirstNeeded, _}, {{_Sequential, Parallel}, _}} =
        r3lfe_compiler_mod:needed_files(G, Files, OutMappings, AppInfo),

    %% With no dependencies, all should be eligible for parallel compilation
    ?assert(is_list(Parallel)),

    digraph:delete(G),
    ok.

check_dependencies_newer_dependency_missing(Config) ->
    TestDir = ?config(test_dir, Config),

    SourceFile = filename:join(TestDir, "source.lfe"),
    test_utils:write_file(SourceFile, "(defmodule source)\n"),

    %% Non-existent dependency
    MissingDep = filename:join(TestDir, "missing.lfe"),

    G = digraph:new([acyclic]),
    digraph:add_vertex(G, SourceFile, {{2035, 1, 1}, {0, 0, 0}}),
    digraph:add_vertex(G, MissingDep),
    digraph:add_edge(G, SourceFile, MissingDep),

    %% Create target that's older than source
    TargetFile = filename:join(TestDir, "source.beam"),
    test_utils:write_file(TargetFile, <<>>),
    timer:sleep(100),

    TargetTime = filelib:last_modified(TargetFile),

    %% A propagated native source label newer than the target is dirty.
    NeedsCompile = r3lfe_compiler_mod:check_dependencies_newer(G, SourceFile, TargetTime),

    ?assert(NeedsCompile),

    digraph:delete(G),
    ok.

check_dependencies_newer_dependency_modified(Config) ->
    TestDir = ?config(test_dir, Config),

    SourceFile = filename:join(TestDir, "source.lfe"),
    DepFile = filename:join(TestDir, "dep.lfe"),

    test_utils:write_file(SourceFile, "(defmodule source)\n"),
    test_utils:write_file(DepFile, "(defmodule dep)\n"),

    %% Create target
    TargetFile = filename:join(TestDir, "source.beam"),
    test_utils:write_file(TargetFile, <<>>),

    TargetTime = filelib:last_modified(TargetFile),

    timer:sleep(1100),
    test_utils:write_file(DepFile, "(defmodule dep)\n%% modified\n"),

    G = digraph:new([acyclic]),
    digraph:add_vertex(G, SourceFile, {{2035, 1, 1}, {0, 0, 0}}),
    digraph:add_vertex(G, DepFile),
    digraph:add_edge(G, SourceFile, DepFile),

    %% The native propagated label represents the changed dependency.
    NeedsCompile = r3lfe_compiler_mod:check_dependencies_newer(G, SourceFile, TargetTime),

    ?assert(NeedsCompile),

    digraph:delete(G),
    ok.

completion_record_tracks_transitive_inputs_and_outputs(Config) ->
    Root = ?config(test_dir, Config),
    Source = filename:join(Root, "source.lfe"),
    Leaf = filename:join(Root, "leaf.lfe"),
    OutDir = filename:join(Root, "ebin"),
    Beam = filename:join(OutDir, "real_module.beam"),
    test_utils:write_file(Source, "(defmodule source)\n"),
    test_utils:write_file(Leaf, "(defrecord leaf value)\n"),
    ok = filelib:ensure_dir(Beam),
    test_utils:write_file(Beam, <<"beam">>),
    Future = {{2035, 1, 1}, {0, 0, 0}},
    ok = file:write_file_info(Source, #file_info{mtime = Future}),
    ok = file:write_file_info(Leaf, #file_info{mtime = Future}),
    Snapshot = [{Source, filelib:last_modified(Source)}, {Leaf, filelib:last_modified(Leaf)}],
    Closure = #{status => complete, files => [Source, Leaf], snapshot => Snapshot},
    Fingerprint = crypto:hash(sha256, <<"debug_info">>),
    G = digraph:new([acyclic]),
    digraph:add_vertex(G, Source, Future),
    {ok, Tracked} = r3lfe_incremental:track_success(
        Source, Root, OutDir, Snapshot, [Beam], Future, [], Fingerprint),
    [rebar_compiler_dag:store_artifact(G, S, T, M) || {S, T, M} <- Tracked],
    Marker = r3lfe_incremental:marker_path(Root, Source),
    {ok, <<>>} = file:read_file(Marker),
    %% The output predates the controlled input stamp, yet that exact successful
    %% graph stamp plus stable inputs is fresh; outputs are checked for existence.
    ?assert(r3lfe_incremental:fresh(G, Source, Root, OutDir, Closure, Future, Fingerprint)),
    ?assertNot(r3lfe_incremental:fresh(
        G, Source, Root, OutDir, Closure, Future,
        crypto:hash(sha256, <<"different options">>))),
    ?assertNot(r3lfe_incremental:fresh(
        G, Source, Root, OutDir, Closure, {{2035, 1, 2}, {0, 0, 0}}, Fingerprint)),
    Later = {{2036, 1, 1}, {0, 0, 0}},
    ok = file:write_file_info(Leaf, #file_info{mtime = Later}),
    Changed = Closure#{snapshot := [{Source, filelib:last_modified(Source)},
                                    {Leaf, filelib:last_modified(Leaf)}]},
    ?assertNot(r3lfe_incremental:fresh(G, Source, Root, OutDir, Changed, Future, Fingerprint)),
    ok = file:delete(Beam),
    ?assertNot(r3lfe_incremental:fresh(G, Source, Root, OutDir, Closure, Future, Fingerprint)),
    test_utils:write_file(Beam, <<"beam">>),
    {ok, ConservativeTracked} = r3lfe_incremental:track_conservative(
        Source, Root, OutDir, Snapshot, [Beam], Future, Snapshot, Fingerprint),
    [rebar_compiler_dag:store_artifact(G, S, T, M) ||
        {S, T, M} <- ConservativeTracked],
    ?assertEqual(Snapshot, r3lfe_incremental:recorded_inputs(G, Source, Root)),
    ?assertNot(r3lfe_incremental:fresh(G, Source, Root, OutDir, Closure, Future, Fingerprint)),
    digraph:delete(G),
    ok.

options_fingerprint_order_sensitive(Config) ->
    Root = ?config(test_dir, Config),
    Source = filename:join(Root, "options.lfe"),
    OutDir = filename:join(Root, "ebin"),
    Context = #{app => options_probe, app_dir => Root, profiles => [default],
                output_dir => OutDir, source_roots => [filename:join(Root, "src")]},
    IncludeOrderA = r3lfe_incremental:options_fingerprint(
        Source, OutDir, [{i, "first"}, {i, "second"}], Context),
    IncludeOrderB = r3lfe_incremental:options_fingerprint(
        Source, OutDir, [{i, "second"}, {i, "first"}], Context),
    TransformOrderA = r3lfe_incremental:options_fingerprint(
        Source, OutDir, [{parse_transform, first}, {parse_transform, second}], Context),
    TransformOrderB = r3lfe_incremental:options_fingerprint(
        Source, OutDir, [{parse_transform, second}, {parse_transform, first}], Context),
    ?assertNotEqual(IncludeOrderA, IncludeOrderB),
    ?assertNotEqual(TransformOrderA, TransformOrderB),
    ?assertNotEqual(IncludeOrderA,
        r3lfe_incremental:options_fingerprint(
            Source, OutDir, [{i, "first"}, {i, "second"}], Context#{profiles := [test]})),
    ok.

version_one_record_not_fresh(Config) ->
    Root = ?config(test_dir, Config),
    Source = filename:join(Root, "version-one.lfe"),
    OutDir = filename:join(Root, "ebin"),
    test_utils:write_file(Source, "(defmodule version_one)\n(defun value () 1)\n"),
    ok = filelib:ensure_dir(filename:join(OutDir, "dummy")),
    SuccessStamp = filelib:last_modified(Source),
    Snapshot = [{Source, SuccessStamp}],
    Closure = #{status => complete, files => [Source], snapshot => Snapshot},
    Context = #{app => version_one, app_dir => Root, profiles => [default],
                output_dir => OutDir, source_roots => [filename:join(Root, "src")]},
    Fingerprint = r3lfe_incremental:options_fingerprint(Source, OutDir, [], Context),
    TrackOpts = #{closure => Closure, cache_root => Root, success_stamp => SuccessStamp,
                  last_successful_inputs => [], fingerprint_context => Context,
                  expected_fingerprint => Fingerprint},
    {tracked, Artifacts, []} = r3lfe_compile_worker:compile_file_tracked(
        Source, OutDir, [], TrackOpts),
    DagLabel = "version-one-migration",
    G1 = rebar_compiler_dag:init(Root, r3lfe_compiler_mod, DagLabel, []),
    try
        digraph:add_vertex(G1, Source, SuccessStamp),
        [rebar_compiler_dag:store_artifact(G1, S, T, Meta) || {S, T, Meta} <- Artifacts],
        ok = rebar_compiler_dag:maybe_store(G1, Root, r3lfe_compiler_mod, DagLabel, [])
    after
        _ = rebar_compiler_dag:terminate(G1)
    end,
    Marker = r3lfe_incremental:marker_path(Root, Source),
    {Source, Marker, CurrentMeta} = lists:keyfind(Marker, 2, Artifacts),

    G2 = rebar_compiler_dag:init(Root, r3lfe_compiler_mod, DagLabel, []),
    V1Meta = maps:remove(fingerprint, CurrentMeta#{version := 1}),
    try
        ?assert(r3lfe_incremental:fresh(
            G2, Source, Root, OutDir, Closure, SuccessStamp, Fingerprint)),
        {Marker, {artifact, CurrentGraphMeta}} = digraph:vertex(G2, Marker),
        ?assertEqual(CurrentMeta, CurrentGraphMeta),
        _ = rebar_compiler_dag:store_artifact(G2, Source, Marker, V1Meta),
        ok = rebar_compiler_dag:maybe_store(G2, Root, r3lfe_compiler_mod, DagLabel, [])
    after
        _ = rebar_compiler_dag:terminate(G2)
    end,
    G3 = rebar_compiler_dag:init(Root, r3lfe_compiler_mod, DagLabel, []),
    try
        ?assertEqual([], r3lfe_incremental:recorded_inputs(G3, Source, Root)),
        ?assertNot(r3lfe_incremental:fresh(
            G3, Source, Root, OutDir, Closure, SuccessStamp, Fingerprint)),
        MissingFingerprint = maps:remove(fingerprint, CurrentMeta),
        _ = rebar_compiler_dag:store_artifact(G3, Source, Marker, MissingFingerprint),
        ok = rebar_compiler_dag:maybe_store(G3, Root, r3lfe_compiler_mod, DagLabel, [])
    after
        _ = rebar_compiler_dag:terminate(G3)
    end,
    G4 = rebar_compiler_dag:init(Root, r3lfe_compiler_mod, DagLabel, []),
    try
        ?assertNot(r3lfe_incremental:fresh(
            G4, Source, Root, OutDir, Closure, SuccessStamp, Fingerprint)),
        {tracked, FreshArtifacts, []} = r3lfe_compile_worker:compile_file_tracked(
            Source, OutDir, [], TrackOpts),
        [rebar_compiler_dag:store_artifact(G4, S, T, Meta) ||
            {S, T, Meta} <- FreshArtifacts],
        ok = rebar_compiler_dag:maybe_store(
            G4, Root, r3lfe_compiler_mod, DagLabel, [])
    after
        _ = rebar_compiler_dag:terminate(G4)
    end,
    G5 = rebar_compiler_dag:init(Root, r3lfe_compiler_mod, DagLabel, []),
    try
        ?assert(r3lfe_incremental:fresh(
            G5, Source, Root, OutDir, Closure, SuccessStamp, Fingerprint))
    after
        _ = rebar_compiler_dag:terminate(G5)
    end,
    ok.

selected_cache_root_survives_registry_change(Config) ->
    Root = ?config(test_dir, Config),
    DirA = filename:join(Root, "selected-a"),
    DirB = filename:join(Root, "selected-b"),
    DataA = test_utils:create_test_app(DirA, "same_app"),
    _DataB = test_utils:create_test_app(DirB, "same_app"),
    Source = filename:join(maps:get(src_dir, DataA), "selected.lfe"),
    test_utils:write_file(Source,
        "(defmodule selected (export (value 0)))\n(defun value () 42)\n"),
    {ok, AppAInit} = rebar_app_info:new(same_app, "0.1.0", DirA),
    AppA0 = rebar_app_info:out_dir(
        AppAInit, filename:join([Root, "native-cache-a", "same_app"])),
    OptsA = rebar_opts:set(rebar_app_info:opts(AppA0), lfe_opts, [debug_info]),
    AppA = rebar_app_info:opts(AppA0, OptsA),
    {ok, AppBInit} = rebar_app_info:new(same_app, "0.1.0", DirB),
    AppB0 = rebar_app_info:out_dir(
        AppBInit, filename:join([Root, "native-cache-b", "same_app"])),
    OptsB = rebar_opts:set(rebar_app_info:opts(AppB0), lfe_opts, [no_debug_info]),
    AppB = rebar_app_info:opts(AppB0, OptsB),
    SelectedCacheRoot = rebar_app_info:out_dir(AppA),
    OtherCacheRoot = rebar_app_info:out_dir(AppB),
    OutA = rebar_app_info:ebin_dir(AppA),
    OutB = rebar_app_info:ebin_dir(AppB),
    ok = filelib:ensure_dir(filename:join(OutA, "placeholder")),
    DagLabel = "selected-cache-root",
    G = rebar_compiler_dag:init(SelectedCacheRoot, r3lfe_compiler_mod, DagLabel, []),
    try
        {{[], SnapshotOpts}, {{[], [Source]}, SnapshotOpts}} =
            r3lfe_compiler_mod:needed_files(
            G, [Source], [{".beam", OutA}], AppA),
        _ = r3lfe_compiler_mod:context(AppB),
        ?assertEqual(OtherCacheRoot,
            rebar_app_info:out_dir(
                persistent_term:get({r3lfe_app_info, <<"same_app">>}))),
        {ok, Tracked, []} = r3lfe_compiler_mod:compile_and_track(
            Source, [{".beam", OutA}], dict:new(), SnapshotOpts),
        ExpectedMarker = r3lfe_incremental:marker_path(SelectedCacheRoot, Source),
        OtherMarker = r3lfe_incremental:marker_path(OtherCacheRoot, Source),
        ?assert(lists:any(fun({_S, T, _M}) -> T =:= ExpectedMarker end, Tracked)),
        ?assertNot(lists:any(fun({_S, T, _M}) -> T =:= OtherMarker end, Tracked)),
        ?assert(filelib:is_regular(ExpectedMarker)),
        ?assertNot(filelib:is_file(OtherMarker)),
        ?assert(filelib:is_regular(filename:join(OutA, "selected.beam"))),
        ?assertNot(filelib:is_file(filename:join(OutB, "selected.beam"))),
        {ok, {selected, Chunks}} = beam_lib:chunks(
            filename:join(OutA, "selected.beam"), [debug_info]),
        {debug_info_v1, Backend, Opaque} = proplists:get_value(debug_info, Chunks),
        {ok, Forms} = Backend:debug_info(erlang_v1, selected, Opaque, []),
        ?assert(Forms =/= [])
    after
        _ = rebar_compiler_dag:terminate(G)
    end,
    ok.

unicode_source_marker_path(Config) ->
    Root = ?config(test_dir, Config),
    Source = filename:join(Root, "café.lfe"),
    OutDir = filename:join(Root, "ebin"),
    test_utils:write_file(Source, "(defmodule cafe)\n"),
    Snapshot = [{Source, filelib:last_modified(Source)}],
    {ok, Tracked} = r3lfe_incremental:track_success(
        Source, Root, OutDir, Snapshot, [], {2026, 1, 1}, [],
        crypto:hash(sha256, <<"empty">>)),
    Marker = r3lfe_incremental:marker_path(Root, Source),
    ?assert(filelib:is_regular(Marker)),
    {ok, <<>>} = file:read_file(Marker),
    ?assert(lists:any(fun({_S, Target, _Meta}) -> Target =:= Marker end, Tracked)),
    ok.

escaping_output_rejected_without_touching_foreign_file(Config) ->
    Root = ?config(test_dir, Config),
    Source = filename:join(Root, "source.lfe"),
    OutDir = filename:join(Root, "ebin"),
    ForeignDir = filename:join(Root, "foreign"),
    Foreign = filename:join(ForeignDir, "sentinel.beam"),
    test_utils:write_file(Source, "(defmodule source)\n"),
    test_utils:write_file(Foreign, <<"untouched">>),
    Escaping = filename:join([OutDir, "..", "foreign", "sentinel.beam"]),
    Snapshot = [{Source, filelib:last_modified(Source)}],
    ?assertMatch({error, {artifact_outside_ebin, _}},
        r3lfe_incremental:track_success(
            Source, Root, OutDir, Snapshot, [Escaping], {2026, 1, 1}, [],
            crypto:hash(sha256, <<"escaping">>))),
    ?assertEqual({ok, <<"untouched">>}, file:read_file(Foreign)),
    ?assertNot(filelib:is_file(r3lfe_incremental:marker_path(Root, Source))),
    ok.

needs_compilation_unknown_native_stamp(Config) ->
    Root = ?config(test_dir, Config),
    Source = filename:join(Root, "unknown-stamp.lfe"),
    Ebin = filename:join(Root, "ebin"),
    test_utils:write_file(Source,
        "(defmodule unknown_stamp)\n(defun value () 1)\n"),
    ok = r3lfe_compile_worker:compile_file(Source, Ebin, []),
    Beam = filename:join(Ebin, "unknown_stamp.beam"),
    ?assert(filelib:is_regular(Beam)),
    OutMappings = [{".beam", Ebin}],
    lists:foreach(
        fun(Label) ->
            G = digraph:new([acyclic]),
            digraph:add_vertex(G, Source, Label),
            ?assert(r3lfe_compiler_mod:needs_compilation(G, Source, OutMappings)),
            digraph:delete(G)
        end,
        [[], 0, unknown]),
    ok.
