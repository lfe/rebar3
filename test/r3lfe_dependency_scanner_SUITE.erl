-module(r3lfe_dependency_scanner_SUITE).

-include_lib("common_test/include/ct.hrl").
-include_lib("stdlib/include/assert.hrl").

%% CT callbacks
-export([all/0, init_per_suite/1, end_per_suite/1,
         init_per_testcase/2, end_per_testcase/2]).

%% Test cases
-export([parse_include_forms_single/1, parse_include_forms_multiple/1,
         parse_include_forms_none/1, extract_include_path_file/1,
         extract_include_path_lib/1, scan_content_mixed/1,
         resolve_include_file_in_include_dir/1, resolve_include_file_relative/1,
         resolve_include_lib_found/1, resolve_include_lib_not_found/1,
         scan_file_with_includes/1, scan_file_no_includes/1,
         scan_file_with_explicit_dirs/1,
         resolve_include_file_absolute_path/1,
         resolve_include_file_all_candidates/1,
         resolve_include_lib_invalid_format/1,
         resolve_include_lib_app_not_loaded/1,
         scan_content_syntax_agreement/1,
         scanner_rejects_reader_evaluation/1,
         scan_closure_transitive/1,
         scan_closure_generated_include/1,
         scan_closure_transitive_hrl/1,
         scan_closure_transitive_hrl_parent_context/1,
         classify_include_patterns/1,
         scan_file_with_cache_disabled/1,
         reader_evaluation_worker_boundary/1,
         same_source_include_root_order/1,
         scan_content_complex_patterns/1,
         parse_include_forms_edge_cases/1,
         scan_file_read_error/1,
         resolve_include_file_not_found/1,
         extract_include_path_malformed/1]).

%%====================================================================
%% CT Callbacks
%%====================================================================

all() ->
    [parse_include_forms_single, parse_include_forms_multiple,
     parse_include_forms_none, extract_include_path_file,
     extract_include_path_lib, scan_content_mixed,
     resolve_include_file_in_include_dir, resolve_include_file_relative,
     resolve_include_lib_found, resolve_include_lib_not_found,
     scan_file_with_includes, scan_file_no_includes,
     scan_file_with_explicit_dirs,
     resolve_include_file_absolute_path,
     resolve_include_file_all_candidates,
     resolve_include_lib_invalid_format,
     resolve_include_lib_app_not_loaded,
     scan_content_syntax_agreement,
     scanner_rejects_reader_evaluation,
     scan_closure_transitive,
     scan_closure_generated_include,
     scan_closure_transitive_hrl,
     scan_closure_transitive_hrl_parent_context,
     classify_include_patterns,
     scan_file_with_cache_disabled,
     reader_evaluation_worker_boundary,
     same_source_include_root_order,
     scan_content_complex_patterns,
     parse_include_forms_edge_cases,
     scan_file_read_error,
     resolve_include_file_not_found,
     extract_include_path_malformed].

init_per_suite(Config) ->
    r3lfe_dep_cache:init(),
    Config.

end_per_suite(_Config) ->
    r3lfe_dep_cache:clear(),
    ok.

init_per_testcase(_TestCase, Config) ->
    [{test_dir, test_utils:create_temp_dir()} | Config].

end_per_testcase(_TestCase, Config) ->
    test_utils:cleanup_temp_dir(?config(test_dir, Config)),
    ok.

%%====================================================================
%% Test Cases - Parsing
%%====================================================================

parse_include_forms_single(_Config) ->
    Content = "(defmodule test)\n(include-file \"header.lfe\")\n",
    Forms = r3lfe_dependency_scanner:parse_include_forms(Content),
    ?assertEqual(1, length(Forms)),
    ok.

parse_include_forms_multiple(_Config) ->
    Content =
        "(defmodule test)\n"
        "(include-file \"header1.lfe\")\n"
        "(include-lib \"app/include/header2.lfe\")\n"
        "(include-file \"header3.lfe\")\n",
    Forms = r3lfe_dependency_scanner:parse_include_forms(Content),
    ?assertEqual(3, length(Forms)),
    ok.

parse_include_forms_none(_Config) ->
    Content = "(defmodule test)\n(defun hello () 'world)\n",
    Forms = r3lfe_dependency_scanner:parse_include_forms(Content),
    ?assertEqual(0, length(Forms)),
    ok.

extract_include_path_file(_Config) ->
    Form = "(include-file \"records.lfe\")",
    Result = r3lfe_dependency_scanner:extract_include_path(Form),
    ?assertMatch({ok, include_file, "records.lfe"}, Result),
    ok.

extract_include_path_lib(_Config) ->
    Form = "(include-lib \"lfe/include/clj.lfe\")",
    Result = r3lfe_dependency_scanner:extract_include_path(Form),
    ?assertMatch({ok, include_lib, "lfe/include/clj.lfe"}, Result),
    ok.

scan_content_mixed(_Config) ->
    Content =
        "(defmodule test)\n"
        "(include-file \"local.lfe\")\n"
        "(include-lib \"lfe/include/clj.lfe\")\n"
        "(defun test () 'ok)\n",
    Forms = r3lfe_dependency_scanner:scan_content(Content),
    ?assertEqual(2, length(Forms)),
    ?assert(lists:member({include_file, "local.lfe"}, Forms)),
    ?assert(lists:member({include_lib, "lfe/include/clj.lfe"}, Forms)),
    ok.

%%====================================================================
%% Test Cases - Resolution
%%====================================================================

resolve_include_file_in_include_dir(Config) ->
    TestDir = ?config(test_dir, Config),
    AppData = test_utils:create_test_app(TestDir),
    AppDir = maps:get(dir, AppData),
    IncludeDir = maps:get(include_dir, AppData),

    HeaderFile = filename:join(IncludeDir, "records.lfe"),
    test_utils:write_file(HeaderFile, "(defrecord person name age)\n"),

    Result = r3lfe_dependency_scanner:resolve_include(
        {include_file, "records.lfe"}, AppDir, [IncludeDir]),

    ?assertMatch({ok, _Path}, Result),
    {ok, ResolvedPath} = Result,
    ?assert(filelib:is_file(ResolvedPath)),
    ok.

resolve_include_file_relative(Config) ->
    TestDir = ?config(test_dir, Config),
    AppData = test_utils:create_test_app(TestDir),
    AppDir = maps:get(dir, AppData),
    SrcDir = maps:get(src_dir, AppData),

    HeaderFile = filename:join(SrcDir, "local.lfe"),
    test_utils:write_file(HeaderFile, "(defrecord data value)\n"),

    Result = r3lfe_dependency_scanner:resolve_include(
        {include_file, "src/local.lfe"}, AppDir, []),

    ?assertMatch({ok, _Path}, Result),
    ok.

resolve_include_lib_found(_Config) ->
    Result = r3lfe_dependency_scanner:resolve_include(
        {include_lib, "lfe/include/clj.lfe"}, "/tmp", []),

    case Result of
        {ok, Path} ->
            ?assert(filelib:is_file(Path)),
            ok;
        {error, _} ->
            ct:pal("Note: LFE not on code path, skipping include-lib test"),
            ok
    end.

resolve_include_lib_not_found(_Config) ->
    Result = r3lfe_dependency_scanner:resolve_include(
        {include_lib, "nonexistent_app/include/file.lfe"}, "/tmp", []),
    ?assertMatch({error, _}, Result),
    ok.

%%====================================================================
%% Test Cases - Full Scanning
%%====================================================================

scan_file_with_includes(Config) ->
    TestDir = ?config(test_dir, Config),
    AppData = test_utils:create_test_app(TestDir),
    AppDir = maps:get(dir, AppData),
    SrcDir = maps:get(src_dir, AppData),
    IncludeDir = maps:get(include_dir, AppData),

    test_utils:write_file(filename:join(IncludeDir, "records.lfe"),
                          "(defrecord person name age)\n"),
    test_utils:write_file(filename:join(IncludeDir, "macros.lfe"),
                          "(defmacro debug (x) `(io:format \"~p\" ,x))\n"),

    SourceFile = filename:join(SrcDir, "test_module.lfe"),
    test_utils:write_file(SourceFile,
        "(defmodule test-module)\n"
        "(include-file \"records.lfe\")\n"
        "(include-file \"macros.lfe\")\n"
        "(defun test () 'ok)\n"),

    {ok, AppInfo} = rebar_app_info:new(test_app, "0.1.0", AppDir),
    Deps = r3lfe_dependency_scanner:scan_file(SourceFile, AppInfo),

    ?assertEqual(2, length(Deps)),
    ?assert(lists:any(fun(P) -> filename:basename(P) =:= "records.lfe" end, Deps)),
    ?assert(lists:any(fun(P) -> filename:basename(P) =:= "macros.lfe" end, Deps)),
    ok.

scan_file_no_includes(Config) ->
    TestDir = ?config(test_dir, Config),
    AppData = test_utils:create_test_app(TestDir),
    AppDir = maps:get(dir, AppData),
    SrcDir = maps:get(src_dir, AppData),

    SourceFile = filename:join(SrcDir, "simple.lfe"),
    test_utils:write_file(SourceFile,
        "(defmodule simple)\n(defun hello () 'world)\n"),

    {ok, AppInfo} = rebar_app_info:new(test_app, "0.1.0", AppDir),
    Deps = r3lfe_dependency_scanner:scan_file(SourceFile, AppInfo),

    ?assertEqual(0, length(Deps)),
    ok.

scan_file_with_explicit_dirs(Config) ->
    %% Test the scan_file/4 variant that doesn't require AppInfo
    %% This variant takes explicit AppDir and IncludeDirs parameters
    TestDir = ?config(test_dir, Config),
    AppData = test_utils:create_test_app(TestDir),
    AppDir = maps:get(dir, AppData),
    SrcDir = maps:get(src_dir, AppData),
    IncludeDir = maps:get(include_dir, AppData),

    %% Create include files
    test_utils:write_file(filename:join(IncludeDir, "types.lfe"),
                          "(deftype person () (tuple 'person binary integer))\n"),

    %% Create source file with include
    SourceFile = filename:join(SrcDir, "explicit_test.lfe"),
    test_utils:write_file(SourceFile,
        "(defmodule explicit-test)\n"
        "(include-file \"types.lfe\")\n"
        "(defun new-person (name age) (tuple 'person name age))\n"),

    %% Call scan_file/4 directly with explicit parameters
    IncludeDirs = [IncludeDir],
    Opts = #{cache => false},
    Deps = r3lfe_dependency_scanner:scan_file(SourceFile, AppDir, IncludeDirs, Opts),

    %% Verify dependencies were found
    ?assertEqual(1, length(Deps)),
    ?assert(lists:any(fun(P) -> filename:basename(P) =:= "types.lfe" end, Deps)),
    ok.

%%====================================================================
%% Additional Test Cases for Coverage
%%====================================================================

resolve_include_file_absolute_path(Config) ->
    TestDir = ?config(test_dir, Config),

    %% Create file at absolute path
    AbsFile = filename:join(TestDir, "absolute.lfe"),
    test_utils:write_file(AbsFile, "(defmodule absolute)\n"),

    %% Resolve with absolute path
    Result = r3lfe_dependency_scanner:resolve_include(
        {include_file, AbsFile}, "/tmp", []),

    ?assertMatch({ok, _}, Result),
    {ok, ResolvedPath} = Result,
    ?assert(filelib:is_file(ResolvedPath)),

    ok.

resolve_include_file_all_candidates(Config) ->
    TestDir = ?config(test_dir, Config),

    IncludeDir1 = filename:join(TestDir, "inc1"),
    IncludeDir2 = filename:join(TestDir, "inc2"),
    ok = filelib:ensure_dir(filename:join(IncludeDir1, "dummy")),
    ok = filelib:ensure_dir(filename:join(IncludeDir2, "dummy")),

    %% Create file in second include dir
    File2 = filename:join(IncludeDir2, "header.lfe"),
    test_utils:write_file(File2, "(defrecord rec)\n"),

    %% Resolve should check all include dirs
    Result = r3lfe_dependency_scanner:resolve_include(
        {include_file, "header.lfe"}, TestDir, [IncludeDir1, IncludeDir2]),

    ?assertMatch({ok, _}, Result),

    ok.

resolve_include_lib_invalid_format(_Config) ->
    %% Test invalid include-lib format
    Result = r3lfe_dependency_scanner:resolve_include(
        {include_lib, "invalid-no-slash"}, "/tmp", []),

    ?assertMatch({error, _}, Result),

    ok.

resolve_include_lib_app_not_loaded(_Config) ->
    %% Test include-lib with non-loaded application
    Result = r3lfe_dependency_scanner:resolve_include(
        {include_lib, "nonexistent_app_12345/include/file.lfe"}, "/tmp", []),

    ?assertMatch({error, _}, Result),

    ok.

classify_include_patterns(_Config) ->
    %% Test include path classification
    Paths = [
        "simple.lfe",
        "app/include/file.lfe",
        "local/path/file.lfe",
        "file.lfe"
    ],

    lists:foreach(
        fun(Path) ->
            Type = r3lfe_dependency_scanner:classify_include(Path),
            ?assert(Type =:= include_file orelse Type =:= include_lib)
        end,
        Paths
    ),

    ok.

scan_file_with_cache_disabled(Config) ->
    TestDir = ?config(test_dir, Config),
    AppData = test_utils:create_test_app(TestDir),
    AppDir = maps:get(dir, AppData),
    SrcDir = maps:get(src_dir, AppData),
    IncludeDir = maps:get(include_dir, AppData),

    %% Create files
    HeaderFile = filename:join(IncludeDir, "nocache.lfe"),
    test_utils:write_file(HeaderFile, "(defrecord nocache val)\n"),

    SourceFile = filename:join(SrcDir, "nocache_test.lfe"),
    test_utils:write_file(SourceFile,
        "(defmodule nocache-test)\n"
        "(include-file \"nocache.lfe\")\n"
        "(defun test () 'ok)\n"),

    {ok, AppInfo} = rebar_app_info:new(test_app, "0.1.0", AppDir),

    %% Scan with cache disabled
    Opts = #{cache => false},
    Deps = r3lfe_dependency_scanner:scan_file(SourceFile, AppInfo, Opts),

    ?assertEqual(1, length(Deps)),

    ok.

scan_content_complex_patterns(_Config) ->
    %% Test scanning content with various include patterns
    Content =
        "(defmodule test)\n"
        "(include-file  \"header1.lfe\")\n"  % Extra spaces
        "(include-lib \"app/include/header2.lfe\")\n"
        ";; (include-file \"commented.lfe\")\n"
        "(include-file \"header3.lfe\")\n"
        "(defun test () 'ok)\n",

    Forms = r3lfe_dependency_scanner:scan_content(Content),

    ?assertEqual(3, length(Forms)),

    %% Verify it found the expected files
    ?assert(lists:member({include_file, "header1.lfe"}, Forms)),
    ?assert(lists:member({include_lib, "app/include/header2.lfe"}, Forms)),
    ?assert(lists:member({include_file, "header3.lfe"}, Forms)),

    ok.

parse_include_forms_edge_cases(_Config) ->
    %% Test edge cases in parsing
    %% Parsing follows the LFE token grammar, including harmless spacing.
    Content =
        "(include-file \"with-space.lfe\")\n"  % Normal spacing
        "(include-file  \"extra-spaces.lfe\")\n"  % Extra spaces between form and quote
        "(include-lib \"app/path/file.lfe\")\n",

    Forms = r3lfe_dependency_scanner:parse_include_forms(Content),

    %% Should handle all valid variations (those with required whitespace)
    ?assertEqual(3, length(Forms)),

    %% The lexer separates the symbol and string even without source whitespace.
    NoSpaceContent = "(include-file\"no-space.lfe\")\n",
    NoSpaceForms = r3lfe_dependency_scanner:parse_include_forms(NoSpaceContent),
    ?assertEqual(1, length(NoSpaceForms)),

    ok.

scan_file_read_error(_Config) ->
    %% Test scan_file with a file that doesn't exist or can't be read
    NonExistentFile = "/tmp/nonexistent_" ++ integer_to_list(erlang:system_time()) ++ ".lfe",

    %% Create minimal app info
    {ok, AppInfo} = rebar_app_info:new(test, "1.0.0", "/tmp"),

    %% Should return empty list, not crash
    Result = r3lfe_dependency_scanner:scan_file(NonExistentFile, AppInfo),

    ?assertEqual([], Result),

    ok.

resolve_include_file_not_found(Config) ->
    TestDir = ?config(test_dir, Config),

    %% Try to resolve a file that doesn't exist anywhere
    NonExistentFile = "nonexistent_header_" ++ integer_to_list(erlang:system_time()) ++ ".lfe",

    Result = r3lfe_dependency_scanner:resolve_include(
        {include_file, NonExistentFile},
        TestDir,
        [filename:join(TestDir, "include")]
    ),

    %% Should return error, not crash
    ?assertMatch({error, not_found}, Result),

    ok.

extract_include_path_malformed(_Config) ->
    %% Test extract_include_path with malformed input
    MalformedForms = [
        "(include-file)",  % Missing path
        "(include-lib)",   % Missing path
        "(include-file )",  % Missing path with space
        "(other-form \"path.lfe\")",  % Wrong form type
        ""  % Empty string
    ],

    lists:foreach(
        fun(Form) ->
            Result = r3lfe_dependency_scanner:extract_include_path(Form),
            ?assertEqual(error, Result)
        end,
        MalformedForms
    ),

    ok.

scan_content_syntax_agreement(_Config) ->
    Content =
        ";; (include-file \"comment.lfe\")\n"
        "(defmodule syntax_agreement (export (value 0)) "
        "(include-file \"attribute-data.lfe\"))\n"
        "(defun value () \"(include-file \\\"string.lfe\\\")\")\n"
        "(defun quoted () '(include-file \"quoted.lfe\"))\n"
        "(defun backquoted () `(include-lib \"quoted/library.lfe\"))\n"
        "(progn (include-file \"progn.lfe\")\n"
        "        (include-file \"unicodé.lfe\" ))\n",
    Includes = r3lfe_dependency_scanner:scan_content(Content),
    ?assertEqual([{include_file, "progn.lfe"}, {include_file, "unicodé.lfe"}], Includes),
    ?assertEqual([], r3lfe_dependency_scanner:parse_include_forms(
        "(include-file (list \"generated.lfe\"))\n")),
    ok.

scanner_rejects_reader_evaluation(_Config) ->
    erase(r3lfe_scanner_reader_eval),
    Content = "#. (erlang:put r3lfe_scanner_reader_eval executed)",
    ?assertEqual([], r3lfe_dependency_scanner:scan_content(Content)),
    ?assertEqual(undefined, get(r3lfe_scanner_reader_eval)),
    ?assertEqual([], r3lfe_dependency_scanner:scan_content("#B(65)")),
    ok.

reader_evaluation_worker_boundary(Config) ->
    Root = ?config(test_dir, Config),
    AppData = test_utils:create_test_app(Root),
    AppDir = maps:get(dir, AppData),
    Source = filename:join(maps:get(src_dir, AppData), "reader_effect.lfe"),
    Counter = filename:join(Root, "reader-counter"),
    Ebin = maps:get(ebin_dir, AppData),
    SourceText = io_lib:format(
        "(defmodule reader_effect (export (value 0)))~n"
        "(defun value () #. (progn (call 'file 'write_file ~p \"x\" '(append)) 901))~n",
        [Counter]),
    test_utils:write_file(Source, SourceText),
    Closure = r3lfe_dependency_scanner:scan_closure(
        Source, AppDir, [], #{cache => false}),
    ?assertEqual(conservative, maps:get(status, Closure)),
    ?assertNot(filelib:is_file(Counter)),
    BinarySource = filename:join(maps:get(src_dir, AppData), "binary-reader.lfe"),
    test_utils:write_file(BinarySource, "#B(65)\n"),
    BinaryClosure = r3lfe_dependency_scanner:scan_closure(
        BinarySource, AppDir, [], #{cache => false}),
    ?assertEqual(conservative, maps:get(status, BinaryClosure)),
    ok = r3lfe_compile_worker:compile_file(Source, Ebin, []),
    Beam = filename:join(Ebin, "reader_effect.beam"),
    {module, reader_effect} = code:load_abs(filename:rootname(Beam)),
    ?assertEqual(901, reader_effect:value()),
    ?assertEqual({ok, <<"x">>}, file:read_file(Counter)),
    _ = r3lfe_dependency_scanner:scan_closure(Source, AppDir, [], #{cache => false}),
    ?assertEqual({ok, <<"x">>}, file:read_file(Counter)),
    ok = r3lfe_compile_worker:compile_file(Source, Ebin, []),
    ?assertEqual(901, reader_effect:value()),
    ?assertEqual({ok, <<"xx">>}, file:read_file(Counter)),
    _ = code:purge(reader_effect),
    _ = code:delete(reader_effect),
    ok.

same_source_include_root_order(Config) ->
    Root = ?config(test_dir, Config),
    AppData = test_utils:create_test_app(Root),
    AppDir = maps:get(dir, AppData),
    SrcDir = maps:get(src_dir, AppData),
    Source = filename:join(SrcDir, "same-context.lfe"),
    Z = filename:join(Root, "z-root"),
    A = filename:join(Root, "a-root"),
    OutZ = filename:join(Root, "ebin-z"),
    OutA = filename:join(Root, "ebin-a"),
    ok = filelib:ensure_dir(filename:join(Z, "placeholder")),
    ok = filelib:ensure_dir(filename:join(A, "placeholder")),
    test_utils:write_file(filename:join(Z, "choose.lfe"),
                          "(defmacro selected () 901)\n"),
    test_utils:write_file(filename:join(A, "choose.lfe"),
                          "(defmacro selected () 102)\n"),
    test_utils:write_file(Source,
        "(defmodule same_context (export (value 0)))\n"
        "(include-file \"choose.lfe\")\n"
        "(defun value () (selected))\n"),
    Stamp = filelib:last_modified(Source),
    lists:foreach(
        fun({Dirs, ExpectedPath, OutDir, ExpectedValue}) ->
            Closure = r3lfe_dependency_scanner:scan_closure(
                Source, AppDir, Dirs, #{}),
            ?assertEqual(complete, maps:get(status, Closure)),
            ?assert(lists:member(filename:absname(ExpectedPath), maps:get(files, Closure))),
            IncludeOpts = [{i, Dir} || Dir <- Dirs],
            ok = r3lfe_compile_worker:compile_file(Source, OutDir, IncludeOpts),
            Beam = filename:join(OutDir, "same_context.beam"),
            {module, same_context} = code:load_abs(filename:rootname(Beam)),
            ?assertEqual(ExpectedValue, same_context:value()),
            _ = code:purge(same_context),
            _ = code:delete(same_context)
        end,
        [{[Z, A], filename:join(Z, "choose.lfe"), OutZ, 901},
         {[A, Z], filename:join(A, "choose.lfe"), OutA, 102}]),
    ?assertEqual(Stamp, filelib:last_modified(Source)),
    ok.

scan_closure_transitive(Config) ->
    TestDir = ?config(test_dir, Config),
    AppData = test_utils:create_test_app(TestDir),
    AppDir = maps:get(dir, AppData),
    SrcDir = maps:get(src_dir, AppData),
    IncludeDir = maps:get(include_dir, AppData),
    Source = filename:join(SrcDir, "closure.lfe"),
    Middle = filename:join(SrcDir, "middle.lfe"),
    Leaf = filename:join(IncludeDir, "leaf.lfe"),
    test_utils:write_file(Source,
        "(include-file \"middle.lfe\")\n"
        "(defmodule closure (export (value 0))\n"
        "  (defun value () 'ok))\n"),
    test_utils:write_file(Middle, "(include-file \"leaf.lfe\")\n"),
    test_utils:write_file(Leaf, "(defrecord leaf value)\n"),
    Result = r3lfe_dependency_scanner:scan_closure(
        Source, AppDir, [IncludeDir], #{cache => false}),
    ?assertEqual(complete, maps:get(status, Result)),
    Files = maps:get(files, Result),
    ?assert(lists:member(filename:absname(Source), Files)),
    ?assert(lists:member(filename:absname(Middle), Files)),
    ?assert(lists:member(filename:absname(Leaf), Files)),
    ok.

scan_closure_generated_include(Config) ->
    TestDir = ?config(test_dir, Config),
    AppData = test_utils:create_test_app(TestDir),
    AppDir = maps:get(dir, AppData),
    Source = filename:join(maps:get(src_dir, AppData), "generated.lfe"),
    test_utils:write_file(Source, "(include-file (list \"generated.lfe\"))\n"),
    Result = r3lfe_dependency_scanner:scan_closure(Source, AppDir, [], #{cache => false}),
    ?assertEqual(conservative, maps:get(status, Result)),
    ok.

scan_closure_transitive_hrl(Config) ->
    TestDir = ?config(test_dir, Config),
    AppData = test_utils:create_test_app(TestDir),
    AppDir = maps:get(dir, AppData),
    Source = filename:join(maps:get(src_dir, AppData), "hrl-root.lfe"),
    Hrl = filename:join(maps:get(include_dir, AppData), "root.hrl"),
    Leaf = filename:join(maps:get(include_dir, AppData), "leaf.hrl"),
    test_utils:write_file(Source, "(include-file \"root.hrl\")\n(defmodule hrl-root)\n"),
    test_utils:write_file(Hrl, "-include(\"leaf.hrl\").\n"),
    test_utils:write_file(Leaf, "-define(LEAF, 1).\n"),
    Result = r3lfe_dependency_scanner:scan_closure(
        Source, AppDir, [maps:get(include_dir, AppData)], #{cache => false}),
    ?assertEqual(complete, maps:get(status, Result)),
    ?assert(lists:member(filename:absname(Hrl), maps:get(files, Result))),
    ?assert(lists:member(filename:absname(Leaf), maps:get(files, Result))),
    ok.

scan_closure_transitive_hrl_parent_context(Config) ->
    TestDir = ?config(test_dir, Config),
    AppData = test_utils:create_test_app(TestDir),
    AppDir = maps:get(dir, AppData),
    IncludeDir = maps:get(include_dir, AppData),
    Source = filename:join(maps:get(src_dir, AppData), "hrl-context.lfe"),
    Root = filename:join(IncludeDir, "context-root.hrl"),
    Child = filename:join(IncludeDir, "context-child.hrl"),
    Good = filename:join(IncludeDir, "active-good.hrl"),
    test_utils:write_file(Source,
        "(include-file \"context-root.hrl\")\n(defmodule hrl-context)\n"),
    test_utils:write_file(Root,
        "-define(ENABLED, 1).\n-include(\"context-child.hrl\").\n"),
    test_utils:write_file(Child,
        "-ifdef(ENABLED).\n"
        "-include(\"active-good.hrl\").\n"
        "-else.\n"
        "-include(\"inactive-missing.hrl\").\n"
        "-endif.\n"),
    test_utils:write_file(Good, "-define(ACTIVE, 1).\n"),
    Result = r3lfe_dependency_scanner:scan_closure(
        Source, AppDir, [IncludeDir], #{cache => false}),
    ?assertEqual(complete, maps:get(status, Result)),
    Files = maps:get(files, Result),
    ?assert(lists:member(filename:absname(Root), Files)),
    ?assert(lists:member(filename:absname(Child), Files)),
    ?assert(lists:member(filename:absname(Good), Files)),
    ?assertNot(lists:any(fun(P) -> filename:basename(P) =:= "inactive-missing.hrl" end, Files)),
    ok.
