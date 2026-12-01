-module(r3lfe_prv_compile).
-behaviour(provider).

-export([
    init/1,
    do/1,
    format_error/1
]).

%% For testing
-export([
    info/1,
    get_dep_include_dirs/1
]).

-include("r3lfe.hrl").

-define(PROVIDER, compile).
-define(DEPS, [{default, lock}]).

%%====================================================================
%% Provider API
%%====================================================================

-spec init(rebar_state:t()) -> {ok, rebar_state:t()}.
init(State) ->
    Description = "Compile LFE source files",

    Provider = providers:create([
        {namespace, ?NAMESPACE},
        {name, ?PROVIDER},
        {module, ?MODULE},
        {bare, true},
        {deps, ?DEPS},
        {example, "rebar3 lfe compile"},
        {opts, []},
        {short_desc, Description},
        {desc, info(Description)}
    ]),

    {ok, rebar_state:add_provider(State, Provider)}.

-spec do(rebar_state:t()) -> {ok, rebar_state:t()} | {error, string()}.
do(State) ->
    ?DEBUG("LFE compile provider starting", []),

    %% Set up code paths (include plugins for LFE compiler access)
    rebar_paths:set_paths([deps, plugins], State),

    try
        %% Get all project apps
        Apps = case rebar_state:current_app(State) of
            undefined ->
                %% Compiling all apps (umbrella or top-level)
                rebar_state:project_apps(State);
            AppInfo ->
                %% Compiling single app (via hook)
                [AppInfo]
        end,

        ?INFO("Compiling ~p LFE application(s)", [length(Apps)]),

        %% Compile each app
        lists:foreach(
            fun(AppInfo) ->
                compile_app(AppInfo, State)
            end,
            Apps
        ),

        {ok, State}
    catch
        throw:{error, Reason} ->
            {error, format_error(Reason)};
        error:Reason:Stack ->
            ?ERROR("Compilation failed with error: ~p", [Reason]),
            ?DEBUG("Stack trace: ~p", [Stack]),
            {error, format_error({compilation_error, Reason})}
    end.

-spec format_error(term()) -> string().
format_error({compilation_failed, Count}) ->
    lists:flatten(io_lib:format("Compilation failed for ~p file(s)", [Count]));
format_error({compilation_error, Reason}) ->
    lists:flatten(io_lib:format("Compilation failed: ~p", [Reason]));
format_error({package_error, Reason}) ->
    lists:flatten(io_lib:format("Package preparation failed: ~p", [Reason]));
format_error({first_file_error, Reason}) ->
    lists:flatten(io_lib:format("Invalid lfe_first_files configuration: ~tp", [Reason]));
format_error(Reason) ->
    lists:flatten(io_lib:format("~p", [Reason])).

%%====================================================================
%% Internal functions
%%====================================================================

-spec compile_app(rebar_app_info:t(), rebar_state:t()) -> ok.
compile_app(AppInfo, State) ->
    AppName = rebar_app_info:name(AppInfo),
    ?DEBUG("Compiling LFE app: ~ts", [AppName]),

    %% Ensure the .app.src is compiled to .app first
    rebar_otp_app:compile(State, AppInfo),

    %% Get source directories
    SrcDirs = r3lfe_config:get_src_dirs(AppInfo),
    OutDir = r3lfe_config:get_out_dir(AppInfo),

    %% Ensure output directory exists
    ok = r3lfe_paths:ensure_dir(OutDir),

    %% Add app's ebin to code path so include-lib can find it
    %% This must be done AFTER rebar_otp_app:compile creates the .app file
    _ = code:add_patha(OutDir),

    %% Ensure all dependency applications are loaded
    %% This is critical for include-lib to work (it uses code:lib_dir/1)
    ensure_dep_apps_loaded(State),

    %% Discover all LFE files, preserving which source directory each came from
    AllFilesWithSrcDirs = lists:flatmap(
        fun(SrcDir) ->
            Files = r3lfe_package:discover_files(SrcDir),
            %% Tag each file with its source directory
            [{File, SrcDir} || File <- Files]
        end,
        SrcDirs
    ),

    %% Resolve first files against the complete discovered source set before
    %% package identity validation or any compile worker can run.
    ResolvedFirstFiles = case r3lfe_config:resolve_first_files_in_app(
        AppInfo, AllFilesWithSrcDirs
    ) of
        {ok, FirstFiles} -> FirstFiles;
        {error, FirstFileReason} ->
            throw({error, {first_file_error, FirstFileReason}})
    end,

    case AllFilesWithSrcDirs of
        [] ->
            ?DEBUG("No LFE files found in ~ts", [AppName]),
            ok;
        _ ->
            ?DEBUG("Found ~p LFE files in ~ts", [length(AllFilesWithSrcDirs), AppName]),

            %% Validate the complete path-derived mapping before selecting a
            %% compilation path. Flat-only projects can also contain identity
            %% collisions across configured source directories.
            case r3lfe_package:prepare_packages(AllFilesWithSrcDirs) of
                {ok, _PackageInfos} ->
                    ok;
                {error, Reason} ->
                    throw({error, {package_error, Reason}})
            end,

            %% Check if we have any nested files (packages)
            HasPackages = lists:any(
                fun({File, SrcDir}) ->
                    r3lfe_package:is_nested_file(File, SrcDir)
                end,
                AllFilesWithSrcDirs
            ),

            case HasPackages of
                true ->
                    %% Use manual compilation with package transformation
                    ?DEBUG("Found nested packages, using manual compilation", []),
                    compile_with_packages(AllFilesWithSrcDirs, ResolvedFirstFiles,
                                          AppInfo, State);
                false ->
                    %% Use rebar3's incremental compilation infrastructure
                    ?DEBUG("No packages found, using rebar3 incremental compilation", []),
                    compile_with_rebar3(AppInfo)
            end
    end.

%% @doc Compile using rebar3's infrastructure for incremental builds
-spec compile_with_rebar3(rebar_app_info:t()) -> ok.
compile_with_rebar3(AppInfo) ->
    try
        %% Use rebar3's compiler infrastructure
        %% This gives us incremental builds, DAG tracking, and proper dependency management
        rebar_compiler:compile_all([r3lfe_compiler_mod], AppInfo),
        ok
    catch
        error:{badmatch, {error, _}} = Error ->
            ?ERROR("Compilation failed: ~p", [Error]),
            throw({error, compilation_failed});
        error:Error:Stack ->
            ?ERROR("Compilation failed: ~p", [Error]),
            ?DEBUG("Stack trace: ~p", [Stack]),
            throw({error, compilation_failed})
    end.

%% @doc Compile a mixed flat/nested project through the manual package flow.
-spec compile_with_packages([{file:filename(), file:filename()}],
                           [file:filename()], rebar_app_info:t(), rebar_state:t()) -> ok.
compile_with_packages(AllFilesWithSrcDirs, FirstFiles, AppInfo, State) ->
    compile_files(AllFilesWithSrcDirs, FirstFiles, AppInfo, State).

-spec compile_files([{file:filename(), file:filename()}],
                    [file:filename()], rebar_app_info:t(), rebar_state:t()) -> ok.
compile_files(AllFilesWithSrcDirs, FirstFiles, AppInfo, State) ->
    %% Compile originals so source locations and relative includes stay intact.
    FilesToCompile = AllFilesWithSrcDirs,

    %% Keep selected originals in the user's configured sequence.
    First = lists:flatmap(
        fun(File) ->
            case lists:keyfind(File, 1, FilesToCompile) of
                false -> [];
                FirstTag -> [FirstTag]
            end
        end,
        FirstFiles
    ),
    Rest = [Pair || Pair = {File, _} <- FilesToCompile,
                    not lists:member(File, FirstFiles)],

    %% Compile in order: first files, then rest
    OrderedFiles = First ++ Rest,

    %% Get compiler options
    LfeOpts = r3lfe_config:get_lfe_opts(AppInfo),
    OutDir = r3lfe_config:get_out_dir(AppInfo),

    %% Add include directories to compiler options
    IncludeDirs = r3lfe_config:get_include_dirs(AppInfo),
    
    %% ALSO add all dependency include directories
    %% This is critical for include-lib to work with test dependencies like ltest
    DepIncludeDirs = get_dep_include_dirs(State),
    
    %% Add the PARENT of the app dir so that self-referencing
    %% (include-lib "app/include/foo.hrl") resolves via LFE's path-first
    %% search even when the app is not yet staged in _build (code:lib_dir/1
    %% only works after rebar has created the app-dir symlinks). This
    %% mirrors epp/rebar3 behaviour for erlc self-includes.
    AppParentDir = filename:dirname(rebar_app_info:dir(AppInfo)),

    AppDir = rebar_app_info:dir(AppInfo),
    AllIncludeDirs = r3lfe_config:normalize_include_dirs(
        AppDir, IncludeDirs ++ DepIncludeDirs ++ [AppParentDir]
    ),
    IncludeOpts = [{i, Dir} || Dir <- AllIncludeDirs],
    FinalOpts = LfeOpts ++ IncludeOpts,

    ScanIncludeDirs = r3lfe_config:normalize_include_dirs(
        AppDir, [Dir || {i, Dir} <- LfeOpts] ++ AllIncludeDirs),

    %% The mixed path keeps its own persisted graph and label. It shares the
    %% same scanner, snapshots and real worker outputs as the native path.
    CacheRoot = rebar_app_info:out_dir(AppInfo),
    DagLabel = "lfe_manual",
    G = rebar_compiler_dag:init(CacheRoot, r3lfe_compiler_mod, DagLabel, []),
    try
        %% Load the owning compiler before the scanner invokes its lexer.
        _ = r3lfe_compiler_mod:context(AppInfo),
        SourceFiles = [File || {File, _SrcDir} <- OrderedFiles],
        Closures = [{File, r3lfe_compiler_mod:closure_for_app(File, AppInfo, ScanIncludeDirs)}
                    || File <- SourceFiles],
        PreviousInputs = [{File, r3lfe_incremental:recorded_inputs(G, File, CacheRoot)}
                          || File <- SourceFiles],
        ok = r3lfe_compiler_mod:prepare_manual_dag(G, SourceFiles, AppInfo, ScanIncludeDirs),
        FingerprintContext = r3lfe_compiler_mod:compiler_context(AppInfo),
        SnapshotInfo = [{File, Closure, source_stamp(G, File),
                         proplists:get_value(File, PreviousInputs, []),
                         r3lfe_incremental:options_fingerprint(
                             File, OutDir, FinalOpts, FingerprintContext)}
                        || {File, Closure} <- Closures],
        Needed = [File || {File, Closure, Stamp, _PreviousInputs, Fingerprint} <- SnapshotInfo,
                           not r3lfe_incremental:fresh(
                               G, File, CacheRoot, OutDir, Closure, Stamp, Fingerprint)],
        Selected = [Pair || Pair = {File, _} <- OrderedFiles, lists:member(File, Needed)],
        {FirstSelected, RestSelected} = lists:partition(
            fun(Pair) -> lists:member(Pair, First) end,
            Selected),
        SelectedOrdered = FirstSelected ++ RestSelected,

        %% Progress and compilation retain the existing first-files ordering.
        Progress = r3lfe_progress:init(length(SelectedOrdered)),
        r3lfe_progress:report_start(length(SelectedOrdered), AppInfo),

        {_FinalProgress, Results} = lists:foldl(
            fun({File, _SrcDir}, {Prog, Acc}) ->
                {_, Closure, Stamp, LastSuccessfulInputs, Fingerprint} =
                    lists:keyfind(File, 1, SnapshotInfo),
                TrackOpts = #{closure => Closure, cache_root => CacheRoot,
                              success_stamp => Stamp,
                              last_successful_inputs => LastSuccessfulInputs,
                              fingerprint_context => FingerprintContext,
                              expected_fingerprint => Fingerprint},
                Result0 = r3lfe_compile_worker:compile_file_tracked(
                    File, OutDir, FinalOpts, TrackOpts),
                Result = case Result0 of
                    {tracked, Tracked, Warnings} ->
                        [rebar_compiler_dag:store_artifact(G, S, T, M) || {S, T, M} <- Tracked],
                        case Warnings of [] -> ok; _ -> {ok, Warnings} end;
                    Error -> Error
                end,
                NewProg = r3lfe_progress:report_file(Prog),
                {NewProg, [Result | Acc]}
            end,
            {Progress, []},
            SelectedOrdered
        ),

        r3lfe_progress:report_complete(Progress),

        Errors = [R || R <- Results, is_tuple(R), element(1, R) =:= error],

        case Errors of
            [] ->
                ok = rebar_compiler_dag:maybe_store(G, CacheRoot, r3lfe_compiler_mod, DagLabel, []),
                ok;
            _ -> throw({error, {compilation_failed, length(Errors)}})
        end
    after
        rebar_compiler_dag:terminate(G)
    end.

source_stamp(G, Source) ->
    case digraph:vertex(G, Source) of
        {Source, Stamp} -> Stamp;
        false -> 0
    end.

%% @doc Get include directories from all dependencies
%% This allows include-lib directives to find files in dependency include dirs
-spec get_dep_include_dirs(rebar_state:t()) -> [file:filename()].
get_dep_include_dirs(State) ->
    %% Get all dependencies (includes both regular deps and test profile deps)
    AllDeps = rebar_state:all_deps(State),
    
    lists:flatmap(
        fun(DepAppInfo) ->
            DepDir = rebar_app_info:dir(DepAppInfo),
            IncludeDir = filename:join(DepDir, "include"),
            case filelib:is_dir(IncludeDir) of
                true -> 
                    ?DEBUG("Adding dependency include dir: ~ts", [IncludeDir]),
                    [IncludeDir];
                false -> 
                    []
            end
        end,
        AllDeps
    ).

%% @doc Ensure all dependency applications are available for include-lib
%% This adds dependency ebin directories to the code path so code:lib_dir/1 works
-spec ensure_dep_apps_loaded(rebar_state:t()) -> ok.
ensure_dep_apps_loaded(State) ->
    AllDeps = rebar_state:all_deps(State),

    lists:foreach(
        fun(DepAppInfo) ->
            AppName = rebar_app_info:name(DepAppInfo),
            EbinDir = rebar_app_info:ebin_dir(DepAppInfo),

            %% Only try to add the path if the directory actually exists
            %% Dependencies may not be compiled yet, and that's OK
            case filelib:is_dir(EbinDir) of
                true ->
                    %% Add to code path - this is what code:lib_dir/1 uses
                    case code:add_patha(EbinDir) of
                        true ->
                            ?DEBUG("Added to code path: ~ts", [EbinDir]);
                        {error, bad_directory} ->
                            ?WARN("Bad directory for ~ts: ~ts", [AppName, EbinDir])
                    end,

                    %% Try to load the application if .app file exists
                    %% This is optional - code:lib_dir/1 works with just the code path
                    AppNameAtom = case is_binary(AppName) of
                        true -> binary_to_atom(AppName, utf8);
                        false -> AppName
                    end,

                    case application:load(AppNameAtom) of
                        ok ->
                            ?DEBUG("Loaded application: ~ts", [AppName]);
                        {error, {already_loaded, _}} ->
                            ?DEBUG("Application already loaded: ~ts", [AppName]);
                        {error, _Reason} ->
                            %% This is OK - as long as the path is set, include-lib will work
                            ?DEBUG("Could not load ~ts (path is set, include-lib should still work)",
                                   [AppName])
                    end;
                false ->
                    %% Ebin dir doesn't exist yet - dependency not compiled
                    %% This is normal during the first compile when dependencies
                    %% are being compiled in dependency order
                    ?DEBUG("Ebin directory does not exist for ~ts (not compiled yet): ~ts",
                           [AppName, EbinDir])
            end
        end,
        AllDeps
    ),
    ok.

-spec info(string()) -> iolist().
info(Description) ->
    io_lib:format(
        "~n~ts~n"
        "~n"
        "Compiles all LFE source files in the project. Supports:~n"
        "  - Flat module structure (src/*.lfe)~n"
        "  - Nested packages (src/my/package/*.lfe)~n"
        "  - Mixed structures~n"
        "  - Header file dependency tracking~n"
        "  - Incremental compilation~n"
        "~n"
        "LFE compiler options can be specified via 'lfe_opts' or 'erl_opts'~n"
        "in rebar.config.~n"
        "~n"
        "Source directories can be configured via:~n"
        "  {erl_opts, [{src_dirs, [\"src\", \"test\"]}]}.~n",
        [Description]
    ).
