-module(r3lfe_compiler_mod).
-behaviour(rebar_compiler).

%% rebar_compiler callbacks
-export([
    context/1,
    needed_files/4,
    dependencies/3,
    dependencies/4,
    compile/4,
    compile_and_track/4,
    clean/2,
    format_error/1
]).

%% Exported for testing
-export([
    needs_compilation/3,
    source_to_target/2,
    check_dependencies_newer/3,
    prepare_manual_dag/3,
    prepare_manual_dag/4,
    closure_for_app/2,
    closure_for_app/3
]).

-include("r3lfe.hrl").

%%====================================================================
%% rebar_compiler callbacks
%%====================================================================

%% @doc Define the compiler context
-spec context(rebar_app_info:t()) -> #{
    src_dirs => [file:filename()],
    include_dirs => [file:filename()],
    src_ext => string(),
    out_mappings => [{string(), file:filename()}],
    dependencies_opts => map()
}.
context(AppInfo) ->
    SrcDirs = r3lfe_config:get_src_dirs(AppInfo),
    IncludeDirs = r3lfe_config:get_include_dirs(AppInfo),
    OutDir = r3lfe_config:get_out_dir(AppInfo),
    ok = ensure_lfe_compiler(OutDir),

    %% Get merged LFE compiler options
    LfeOpts = r3lfe_config:get_lfe_opts(AppInfo),

    %% Store AppInfo in process dictionary so compile/4 can access it
    %% This is necessary because rebar3's compiler interface doesn't provide
    %% a way to pass custom data from context/1 to compile/4
    AppName = rebar_app_info:name(AppInfo),
    put({r3lfe_app_info, AppName}, AppInfo),
    %% Also stash in persistent_term: rebar_compiler runs compile/4 in
    %% rebar_parallel worker processes, so the process dictionary set here
    %% is not visible there. (Note rebar_app_info:name/1 is a binary.)
    persistent_term:put({r3lfe_app_info, AppName}, AppInfo),

    ?DEBUG("Compiler context for ~s:", [AppName]),
    ?DEBUG("  Source dirs: ~p", [SrcDirs]),
    ?DEBUG("  Include dirs: ~p", [IncludeDirs]),
    ?DEBUG("  Output dir: ~s", [OutDir]),
    ?DEBUG("  LFE options: ~p", [LfeOpts]),

    #{
        src_dirs => SrcDirs,
        include_dirs => IncludeDirs,
        src_ext => ?LFE_SRC_EXTENSION,
        out_mappings => [{?BEAM_EXTENSION, OutDir},
                         {r3lfe_incremental:artifact_ext(),
                          filename:join([rebar_dir:local_cache_dir(rebar_app_info:out_dir(AppInfo)), "r3lfe"])}],
        dependencies_opts => #{app_info => AppInfo,
                               include_dirs => compiler_include_dirs(AppInfo)}
    }.

%% @doc Extract dependencies from a source file
%% This is called by rebar3's DAG builder for each source file
-spec dependencies(file:filename(), file:filename(), [file:filename()]) ->
    [file:filename()].
dependencies(Source, SourceDir, IncludeDirs) ->
    ?DEBUG("Scanning dependencies for: ~s", [Source]),
    ?DEBUG("  Source dir: ~s", [SourceDir]),
    ?DEBUG("  Include dirs: ~p", [IncludeDirs]),

    %% AppDir is the parent of the source directory
    %% SourceDir is typically AppDir/src, so we need to go up one level
    AppDir = filename:dirname(SourceDir),

    %% Use our dependency scanner with explicit include dirs
    Closure = r3lfe_dependency_scanner:scan_closure(
        Source, AppDir, IncludeDirs, #{cache => false}),
    Deps = case maps:get(status, Closure) of
        complete -> lists:delete(filename:absname(Source), maps:get(files, Closure));
        conservative -> []
    end,

    ?DEBUG("Found ~p dependencies for ~s", [length(Deps), Source]),

    Deps.

dependencies(Source, _SourceDir, _IncludeDirs, #{app_info := AppInfo,
                                                 include_dirs := ExtraDirs}) ->
    Closure = r3lfe_dependency_scanner:scan_closure(
        Source, rebar_app_info:dir(AppInfo), ExtraDirs, #{cache => false}),
    case maps:get(status, Closure) of
        complete -> lists:delete(filename:absname(Source), maps:get(files, Closure));
        conservative -> []
    end;
dependencies(Source, _SourceDir, _IncludeDirs, AppInfo) ->
    dependencies(Source, undefined, [],
        #{app_info => AppInfo, include_dirs => compiler_include_dirs(AppInfo)}).

%% @doc Determine which files need compilation
%% This uses the DAG (Directed Acyclic Graph) built by rebar3 to determine
%% which files are stale based on timestamps of sources and their dependencies
-spec needed_files(
    rebar_digraph:t(),
    [file:filename()],
    [{string(), file:filename()}],
    rebar_app_info:t()
) -> {{[file:filename()], term()}, {{[file:filename()], [file:filename()]}, term()}}.
needed_files(G, FoundFiles, _OutMappings, AppInfo) ->
    ?DEBUG("Checking which files need compilation...", []),

    %% Get first files that must be compiled before others
    FirstFiles = r3lfe_config:get_first_files(AppInfo),

    CacheRoot = rebar_app_info:out_dir(AppInfo),
    Closures = [{Source, closure_for_app(Source, AppInfo)} || Source <- FoundFiles],
    ok = prepare_manual_dag(G, FoundFiles, AppInfo),
    NeededFiles = [Source || {Source, Closure} <- Closures,
                             not r3lfe_incremental:fresh(G, Source, CacheRoot, Closure)],
    SnapshotOpts = [{r3lfe_snapshot, Source, Closure} ||
                    {Source, Closure} <- Closures],

    ?DEBUG("Files needing compilation: ~p", [length(NeededFiles)]),

    %% Separate first files from regular files
    {FirstNeeded, RestNeeded} = lists:partition(
        fun(File) -> lists:member(File, FirstFiles) end,
        NeededFiles
    ),

    %% Return format: {{Sequential, Opts}, {{Sequential, Parallel}, Opts}}
    %% FirstNeeded must be compiled sequentially first
    %% RestNeeded can potentially be compiled in parallel (Phase 3)
    {{FirstNeeded, SnapshotOpts}, {{[], RestNeeded}, SnapshotOpts}}.

%% @doc Compile a source file
%% This is called by rebar3 for each file that needs compilation
-spec compile(file:filename(), [{string(), file:filename()}],
              rebar_dict:t(), list()) ->
    ok | {ok, [string()]} | {error, [string()], [string()]}.
compile(Source, OutMappings, Dict, Opts) ->
    case compile_tracked(Source, OutMappings, Dict, Opts) of
        {ok, _Tracked, []} -> ok;
        {ok, _Tracked, Warnings} -> {ok, Warnings};
        {error, Errors, Warnings} -> {error, Errors, Warnings}
    end.

compile_and_track(Source, OutMappings, Dict, Opts) ->
    compile_tracked(Source, OutMappings, Dict, Opts).

compile_tracked(Source, OutMappings, _Dict, Opts) ->
    %% Extract output directory from mappings
    OutDir = case OutMappings of
        [{_Ext, Dir} | _] -> Dir;
        [] -> "ebin"  % Fallback
    end,

    %% Make sure the LFE compiler library is loadable in THIS process.
    %% rebar3_lfe depends on lfe as a library, but that guarantee breaks
    %% when a _checkouts/lfe shadows the plugin's lfe dep, and newer rebar3
    %% does not put built-dep ebins on the VM code path during compilation.
    ok = ensure_lfe_compiler(OutDir),

    %% Try to get AppInfo stashed by context/1. Note: compile/4 runs in a
    %% rebar_parallel worker process, so use persistent_term (the process
    %% dictionary from context/1 is invisible here). Keys are binaries
    %% (rebar_app_info:name/1); get_app_name_from_path returns an atom.
    AppName = get_app_name_from_path(Source, OutDir),
    AppInfo = case AppName of
        undefined -> undefined;
        Name ->
            Key = {r3lfe_app_info, atom_to_binary(Name, utf8)},
            try persistent_term:get(Key)
            catch error:badarg -> undefined
            end
    end,

    %% Get merged LFE compiler options
    %% These include defaults, erl_opts, and lfe_opts
    BaseLfeOpts = case AppInfo of
        undefined ->
            %% Fallback: try to get from Opts, or use defaults
            case lists:keyfind(lfe_opts, 1, Opts) of
                {lfe_opts, LfeOpts} -> LfeOpts;
                false -> ?DEFAULT_LFE_OPTS
            end;
        _ ->
            %% Get properly merged options from config
            r3lfe_config:get_lfe_opts(AppInfo)
    end,

    %% Get include directories from AppInfo. NOTE: rebar_compiler does not
    %% pass the context map from context/1 into compile/4, so looking for
    %% include_dirs in Opts always failed and the LFE compiler ran with an
    %% empty include path -- self (include-lib "app/include/f.hrl") then
    %% depended entirely on the code:lib_dir/1 fallback, which only works
    %% once the app has been staged in _build. Resolve include dirs from
    %% AppInfo directly, and add the app dir's PARENT so self-references
    %% resolve via path search regardless of _build staging (mirrors
    %% epp/rebar3 behaviour for erlc).
    IncludeDirs = case AppInfo of
        undefined ->
            %% AppInfo unavailable (context/1 pdict does not reach this
            %% process). Derive the app dir from the source path:
            %% <appdir>/src/foo.lfe -> <appdir>.
            AppDir0 = filename:dirname(filename:dirname(filename:absname(Source))),
            [filename:join(AppDir0, "include"), AppDir0,
             filename:dirname(AppDir0)];
        _ ->
            AppDir = rebar_app_info:dir(AppInfo),
            r3lfe_config:normalize_include_dirs(
                AppDir,
                r3lfe_config:get_include_dirs(AppInfo) ++
                    [filename:dirname(AppDir)]
            )
    end,
    IncludeOpts = [{i, Dir} || Dir <- IncludeDirs],
    FinalOpts = BaseLfeOpts ++ IncludeOpts,

    ?DEBUG("Compiling ~s with options: ~p", [Source, FinalOpts]),

    %% Compile the file
    case r3lfe_compile_worker:compile_file_tracked(Source, OutDir, FinalOpts, #{}) of
        {ok, Outputs, Warnings} ->
            Closure = closure_for(Source, AppInfo, Opts),
            case Closure of
                #{status := complete, snapshot := Snapshot} ->
                    CacheRoot = case AppInfo of
                        undefined -> filename:dirname(OutDir);
                        _ -> rebar_app_info:out_dir(AppInfo)
                    end,
                    case r3lfe_incremental:track_success(Source, CacheRoot, Snapshot, Outputs) of
                        {ok, Tracked} ->
                            %% Retained only for legacy API compatibility; freshness
                            %% is derived from the native graph and input snapshots.
                            r3lfe_compile_opts:save_opts_hash(Source, BaseLfeOpts),
                            case Warnings of
                                [] -> {ok, Tracked, []};
                                _ -> {ok, Tracked, format_diagnostics(Warnings)}
                            end;
                        {error, Reason} ->
                            {error, [{Source, [{0, ?MODULE, Reason}]}], []}
                    end;
                #{status := conservative} ->
                    {ok, Tracked} = r3lfe_incremental:track_conservative(Source, Outputs),
                    {ok, Tracked, format_diagnostics(Warnings)};
                _ -> {error, [{Source, [{0, ?MODULE, unresolved_include}]}], []}
            end;
        {error, Errors, Warnings} ->
            %% Format both errors and warnings
            ErrorStrs = format_diagnostics(Errors),
            WarningStrs = format_diagnostics(Warnings),
            {error, ErrorStrs, WarningStrs}
    end.

closure_for(Source, undefined, Opts) ->
    case lists:keyfind(Source, 2, Opts) of
        {r3lfe_snapshot, Source, Closure} -> Closure;
        false ->
            AppDir = filename:dirname(filename:dirname(filename:absname(Source))),
            r3lfe_dependency_scanner:scan_closure(Source, AppDir,
                [filename:join(AppDir, "include"), AppDir, filename:dirname(AppDir)], #{cache => false})
    end;
closure_for(Source, AppInfo, Opts) ->
    case lists:keyfind(Source, 2, Opts) of
        {r3lfe_snapshot, Source, Closure} -> Closure;
        false -> r3lfe_dependency_scanner:scan_closure(Source,
            rebar_app_info:dir(AppInfo), compiler_include_dirs(AppInfo), #{cache => false})
    end.

closure_for_app(Source, AppInfo) ->
    closure_for_app(Source, AppInfo, compiler_include_dirs(AppInfo)).
closure_for_app(Source, AppInfo, IncludeDirs) ->
    r3lfe_dependency_scanner:scan_closure(Source,
        rebar_app_info:dir(AppInfo), IncludeDirs, #{cache => false}).

prepare_manual_dag(G, Sources, AppInfo) ->
    prepare_manual_dag(G, Sources, AppInfo, compiler_include_dirs(AppInfo)).
prepare_manual_dag(G, Sources, AppInfo, IncludeDirs) ->
    [reset_source_label(G, Source) || Source <- Sources],
    digraph:add_vertex(G, '$r3_dirty_bit', true),
    AppDir = rebar_app_info:dir(AppInfo),
    Ctx = context(AppInfo),
    InDirs = maps:get(src_dirs, Ctx) ++ maps:get(include_dirs, Ctx),
    DepOpts = #{app_info => AppInfo, include_dirs => IncludeDirs},
    ok = rebar_compiler_dag:populate_sources(G, ?MODULE, InDirs, Sources, DepOpts),
    refresh_lfe_headers(G, Sources),
    ok = rebar_compiler_dag:populate_deps(
        G, ?LFE_SRC_EXTENSION,
        [?BEAM_EXTENSION, r3lfe_incremental:artifact_ext()]),
    rebar_compiler_dag:propagate_stamps(G).

compiler_include_dirs(AppInfo) ->
    AppDir = rebar_app_info:dir(AppInfo),
    Direct = [Dir || {i, Dir} <- r3lfe_config:get_lfe_opts(AppInfo)],
    r3lfe_config:normalize_include_dirs(AppDir,
        Direct ++ r3lfe_config:get_include_dirs(AppInfo) ++ [filename:dirname(AppDir)]).

reset_source_label(G, Source) ->
    case digraph:vertex(G, Source) of
        false -> ok;
        {_Vertex, _Label} -> digraph:add_vertex(G, Source, 0), ok
    end.

refresh_lfe_headers(G, Sources) ->
    SourceSet = sets:from_list([filename:absname(S) || S <- Sources]),
    lists:foreach(fun(Path) ->
        case {filename:extension(Path), sets:is_element(filename:absname(Path), SourceSet),
              digraph:vertex(G, Path), filelib:last_modified(Path)} of
            {?LFE_SRC_EXTENSION, false, {Path, Old}, 0} when Old =/= 0 ->
                digraph:add_vertex(G, Path, 0), digraph:add_vertex(G, '$r3_dirty_bit', true);
            {?LFE_SRC_EXTENSION, false, {Path, Old}, Modified} when Modified =/= 0, Old =/= Modified ->
                digraph:add_vertex(G, Path, Modified), digraph:add_vertex(G, '$r3_dirty_bit', true);
            _ -> ok
        end
    end, digraph:vertices(G)),
    ok.

%% @doc Clean compiled files
%% NOTE: Files parameter contains SOURCE files (.lfe), but we need to delete
%% the corresponding compiled .beam files, not the sources!
-spec clean([file:filename()], rebar_app_info:t()) -> ok.
clean(Files, AppInfo) ->
    OutDir = r3lfe_config:get_out_dir(AppInfo),
    CacheRoot = rebar_app_info:out_dir(AppInfo),
    lists:foreach(
        fun(SourceFile) ->
            %% Convert source file to corresponding beam file
            BaseName = filename:basename(SourceFile, ?LFE_SRC_EXTENSION),
            BeamFile = filename:join(OutDir, BaseName ++ ?BEAM_EXTENSION),

            case r3lfe_incremental:clean_source(SourceFile, CacheRoot) of
                {ok, Outputs} ->
                    ?DEBUG("Deleted tracked outputs for ~s: ~p", [SourceFile, Outputs]),
                    ok;
                not_found ->
                    case file:delete(BeamFile) of
                        ok -> ?DEBUG("Deleted: ~s", [BeamFile]), ok;
                        {error, enoent} -> ok;
                        {error, Reason} -> ?WARN("Failed to delete ~s: ~p", [BeamFile, Reason])
                    end;
                {error, Reason} ->
                    ?WARN("Could not trust completion record for ~s: ~p", [SourceFile, Reason]),
                    ok
            end
        end,
        Files
    ),
    ok.

%% @doc Add format_error/1 callback for provider-level errors
-spec format_error(term()) -> [byte() | [term()]].
format_error(Reason) ->
    r3lfe_compile_worker:format_error(Reason).

%%====================================================================
%% Internal functions
%%====================================================================

%% @doc Format error/warning tuples into human-readable strings
-spec format_diagnostics([{file:filename(), [{integer(), module(), term()}]}]) ->
    [string()].
format_diagnostics(Diagnostics) ->
    lists:flatmap(
        fun({File, Items}) ->
            [format_diagnostic_item(File, Line, Module, Desc)
             || {Line, Module, Desc} <- Items]
        end,
        Diagnostics
    ).

%% @doc Format a single diagnostic item
-spec format_diagnostic_item(file:filename(), integer(), module(), term()) ->
    string().
format_diagnostic_item(File, Line, Module, Description) ->
    %% Try to use the module's format_error if available
    Message = try
        Module:format_error(Description)
    catch
        _:_ ->
            %% Fallback to term formatting
            io_lib:format("~p", [Description])
    end,

    %% Format as: "file.lfe:123: error message"
    lists:flatten(io_lib:format("~s:~p: ~s", [File, Line, Message])).

%% @doc Check if a source file needs compilation based on DAG
-spec needs_compilation(
    rebar_digraph:t(),
    file:filename(),
    [{string(), file:filename()}]
) -> boolean().
needs_compilation(G, Source, OutMappings) ->
    %% Determine target file path
    Target = source_to_target(Source, OutMappings),

    case filelib:last_modified(Target) of
        0 ->
            %% Target doesn't exist, must compile
            ?DEBUG("~s needs compilation: target does not exist", [Source]),
            true;
        TargetTime ->
            %% Check if source is newer
            SourceTime = filelib:last_modified(Source),

            if
                SourceTime > TargetTime ->
                    ?DEBUG("~s needs compilation: source is newer", [Source]),
                    true;
                true ->
                    %% Check if any dependencies are newer
                    check_dependencies_newer(G, Source, TargetTime)
            end
    end.

%% @doc Check if any dependencies are newer than the target
-spec check_dependencies_newer(
    rebar_digraph:t(),
    file:filename(),
    file:date_time()
) -> boolean().
check_dependencies_newer(G, Source, TargetTime) ->
    %% Get all dependencies from the DAG
    %% The DAG has vertices for all files (sources and headers)
    %% and edges representing dependencies

    case digraph:vertex(G, Source) of
        false ->
            %% Source not in graph (shouldn't happen)
            ?WARN("Source ~s not found in dependency graph", [Source]),
            false;
        {Source, _Label} ->
            %% Get outgoing edges (dependencies)
            OutEdges = digraph:out_edges(G, Source),

            %% Check each dependency
            lists:any(
                fun(Edge) ->
                    {_Edge, _From, Dependency, _EdgeLabel} = digraph:edge(G, Edge),

                    case filelib:last_modified(Dependency) of
                        0 ->
                            %% Dependency doesn't exist - trigger compilation
                            %% so we get proper error message
                            ?DEBUG("~s needs compilation: dependency ~s not found",
                                   [Source, Dependency]),
                            true;
                        DepTime when DepTime > TargetTime ->
                            ?DEBUG("~s needs compilation: dependency ~s is newer",
                                   [Source, Dependency]),
                            true;
                        _ ->
                            false
                    end
                end,
                OutEdges
            )
    end.

%% @doc Convert source file path to target (beam) file path
-spec source_to_target(
    file:filename_all(),
    [{string(), file:filename_all()}]
) -> file:filename_all().
source_to_target(Source, OutMappings) ->
    %% OutMappings is [{Extension, OutputDir}, ...]
    %% For LFE, it's [{".beam", "path/to/ebin"}]

    case OutMappings of
        [{_Ext, OutDir} | _] ->
            BaseName = filename:basename(Source, ?LFE_SRC_EXTENSION),
            filename:join(OutDir, BaseName ++ ?BEAM_EXTENSION);
        [] ->
            %% Shouldn't happen, but have a fallback
            filename:rootname(Source) ++ ?BEAM_EXTENSION
    end.

%% @doc Extract app name from source file path
%% Tries to determine which application a source file belongs to
-spec get_app_name_from_path(file:filename(), file:filename()) -> atom() | undefined.
%% @doc Ensure the LFE compiler modules are loadable in this process.
%% Probe candidate ebin dirs derived from OutDir
%% (_build/<profile>/lib/<app>/ebin), preferring checkouts -- matching
%% rebar3's own precedence -- then lib dirs, then the default profile.
-spec ensure_lfe_compiler(file:filename()) -> ok.
ensure_lfe_compiler(OutDir) ->
    case code:ensure_loaded(lfe_comp) of
        {module, _} -> ok;
        {error, _} ->
            LibDir = filename:dirname(filename:dirname(OutDir)),
            ProfileDir = filename:dirname(LibDir),
            BuildDir = filename:dirname(ProfileDir),
            ProjectRoot = filename:dirname(BuildDir),
            Candidates =
                [filename:join([ProfileDir, "checkouts", "lfe", "ebin"]),
                 filename:join([BuildDir, "default", "checkouts", "lfe", "ebin"]),
                 %% The checkout's own build output (make): rebar3 treats
                 %% checkout deps as project apps and compiles them AFTER
                 %% hex deps, so when a hex dep's .lfe sources compile
                 %% before the lfe checkout, the repo's ebin is the only
                 %% available bootstrap. Requires the checkout to be built
                 %% (make) -- and mind stale beams when switching branches.
                 filename:join([ProjectRoot, "_checkouts", "lfe", "ebin"]),
                 filename:join([LibDir, "lfe", "ebin"]),
                 filename:join([BuildDir, "default", "lib", "lfe", "ebin"]),
                 filename:join([BuildDir, "default", "plugins", "lfe", "ebin"])],
            Found = [D || D <- Candidates,
                          filelib:is_regular(filename:join(D, "lfe_comp.beam"))],
            case Found of
                [Dir | _] ->
                    true = code:add_patha(filename:absname(Dir)),
                    case code:ensure_loaded(lfe_comp) of
                        {module, _} ->
                            ?DEBUG("Loaded lfe_comp from ~s", [Dir]),
                            ok;
                        {error, Why} ->
                            ?ERROR("Cannot load lfe_comp from ~s: ~p", [Dir, Why]),
                            {error, {cannot_load_lfe_comp, Why}}
                    end;
                [] ->
                    ?ERROR("LFE compiler (lfe_comp) not found; searched: ~p",
                           [Candidates]),
                    {error, {lfe_comp_not_found, Candidates}}
            end
    end.

get_app_name_from_path(_Source, OutDir) ->
    %% OutDir is typically something like:
    %% /path/to/project/_build/default/lib/appname/ebin
    %% or /path/to/project/ebin
    %% Extract the app name from the path
    Parts = filename:split(OutDir),
    case lists:reverse(Parts) of
        ["ebin" | Rest] ->
            case Rest of
                [AppNameStr | _] ->
                    %% Convert to atom for process dictionary lookup
                    try list_to_existing_atom(AppNameStr)
                    catch error:badarg -> list_to_atom(AppNameStr)
                    end;
                [] -> undefined
            end;
        _ -> undefined
    end.
