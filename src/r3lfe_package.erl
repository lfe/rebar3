-module(r3lfe_package).

%% API exports
-export([
    discover_files/1,
    prepare_packages/1,
    cleanup_packages/1,
    is_package_file/1,
    package_to_module_name/2
]).

%% For testing
-export([
    calculate_module_name/2,
    is_nested_file/2,
    validate_module_name/1
]).

-include("r3lfe.hrl").

-type package_info() :: #{
    source_file := file:filename(),      % Original source file
    module_name := string(),             % Calculated module name
    source_dir := file:filename()        % Base source directory
}.

-export_type([package_info/0]).

%%====================================================================
%% API functions
%%====================================================================

%% @doc Discover all LFE files including those in subdirectories
-spec discover_files(file:filename()) -> [file:filename()].
discover_files(SourceDir) ->
    case filelib:is_dir(SourceDir) of
        true ->
            discover_files_recursive(SourceDir, SourceDir);
        false ->
            ?WARN("Source directory does not exist: ~s", [SourceDir]),
            []
    end.

%% @doc Prepare package files for compilation
%% Accepts list of {File, SourceDir} tuples
%% Validates the complete path-derived mapping without changing files.
%% Returns metadata for nested files used by the manual compile path.
-spec prepare_packages([{file:filename(), file:filename()}]) -> 
    {ok, [package_info()]} | {error, term()}.
prepare_packages(FilesWithSrcDirs) ->
    ?DEBUG("Preflighting ~p LFE source files", [length(FilesWithSrcDirs)]),
    UniqueFiles = lists:usort(FilesWithSrcDirs),
    case preflight_packages(UniqueFiles, #{}) of
        {ok, _Modules} ->
            NestedFiles = [
                {File, SourceDir}
                || {File, SourceDir} <- UniqueFiles,
                   is_nested_file(File, SourceDir)
            ],
            {ok, [package_info(File, SourceDir) ||
                     {File, SourceDir} <- NestedFiles]};
        {error, _} = Error -> Error
    end.

%% @doc Compatibility cleanup boundary. Package metadata never owns files.
-spec cleanup_packages([package_info()]) -> ok.
cleanup_packages(_PackageInfos) ->
    ok.

%% @doc Check if a file is a package file (nested in subdirectory)
-spec is_package_file(file:filename()) -> boolean().
is_package_file(File) ->
    %% For backward compatibility - assume parent directory is source dir
    SourceDir = filename:dirname(File),
    is_nested_file(File, SourceDir).

%% @doc Convert package file path to module name
-spec package_to_module_name(file:filename_all(), file:filename_all()) -> file:filename_all().
package_to_module_name(File, SourceDir) ->
    calculate_module_name(File, SourceDir).

%%====================================================================
%% Internal functions - Discovery
%%====================================================================

%% @doc Recursively discover all .lfe files with cycle detection
-spec discover_files_recursive(file:filename(), file:filename()) ->
    [file:filename()].
discover_files_recursive(CurrentDir, BaseDir) ->
    discover_files_recursive(CurrentDir, BaseDir, sets:new([{version, 2}])).

%% @doc Recursively discover files with visited set tracking to prevent infinite loops
-spec discover_files_recursive(file:filename(), file:filename(), sets:set()) ->
    [file:filename()].
discover_files_recursive(CurrentDir, _BaseDir, Visited) ->
    %% Get canonical path to detect cycles (resolve symlinks)
    CanonicalDir = case file:read_link_all(CurrentDir) of
        {ok, Target} ->
            %% Symlink - resolve to absolute path
            case filename:pathtype(Target) of
                absolute -> Target;
                relative -> filename:absname(Target, filename:dirname(CurrentDir))
            end;
        {error, _} ->
            %% Not a symlink, use absolute path
            filename:absname(CurrentDir)
    end,

    %% Check if we've already visited this directory
    case sets:is_element(CanonicalDir, Visited) of
        true ->
            ?DEBUG("Skipping already-visited directory: ~s", [CanonicalDir]),
            [];
        false ->
            %% Mark as visited
            NewVisited = sets:add_element(CanonicalDir, Visited),

            %% Process directory
            case file:list_dir(CurrentDir) of
                {ok, Entries} ->
                    lists:flatmap(
                        fun(Entry) ->
                            Path = filename:join(CurrentDir, Entry),
                            case filelib:is_dir(Path) of
                                true ->
                                    %% Recurse with visited set
                                    discover_files_recursive(Path, CurrentDir, NewVisited);
                                false ->
                                    case filename:extension(Path) of
                                        ?LFE_SRC_EXTENSION ->
                                            [Path];
                                        _ ->
                                            []
                                    end
                            end
                        end,
                        Entries
                    );
                {error, Reason} ->
                    ?WARN("Could not list directory ~s: ~p", [CurrentDir, Reason]),
                    []
            end
    end.

%%====================================================================
%% Internal functions - Package preflight
%%====================================================================

-spec preflight_packages([{file:filename(), file:filename()}], map()) ->
    {ok, map()} | {error, term()}.
preflight_packages([], Modules) ->
    {ok, Modules};
preflight_packages([{SourceFile, SourceDir} | Rest], Modules) ->
    ModuleName = calculate_module_name(SourceFile, SourceDir),
    NameValidation = case is_nested_file(SourceFile, SourceDir) of
        true -> validate_module_name(ModuleName);
        false -> ok
    end,
    case NameValidation of
        ok ->
            case source_readable(SourceFile) of
                ok ->
                    SourceIdentity = filename:absname(SourceFile),
                    case maps:find(ModuleName, Modules) of
                        {ok, SourceIdentity} ->
                            preflight_packages(Rest, Modules);
                        {ok, OtherSource} ->
                            {error, {module_collision, ModuleName,
                                     OtherSource, SourceIdentity}};
                        error ->
                            preflight_packages(Rest,
                                               maps:put(ModuleName,
                                                        SourceIdentity,
                                                        Modules))
                    end;
                {error, Reason} ->
                    {error, {source_file_unavailable, SourceFile, Reason}}
            end;
        {error, Reason} ->
            {error, {invalid_module_name, ModuleName, SourceFile, Reason}}
    end.

-spec source_readable(file:filename()) -> ok | {error, term()}.
source_readable(SourceFile) ->
    case file:open(SourceFile, [read, raw, binary]) of
        {ok, IoDevice} ->
            file:close(IoDevice);
        {error, Reason} ->
            {error, Reason}
    end.

-spec package_info(file:filename(), file:filename()) -> package_info().
package_info(SourceFile, SourceDir) ->
    #{
        source_file => SourceFile,
        module_name => calculate_module_name(SourceFile, SourceDir),
        source_dir => SourceDir
    }.

%%====================================================================
%% Internal functions - Naming
%%====================================================================

%% @doc Calculate module name from file path and source directory
%% Examples:
%%   src/my/package.lfe -> my.package
%%   src/my/other/deep.lfe -> my.other.deep
%%   test/my-test.lfe -> my-test (flat)
-spec calculate_module_name(file:filename_all(), file:filename_all()) -> file:filename_all().
calculate_module_name(File, SourceDir) ->
    %% Get relative path from source directory
    AbsFile = filename:absname(File),
    AbsSourceDir = filename:absname(SourceDir),
    
    RelPath = case string:prefix(AbsFile, AbsSourceDir) of
        nomatch ->
            %% File not under source directory (shouldn't happen)
            ?WARN("File ~s not under source dir ~s", [File, SourceDir]),
            filename:basename(File, ?LFE_SRC_EXTENSION);
        "/" ++ Rest ->
            Rest;
        Rest ->
            Rest
    end,

    %% Remove .lfe extension
    WithoutExt = filename:rootname(RelPath, ?LFE_SRC_EXTENSION),

    %% Replace path separators with dots
    %% and normalize separators for cross-platform compatibility
    Normalized = re:replace(WithoutExt, "[/\\\\]+", ".",
                           [global, {return, list}]),

    Normalized.

%% @doc Check if a file is nested (not directly in source directory)
-spec is_nested_file(file:filename(), file:filename()) -> boolean().
is_nested_file(File, SourceDir) ->
    FileDir = filename:dirname(File),

    %% Compare normalized paths
    NormFileDir = filename:absname(FileDir),
    NormSourceDir = filename:absname(SourceDir),

    NormFileDir =/= NormSourceDir.

%% @doc Validate a module name
%% Module names must:
%% - Not be empty
%% - Not start with a dot
%% - Not end with a dot
%% - Not contain consecutive dots
%% - Only contain valid characters (alphanumeric, underscore, dot, hyphen)
-spec validate_module_name(string()) -> ok | {error, term()}.
validate_module_name("") ->
    {error, empty_name};
validate_module_name("." ++ _) ->
    {error, starts_with_dot};
validate_module_name(Name) ->
    case lists:last(Name) of
        $. ->
            {error, ends_with_dot};
        _ ->
            %% Check for consecutive dots
            case string:find(Name, "..") of
                nomatch ->
                    %% Check for valid characters
                    case re:run(Name, "^[a-zA-Z0-9._-]+$", [{capture, none}]) of
                        match ->
                            ok;
                        nomatch ->
                            {error, invalid_characters}
                    end;
                _ ->
                    {error, consecutive_dots}
            end
    end.
