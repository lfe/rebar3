-module(r3lfe_config).

%% API exports
-export([
    get_lfe_opts/1,
    get_src_dirs/1,
    get_include_dirs/1,
    get_out_dir/1,
    get_first_files/1,
    get_first_file_entries/1,
    capture_root_first_file_base/1,
    source_tags/2,
    resolve_first_files/2,
    resolve_first_files_in_app/2,
    is_verbose/1,
    merge_opts/2
]).

%% For testing
-export([
    normalize_src_dirs/2,
    normalize_include_dirs/2
]).

-include("r3lfe.hrl").

-define(ROOT_FIRST_FILES_BASE, r3lfe_root_first_files_base).

%%====================================================================
%% API functions
%%====================================================================

%% @doc Get LFE compiler options from an actual rebar state or app info value.
%%
%% The native rebar value owns profile, script, override and per-app
%% configuration evaluation.  The plugin only resolves the compiler options
%% needed by LFE, preserving the established defaults < lfe_opts < erl_opts
%% precedence. Unsupported values, including malformed native record tuples,
%% raise `badarg`.
-spec get_lfe_opts(rebar_app_info:t() | rebar_state:t()) -> [term()].
get_lfe_opts(Value) ->
    {Opts, AppDir, Kind, Default, Profiles} = native_config(Value),
    case Opts of
        undefined ->
            ?DEFAULT_LFE_OPTS;
        _ ->
            LfeOpts0 = rebar_opts:get(Opts, lfe_opts, []),
            ErlOpts = rebar_opts:get(Opts, erl_opts, []),
            LfeOpts1 = resolve_profile_collisions(
                Value, Kind, Opts, Default, Profiles, LfeOpts0
            ),
            LfeOpts = normalize_direct_include_opts(AppDir, LfeOpts1),
            Merged = merge_opts(?DEFAULT_LFE_OPTS, LfeOpts ++ ErlOpts),
            normalize_direct_include_opts(AppDir, Merged)
    end.

%% @doc Get source directories for an application
-spec get_src_dirs(rebar_app_info:t()) -> [file:filename()].
get_src_dirs(AppInfo) ->
    AppDir = rebar_app_info:dir(AppInfo),
    Opts = rebar_app_info:opts(AppInfo),

    %% Get additional source directories from config
    ExtraDirs = rebar_dir:src_dirs(Opts, []),

    %% Normalize and return absolute paths in configured order
    normalize_src_dirs(AppDir, [?DEFAULT_SRC_DIR | ExtraDirs]).

%% @doc Get include directories for an application
-spec get_include_dirs(rebar_app_info:t()) -> [file:filename()].
get_include_dirs(AppInfo) ->
    AppDir = rebar_app_info:dir(AppInfo),
    Opts = rebar_app_info:opts(AppInfo),

    %% Get additional include directories
    ExtraDirs = rebar_opts:get(Opts, lfe_include_dirs, []),

    normalize_include_dirs(AppDir, [?DEFAULT_INCLUDE_DIR | ExtraDirs]).

%% @doc Get output directory for compiled beams
-spec get_out_dir(rebar_app_info:t()) -> file:filename().
get_out_dir(AppInfo) ->
    rebar_app_info:ebin_dir(AppInfo).

%% @doc Get list of files that must be compiled first
-spec get_first_files(rebar_app_info:t()) -> [file:filename()].
get_first_files(AppInfo) ->
    AppDir = rebar_app_info:dir(AppInfo),
    [filename:join(AppDir, File) || File <- get_first_file_entries(AppInfo)].

%% @doc Get configured first-file entries without converting relative paths.
%% Keeping the original spelling lets the resolver distinguish an
%% AppDir-relative path from a source-root-relative logical filename.
-spec get_first_file_entries(rebar_app_info:t()) -> [file:filename()].
get_first_file_entries(AppInfo) ->
    {Opts, AppDir, Kind, Default, Profiles} = native_config(AppInfo),
    case Opts of
        undefined -> [];
        _ ->
            Entries = rebar_opts:get(Opts, lfe_first_files, []),
            Replayed = apply_native_profiles(
                Kind, AppInfo, Opts, Default, Profiles
            ),
            case rebar_opts:get(Replayed, lfe_first_files, []) =:= Entries of
                false -> Entries;
                true ->
                    Shadow = apply_native_profiles(
                        Kind, AppInfo,
                        project_first_file_layers(Opts),
                        project_root_first_file_default(
                            Opts, AppDir, project_first_file_layers(Default)
                        ),
                        Profiles
                    ),
                    rebar_opts:get(Shadow, erl_first_files, Entries)
            end
    end.

%% @doc Preserve the evaluated root first-file base before rebar discovery
%% copies profile-applied state options into both root AppInfo dictionaries.
%% Only this small native value is carried; the state/config is never copied.
-spec capture_root_first_file_base(rebar_state:t()) -> rebar_state:t().
capture_root_first_file_base(State) ->
    Opts = rebar_state:opts(State),
    Default = rebar_state:default(State),
    Existing = rebar_opts:get(Opts, ?ROOT_FIRST_FILES_BASE, undefined),
    case Existing of
        {_Root, _Entries} -> State;
        _ ->
            case root_directory_identity(State) of
                {ok, RootDir} ->
                    Entries = rebar_opts:get(Default, lfe_first_files, []),
                    case is_list(Entries) of
                        true ->
                            Snapshot = {RootDir, Entries},
                            Opts1 = rebar_opts:set(Opts, ?ROOT_FIRST_FILES_BASE,
                                                   Snapshot),
                            Default1 = rebar_opts:set(
                                Default, ?ROOT_FIRST_FILES_BASE, Snapshot
                            ),
                            rebar_state:default(
                                rebar_state:opts(State, Opts1), Default1
                            );
                        false ->
                            State
                    end;
                unavailable ->
                    State
            end
    end.

project_root_first_file_default(Opts, AppDir, Default) ->
    case root_first_file_base(Opts, AppDir) of
        {ok, Entries} -> rebar_opts:set(Default, erl_first_files, Entries);
        unavailable -> Default
    end.

root_first_file_base(Opts, AppDir) ->
    case rebar_opts:get(Opts, ?ROOT_FIRST_FILES_BASE, undefined) of
        {RootDir, Entries} when is_list(RootDir), is_list(Entries) ->
            case directory_identity(AppDir) of
                {ok, RootDir} -> {ok, Entries};
                _ -> unavailable
            end;
        _ ->
            unavailable
    end.

root_directory_identity(State) ->
    try directory_identity(rebar_dir:root_dir(State)) of
        {ok, RootDir} -> {ok, RootDir};
        _ -> unavailable
    catch
        _:_ -> unavailable
    end.

directory_identity(Dir) when is_list(Dir) ->
    try ec_file:real_dir_path(Dir) of
        RealDir when is_list(RealDir) -> {ok, RealDir};
        _ -> unavailable
    catch
        _:_ -> unavailable
    end;
directory_identity(_) ->
    unavailable.

%% Resolve first-file identities against every native source root, while
%% keeping the caller's current discovery tags separate from native extra
%% roots. Extra-root sources are validation evidence only: they must not be
%% added to the selected compiler batch or its snapshots.
-spec resolve_first_files_in_app(
    rebar_app_info:t(), [{file:filename(), file:filename()}]
) -> {ok, [file:filename()]} | {error, term()}.
resolve_first_files_in_app(AppInfo, SourceTags) ->
    Entries = get_first_file_entries(AppInfo),
    case is_list(Entries) of
        false -> {error, {invalid_first_files, Entries}};
        true when Entries =:= [] -> {ok, []};
        true ->
            ValidationTags = SourceTags ++ additional_native_source_tags(
                AppInfo, SourceTags
            ),
            resolve_first_entries(Entries, AppInfo, ValidationTags, [])
    end.

%% @doc Resolve configured first-file entries using only supplied tags.
%% Production callers that need native extra-root validation use
%% resolve_first_files_in_app/2 instead.
-spec resolve_first_files(rebar_app_info:t(), [{file:filename(), file:filename()}]) ->
    {ok, [file:filename()]} | {error, term()}.
resolve_first_files(AppInfo, SourceTags) ->
    Entries = get_first_file_entries(AppInfo),
    case is_list(Entries) of
        false -> {error, {invalid_first_files, Entries}};
        true -> resolve_first_entries(Entries, AppInfo, SourceTags, [])
    end.

%% Pair each original source with every configured root that contains it.
-spec source_tags(rebar_app_info:t(), [file:filename()]) ->
    [{file:filename(), file:filename()}].
source_tags(AppInfo, Sources) ->
    AppDir = rebar_app_info:dir(AppInfo),
    Roots = get_src_dirs(AppInfo),
    [{SourcePath, Root}
     || Source <- Sources,
        SourcePath <- [case filename:pathtype(Source) of
            absolute -> filename:absname(Source);
            relative -> filename:absname(filename:join(AppDir, Source))
        end],
        Root <- Roots, source_alias(SourcePath, Root) =/= undefined].

additional_native_source_tags(AppInfo, CurrentSourceTags) ->
    AppDir = rebar_app_info:dir(AppInfo),
    Opts = rebar_app_info:opts(AppInfo),
    CurrentRoots = lists:usort(
        [Root || {_Source, Root} <- CurrentSourceTags]
    ),
    NativeRoots = normalize_src_dirs(
        AppDir,
        [?DEFAULT_SRC_DIR | rebar_dir:all_src_dirs(Opts, [], [])]
    ),
    AdditionalRoots = [
        Root || Root <- NativeRoots,
                not lists:member(Root, CurrentRoots)
    ],
    lists:flatmap(
        fun(AbsoluteRoot) ->
            Recursive = rebar_dir:recursive(Opts, AbsoluteRoot),
            SourceExtRe = "^(?!\\._).*\\.lfe$",
            Sources = rebar_utils:find_files_in_dirs(
                [AbsoluteRoot], SourceExtRe, Recursive
            ),
            [{filename:absname(Source), AbsoluteRoot} || Source <- Sources]
        end,
        AdditionalRoots
    ).

resolve_first_entries([], _AppInfo, _SourceTags, Resolved) ->
    {ok, Resolved};
resolve_first_entries([Entry | Rest], AppInfo, SourceTags, Resolved)
  when is_list(Entry) ->
    Matches = first_file_matches(Entry, AppInfo, SourceTags),
    case lists:usort(Matches) of
        [Source] ->
            Next = case lists:member(Source, Resolved) of
                true -> Resolved;
                false -> Resolved ++ [Source]
            end,
            resolve_first_entries(Rest, AppInfo, SourceTags, Next);
        [] -> {error, {first_file_not_found, Entry}};
        Sources -> {error, {ambiguous_first_file, Entry, Sources}}
    end;
resolve_first_entries([Entry | _], _AppInfo, _SourceTags, _Resolved) ->
    {error, {invalid_first_file, Entry}}.

first_file_matches(Entry, AppInfo, SourceTags) ->
    AppDir = rebar_app_info:dir(AppInfo),
    Type = filename:pathtype(Entry),
    Exact = case Type of
        absolute -> normalized_matches(filename:absname(Entry), SourceTags);
        relative -> normalized_matches(filename:absname(filename:join(AppDir, Entry)), SourceTags)
    end,
    case Exact of
        [] when Type =:= relative ->
            Alias = normalize_relative(Entry),
            [Source || {Source, Root} <- SourceTags,
                       source_alias(Source, Root) =:= Alias];
        _ -> Exact
    end.

normalized_matches(Path, SourceTags) ->
    [Source || {Source, _Root} <- SourceTags,
               filename:absname(Source) =:= Path].

source_alias(Source, Root) ->
    SourceParts = filename:split(filename:absname(Source)),
    RootParts = filename:split(filename:absname(Root)),
    case relative_parts(RootParts, SourceParts) of
        {ok, _Parts} ->
            r3lfe_package:calculate_module_name(Source, Root) ++ ?LFE_SRC_EXTENSION;
        error -> undefined
    end.

relative_parts([], Parts) -> {ok, Parts};
relative_parts([Part | Root], [Part | Source]) -> relative_parts(Root, Source);
relative_parts(_, _) -> error.

normalize_relative(Path) ->
    filename:join([Part || Part <- filename:split(Path), Part =/= "."]).

%% @doc Check if verbose output is enabled for a native state or app info value.
%% Unsupported values raise `badarg`.
-spec is_verbose(rebar_app_info:t() | rebar_state:t()) -> boolean().
is_verbose(Value) ->
    {Opts, _AppDir, _Kind, _Default, _Profiles} = native_config(Value),
    case Opts of
        undefined -> false;
        _ ->
            lists:member(verbose, get_lfe_opts(Value)) orelse
                rebar_opts:get(Opts, verbose, false) =:= true
    end.

%% @doc Merge compiler options using the known compiler-option semantics.
%% Includes remain ordered and multi-valued; macro definitions replace only a
%% prior definition with the same name; known singleton groups are last-wins.
-spec merge_opts([term()], [term()]) -> [term()].
merge_opts(Defaults, Overrides) ->
    lists:foldl(fun merge_option/2, [], Defaults ++ Overrides).

%%====================================================================
%% Native configuration and profile collision resolution
%%====================================================================

%% Do not infer the record owner from tuple-ness: both native types are tuples.
%% The installed supported SDK's record tags are state_t and app_info_t, and
%% their owning modules provide the accessors used below.
-spec native_config(rebar_app_info:t() | rebar_state:t()) ->
    {term(), file:filename() | undefined, app | state, term(), [atom()]}.
native_config(Value) when is_tuple(Value), tuple_size(Value) > 0 ->
    case element(1, Value) of
        app_info_t ->
            {native_getter(fun rebar_app_info:opts/1, Value),
             rebar_app_info:dir(Value), app,
             rebar_app_info:default(Value), rebar_app_info:profiles(Value)};
        state_t ->
            {native_getter(fun rebar_state:opts/1, Value),
             rebar_state:dir(Value), state,
             rebar_state:default(Value), rebar_state:current_profiles(Value)};
        _ ->
            erlang:error(badarg, [Value])
    end;
native_config(Value) ->
    erlang:error(badarg, [Value]).

%% This catch is deliberately limited to the native accessor's verified
%% function_clause for a malformed tuple carrying one of the known tags.
native_getter(Getter, Value) ->
    try Getter(Value)
    catch
        error:function_clause -> erlang:error(badarg, [Value])
    end.

resolve_profile_collisions(_Value, _Kind, _Opts, _Default, _Profiles, LfeOpts)
  when not is_list(LfeOpts) ->
    LfeOpts;
resolve_profile_collisions(Value, Kind, Opts, Default, Profiles, LfeOpts) ->
    Replayed = apply_native_profiles(
        Kind, Value, Opts, Default, Profiles
    ),
    ReplayedLfe = rebar_opts:get(Replayed, lfe_opts, []),
    case ReplayedLfe =:= LfeOpts of
        false ->
            %% The caller set effective options after profile application.
            %% The value supplied by rebar is authoritative in that case.
            LfeOpts;
        true ->
            ProjectedOpts = project_lfe_layers(Opts),
            ProjectedDefault = project_lfe_layers(Default),
            Shadow = apply_native_profiles(
                Kind, Value, ProjectedOpts, ProjectedDefault, Profiles
            ),
            ShadowErlOpts = rebar_opts:get(Shadow, erl_opts, []),
            filter_shadow_winners(LfeOpts, merge_opts([], ShadowErlOpts))
    end.

apply_native_profiles(app, Value, Opts, Default, Profiles) ->
    AppInfo0 = rebar_app_info:opts(Value, Opts),
    AppInfo1 = rebar_app_info:default(AppInfo0, Default),
    AppInfo2 = rebar_app_info:profiles(AppInfo1, [default]),
    Applied = rebar_app_info:apply_profiles(AppInfo2, Profiles),
    rebar_app_info:opts(Applied);
apply_native_profiles(state, Value, Opts, Default, Profiles) ->
    State0 = rebar_state:opts(Value, Opts),
    State1 = rebar_state:default(State0, Default),
    State2 = rebar_state:current_profiles(State1, [default]),
    Applied = rebar_state:apply_profiles(State2, Profiles),
    rebar_state:opts(Applied).

project_lfe_layers(undefined) ->
    undefined;
project_lfe_layers(Opts) ->
    ProjectedProfiles = [
        {Profile, project_profile_bag(Bag)}
        || {Profile, Bag} <- rebar_opts:get(Opts, profiles, [])
    ],
    BaseLfe = rebar_opts:get(Opts, lfe_opts, []),
    rebar_opts:set(
        rebar_opts:set(Opts, erl_opts, BaseLfe),
        profiles,
        ProjectedProfiles
    ).

project_first_file_layers(undefined) ->
    undefined;
project_first_file_layers(Opts) ->
    ProjectedProfiles = [
        {Profile, project_first_file_bag(Bag)}
        || {Profile, Bag} <- rebar_opts:get(Opts, profiles, [])
    ],
    BaseFirst = rebar_opts:get(Opts, lfe_first_files, []),
    rebar_opts:set(
        rebar_opts:set(Opts, erl_first_files, BaseFirst),
        profiles,
        ProjectedProfiles
    ).

project_first_file_bag(Bag) ->
    ProfileOpts = dict:from_list(Bag),
    First = rebar_opts:get(ProfileOpts, lfe_first_files, []),
    dict:to_list(rebar_opts:set(ProfileOpts, erl_first_files, First)).

project_profile_bag(Bag) ->
    ProfileOpts = dict:from_list(Bag),
    Lfe = rebar_opts:get(ProfileOpts, lfe_opts, []),
    dict:to_list(rebar_opts:set(ProfileOpts, erl_opts, Lfe)).

filter_shadow_winners(LfeOpts, ShadowOpts) ->
    Winners = [Opt || Opt <- ShadowOpts, is_known_winner_option(Opt)],
    lists:filter(
        fun(Opt) ->
            case winner_key(Opt) of
                none -> true;
                Key ->
                    lists:any(fun(Winner) -> winner_key(Winner) =:= Key andalso
                        canonical_option(Winner) =:= canonical_option(Opt)
                    end, Winners)
            end
        end,
        LfeOpts
    ).

is_known_winner_option(Opt) ->
    winner_key(Opt) =/= none.

%%====================================================================
%% Ordered option merge and path normalization
%%====================================================================

merge_option(Opt0, Acc) ->
    Opt = canonical_option(Opt0),
    case option_group(Opt) of
        include ->
            case lists:any(fun(Existing) -> same_include(Existing, Opt) end, Acc) of
                true -> Acc;
                false -> Acc ++ [Opt]
            end;
        none ->
            case lists:member(Opt, Acc) of
                true -> Acc;
                false -> Acc ++ [Opt]
            end;
        Group ->
            [Existing || Existing <- Acc, option_group(Existing) =/= Group] ++ [Opt]
    end.

option_group({i, _Dir}) -> include;
option_group([i, _Dir]) -> include;
option_group({d, Name}) -> {define, Name};
option_group({d, Name, _Value}) -> {define, Name};
option_group({outdir, _}) -> outdir;
option_group({source, _}) -> source;
option_group(debug_info) -> debug_info;
option_group(no_debug_info) -> debug_info;
option_group('debug-info') -> debug_info;
option_group({debug_info, _}) -> debug_info;
option_group(Opt) ->
    case winner_key(Opt) of
        none -> none;
        Group -> Group
    end.

winner_key({d, Name}) -> {define, Name};
winner_key({d, Name, _Value}) -> {define, Name};
winner_key({outdir, _}) -> outdir;
winner_key({source, _}) -> source;
winner_key(debug_info) -> debug_info;
winner_key(no_debug_info) -> debug_info;
winner_key('debug-info') -> debug_info;
winner_key({debug_info, _}) -> debug_info;
winner_key(_) -> none.

canonical_option('debug-info') -> debug_info;
canonical_option(Opt) -> Opt.

same_include({i, A}, {i, B}) -> A =:= B;
same_include([i, A], [i, B]) -> A =:= B;
same_include({i, A}, [i, B]) -> A =:= B;
same_include([i, A], {i, B}) -> A =:= B;
same_include(_, _) -> false.

normalize_direct_include_opts(undefined, Opts) ->
    [canonical_option(Opt) || Opt <- Opts];
normalize_direct_include_opts(AppDir, Opts) ->
    {Normalized, _Seen} = lists:foldl(
        fun(Opt0, {Acc, Seen}) ->
            Opt = canonical_option(Opt0),
            case include_option(Opt) of
                {yes, Shape, Dir} ->
                    AbsDir = filename:absname(Dir, AppDir),
                    Key = {i, AbsDir},
                    case lists:member(Key, Seen) of
                        true -> {Acc, Seen};
                        false ->
                            NormalizedOpt = case Shape of
                                tuple -> {i, AbsDir};
                                list -> [i, AbsDir]
                            end,
                            {Acc ++ [NormalizedOpt], [Key | Seen]}
                    end;
                no -> {Acc ++ [Opt], Seen}
            end
        end,
        {[], []},
        Opts
    ),
    Normalized.

include_option({i, Dir}) -> {yes, tuple, Dir};
include_option([i, Dir]) -> {yes, list, Dir};
include_option(_) -> no.

normalize_src_dirs(AppDir, Dirs) ->
    stable_unique([filename:absname(Dir, AppDir) || Dir <- Dirs]).

normalize_include_dirs(AppDir, Dirs) ->
    stable_unique([filename:absname(Dir, AppDir) || Dir <- Dirs]).

stable_unique(Items) ->
    {Rev, _Seen} = lists:foldl(
        fun(Item, {Acc, Seen}) ->
            case lists:member(Item, Seen) of
                true -> {Acc, Seen};
                false -> {[Item | Acc], [Item | Seen]}
            end
        end,
        {[], []},
        Items
    ),
    lists:reverse(Rev).
