-module(r3lfe_incremental).

-export([artifact_ext/0, marker_path/2, recorded_inputs/3,
         track_success/8, track_conservative/8, fresh/7,
         options_fingerprint/4, compiler_opts_fingerprint/2]).

-define(VERSION, 2).
-define(MARKER_EXT, ".r3lfe-complete").

-type snapshot() :: [{file:filename(), term()}].
-type artifact() :: {file:filename(), file:filename(), term()}.

-spec artifact_ext() -> string().
artifact_ext() -> ?MARKER_EXT.

-spec marker_path(file:filename(), file:filename()) -> file:filename().
marker_path(CacheRoot, Source) ->
    CacheDir = rebar_dir:local_cache_dir(CacheRoot),
    Hash = hex(crypto:hash(sha256, term_to_binary(filename:absname(Source)))),
    filename:join([CacheDir, "r3lfe", Hash ++ ?MARKER_EXT]).

-spec recorded_inputs(digraph:graph(), file:filename(), file:filename()) -> snapshot().
recorded_inputs(G, Source, CacheRoot) ->
    Marker = marker_path(CacheRoot, Source),
    case graph_record(G, Source, Marker) of
        {ok, #{kind := marker, version := ?VERSION}=Meta} ->
            maps:get(last_successful_inputs, Meta, maps:get(inputs, Meta, []));
        _ -> []
    end.

%% Called only after LFE reports success. The marker has no payload; the native
%% DAG artifact metadata below is the sole durable owner of completion state.
-spec track_success(file:filename(), file:filename(), file:filename(),
                    snapshot(), [file:filename()], term(), snapshot(), binary()) ->
    {ok, [artifact()]} | {error, term()}.
track_success(Source, CacheRoot, EbinDir, Snapshot, Outputs0, SuccessStamp,
              PreviousInputs, Fingerprint) ->
    track(Source, CacheRoot, EbinDir, Snapshot, Outputs0, SuccessStamp,
          PreviousInputs, Fingerprint, complete).

-spec track_conservative(file:filename(), file:filename(), file:filename(),
                         snapshot(), [file:filename()], term(), snapshot(), binary()) ->
    {ok, [artifact()]} | {error, term()}.
track_conservative(Source, CacheRoot, EbinDir, Snapshot, Outputs0, SuccessStamp,
                   PreviousInputs, Fingerprint) ->
    track(Source, CacheRoot, EbinDir, Snapshot, Outputs0, SuccessStamp,
          PreviousInputs, Fingerprint, conservative).

track(Source, CacheRoot, EbinDir, Snapshot, Outputs0, SuccessStamp,
      PreviousInputs, Fingerprint, Status) ->
    case normalize_outputs(EbinDir, Outputs0) of
        {error, _}=Error -> Error;
        {ok, Outputs} ->
            Marker = marker_path(CacheRoot, Source),
            LastSuccessfulInputs = case Status of
                complete -> Snapshot;
                conservative -> PreviousInputs
            end,
            Meta = #{kind => marker, version => ?VERSION, status => Status,
                     inputs => Snapshot, last_successful_inputs => LastSuccessfulInputs,
                     outputs => Outputs, stamp => SuccessStamp,
                     fingerprint => Fingerprint},
            case filelib:ensure_dir(Marker) of
                ok ->
                    case file:write_file(Marker, <<>>) of
                        ok -> {ok, artifact_entries(Source, Outputs, Marker, Meta)};
                        {error, Reason} -> {error, {marker_write, Marker, Reason}}
                    end;
                {error, Reason} -> {error, {marker_dir, Marker, Reason}}
            end
    end.

-spec fresh(digraph:graph(), file:filename(), file:filename(), file:filename(),
            map(), term(), binary()) -> boolean().
fresh(G, Source, CacheRoot, EbinDir,
      #{status := complete, snapshot := Snapshot}, CurrentStamp, Fingerprint) ->
    Marker = marker_path(CacheRoot, Source),
    case filelib:is_regular(Marker) of
        false -> false;
        true ->
            case graph_record(G, Source, Marker) of
                {ok, #{kind := marker, version := ?VERSION, status := complete,
                       inputs := Snapshot,
                       outputs := Outputs, stamp := CurrentStamp,
                       fingerprint := Fingerprint}} ->
                    outputs_exist(EbinDir, Outputs);
                _ -> false
            end
    end;
fresh(_G, _Source, _CacheRoot, _EbinDir, _Closure, _CurrentStamp, _Fingerprint) -> false.

%% Hash the exact compiler option list that the LFE worker will pass to
%% lfe_comp, together with the stable owning application context.
-spec options_fingerprint(file:filename(), file:filename(), [term()], map()) -> binary().
options_fingerprint(Source, EbinDir, FinalOpts, Context) ->
    CompilerOpts = r3lfe_compile_worker:build_compiler_opts(Source, EbinDir, FinalOpts),
    compiler_opts_fingerprint(CompilerOpts, Context).

-spec compiler_opts_fingerprint([term()], map()) -> binary().
compiler_opts_fingerprint(CompilerOpts, Context) ->
    crypto:hash(sha256, term_to_binary({CompilerOpts, Context}, [deterministic])).

artifact_entries(Source, Outputs, Marker, MarkerMeta) ->
    [{Source, Target, #{kind => beam}} || Target <- Outputs] ++
        [{Source, Marker, MarkerMeta}].

graph_record(G, Source, Marker) ->
    Targets = [element(2, Edge) || E <- digraph:in_edges(G, Source),
                                   Edge <- [digraph:edge(G, E)],
                                   element(3, Edge) =:= Source,
                                   element(4, Edge) =:= artifact],
    case lists:member(Marker, Targets) of
        false -> error;
        true ->
            case digraph:vertex(G, Marker) of
                {Marker, {artifact, Meta}} when is_map(Meta) -> {ok, Meta};
                _ -> error
            end
    end.

normalize_outputs(EbinDir, Outputs) when is_list(Outputs) ->
    AbsEbin = filename:absname(EbinDir),
    normalize_outputs(Outputs, AbsEbin, []);
normalize_outputs(_EbinDir, Other) -> {error, {invalid_outputs, Other}}.
normalize_outputs([], _Ebin, Acc) -> {ok, lists:usort(lists:reverse(Acc))};
normalize_outputs([Path | Rest], Ebin, Acc) when is_list(Path) ->
    Abs = filename:absname(Path),
    case inside(Abs, Ebin) of
        true -> normalize_outputs(Rest, Ebin, [Abs | Acc]);
        false -> {error, {artifact_outside_ebin, Abs}}
    end;
normalize_outputs([Other | _], _Ebin, _Acc) -> {error, {invalid_output_path, Other}}.

inside(Path, Root) ->
    PathParts = filename:split(Path),
    RootParts = filename:split(Root),
    case length(PathParts) > length(RootParts) andalso lists:prefix(RootParts, PathParts) of
        false -> false;
        true ->
            RelativeParts = lists:nthtail(length(RootParts), PathParts),
            Relative = filename:join(RelativeParts),
            case filelib:safe_relative_path(Relative, Root) of
                unsafe -> false;
                "" -> false;
                _SafeRelative -> true
            end
    end.

outputs_exist(EbinDir, Outputs) when is_list(Outputs) ->
    lists:all(fun(Path) ->
        inside(Path, filename:absname(EbinDir)) andalso filelib:is_regular(Path)
    end, Outputs);
outputs_exist(_, _) -> false.

hex(Binary) -> lists:flatten([io_lib:format("~2.16.0b", [B]) || <<B>> <= Binary]).
