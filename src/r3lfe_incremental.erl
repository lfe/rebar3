-module(r3lfe_incremental).

-export([marker_path/2, track_success/4, track_conservative/2, fresh/4,
         clean_source/2, artifact_ext/0]).

-define(VERSION, 1).
-define(MARKER_EXT, ".r3lfe-complete").

artifact_ext() -> ?MARKER_EXT.

clean_source(Source, CacheRoot) ->
    Marker = marker_path(CacheRoot, Source),
    case file:read_file(Marker) of
        {ok, Bytes} ->
            case safe_record(Bytes) of
                {ok, #{version := ?VERSION, source := SourceAbs, outputs := Outputs}} ->
                    case SourceAbs =:= filename:absname(Source) of
                        true ->
                            [file:delete(Path) || Path <- Outputs],
                            _ = file:delete(Marker),
                            {ok, Outputs};
                        false -> {error, invalid_marker}
                    end;
                _ -> {error, invalid_marker}
            end;
        {error, enoent} -> not_found;
        {error, Reason} -> {error, Reason}
    end.

marker_path(OutDir, Source) ->
    CacheDir = rebar_dir:local_cache_dir(OutDir),
    Hash = hex(crypto:hash(sha256, filename:absname(Source))),
    filename:join([CacheDir, "r3lfe", Hash ++ ?MARKER_EXT]).

track_success(Source, OutDir, Snapshot, Outputs) ->
    Marker = marker_path(OutDir, Source),
    Record = #{version => ?VERSION, source => filename:absname(Source),
               inputs => Snapshot, outputs => Outputs},
    case filelib:ensure_dir(Marker) of
        ok ->
            case file:write_file(Marker, term_to_binary(Record), [raw]) of
                ok ->
                    BeamEntries = [{Source, Target, #{kind => beam}} || Target <- Outputs],
                    MarkerEntry = {Source, Marker, #{kind => marker, record => Record}},
                    {ok, BeamEntries ++ [MarkerEntry]};
                {error, Reason} -> {error, {marker_write, Marker, Reason}}
            end;
        {error, Reason} -> {error, {marker_dir, Marker, Reason}}
    end.

track_conservative(Source, Outputs) ->
    {ok, [{Source, Target, #{kind => beam}} || Target <- Outputs]}.

fresh(G, Source, OutDir, #{status := complete, files := _Files, snapshot := Snapshot}) ->
    Marker = marker_path(OutDir, Source),
    case {digraph:vertex(G, Source), file:read_file(Marker)} of
        {{Source, SourceStamp}, {ok, Bytes}} ->
            case safe_record(Bytes) of
                {ok, #{version := ?VERSION, source := AbsSource,
                       inputs := Snapshot, outputs := Outputs} = Record} ->
                    case AbsSource =:= filename:absname(Source) andalso
                         graph_record(G, Source, Marker) =:= {ok, Record} of
                        true -> outputs_current(Outputs, SourceStamp);
                        false -> false
                    end;
                _ -> false
            end;
        _ -> false
    end;
fresh(_G, _Source, _OutDir, _Closure) -> false.

safe_record(Bytes) ->
    try binary_to_term(Bytes, [safe]) of
        Record when is_map(Record) -> {ok, Record};
        _ -> error
    catch _:_ -> error end.

graph_record(G, Source, Marker) ->
    case lists:member(Marker, [Target || E <- digraph:in_edges(G, Source),
                       {_, Target, Source, artifact} <- [digraph:edge(G, E)]]) of
        false -> error;
        true ->
            case digraph:vertex(G, Marker) of
                {Marker, {artifact, #{kind := marker, record := Record}}} -> {ok, Record};
                _ -> error
            end
    end.

outputs_current(Outputs, SourceStamp) when is_list(Outputs) ->
    Outputs =/= invalid andalso lists:all(fun(Path) ->
        case filelib:last_modified(Path) of
            0 -> false;
            Modified -> Modified >= SourceStamp
        end
    end, Outputs);
outputs_current(_, _) -> false.

hex(Binary) -> lists:flatten([io_lib:format("~2.16.0b", [B]) || <<B>> <= Binary]).
