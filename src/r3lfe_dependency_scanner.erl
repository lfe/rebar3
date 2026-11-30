-module(r3lfe_dependency_scanner).

-export([scan_file/2, scan_file/3, scan_file/4, scan_content/1,
         scan_closure/4, resolve_include/2, resolve_include/3]).
-export([parse_include_forms/1, extract_include_path/1, classify_include/1]).

-include("r3lfe.hrl").

-type include_type() :: include_file | include_lib.
-type include_form() :: {include_type(), string()}.
-export_type([include_type/0, include_form/0]).

%% Compatibility APIs retain their historical list return. Production build
%% decisions use scan_closure/4 so uncertainty cannot be mistaken for [] .
scan_file(Source, AppInfo) -> scan_file(Source, AppInfo, #{}).
scan_file(Source, AppInfo, Opts) when is_map(Opts) ->
    AppDir = rebar_app_info:dir(AppInfo),
    Roots = maps:get(include_dirs, Opts, r3lfe_config:get_include_dirs(AppInfo)),
    #{files := Files} = scan_closure(Source, AppDir, Roots, Opts#{app_info => AppInfo}),
    lists:delete(filename:absname(Source), Files).
scan_file(Source, AppDir, Roots, Opts) ->
    #{files := Files} = scan_closure(Source, AppDir, Roots, Opts),
    lists:delete(filename:absname(Source), Files).

%% @doc Return the literal transitive header closure for one source.
%% `conservative' means compilation is required on every invocation; it is
%% returned for reader-evaluation syntax, malformed input, unresolved or
%% generated includes, unsupported top-level macros, and include cycles.
%% Search order follows current directory, original source directory, then the
%% supplied effective compiler include roots. Snapshots use path and mtime.
-spec scan_closure(file:filename(), file:filename(), [file:filename()], map()) ->
    #{status := complete | conservative,
      files := [file:filename()], snapshot := [{file:filename(), term()}]}.
scan_closure(Source, AppDir, IncludeDirs, Opts) ->
    SourceAbs = filename:absname(Source),
    SourceDir = filename:dirname(SourceAbs),
    NativeDirs = maps:get(native_include_dirs, Opts, []),
    Search = unique_paths([".", SourceDir] ++ IncludeDirs ++ NativeDirs),
    State0 = #{app_dir => filename:absname(AppDir), search => Search,
               original_dir => SourceDir, seen => sets:new(), active => sets:new(), files => [],
               status => complete},
    State1 = scan_one(SourceAbs, State0),
    Files = lists:reverse(maps:get(files, State1)),
    #{status => maps:get(status, State1), files => Files,
      snapshot => snapshot(Files)}.

scan_content(Content) when is_list(Content) ->
    case safe_forms(Content) of
        {ok, Forms} -> lists:append([literal_includes(Form) || Form <- Forms]);
        _ -> []
    end.

resolve_include(Form, AppDir) ->
    resolve_include(Form, AppDir, [filename:join(AppDir, ?DEFAULT_INCLUDE_DIR)]).
resolve_include({include_file, Path}, AppDir, IncludeDirs) ->
    public_resolution(resolve(Path,
        [filename:absname(D) || D <- IncludeDirs] ++ [filename:absname(AppDir)], undefined));
resolve_include({include_lib, Path}, AppDir, IncludeDirs) ->
    public_resolution(resolve(Path,
        [filename:absname(D) || D <- IncludeDirs] ++
            [filename:dirname(filename:absname(AppDir))], lib)).

parse_include_forms(Content) ->
    case safe_forms(Content) of
        {ok, Forms} -> [lfe_io:print1(F) || Form <- Forms, F <- literal_forms(Form)];
        _ -> []
    end.
extract_include_path(Form) ->
    case safe_forms(Form) of
        {ok, [Parsed]} ->
            case literal_include(Parsed) of
                none -> error;
                {Type, Path} -> {ok, Type, Path}
            end;
        _ -> error
    end.
classify_include(Path) ->
    case string:find(Path, "/") of
        nomatch -> include_file;
        _ -> case re:run(Path, "^[a-z_]+/", [{capture, none}]) of match -> include_lib; nomatch -> include_file end
    end.

%% lfe_parse reductions 6 and 14 evaluate #. and #B() during parsing. Check
%% the complete token stream before making any call to the parser.
safe_forms(Content) ->
    case lfe_scan:string(Content) of
        {ok, Tokens, _} ->
            case tokens_safe(Tokens) of
                true -> parse_forms(Tokens, []);
                false -> {error, reader_evaluation}
            end;
        Error -> {error, {scan, Error}}
    end.
token_type(T) when is_tuple(T), tuple_size(T) >= 1 -> element(1, T);
token_type(_) -> undefined.
tokens_safe(Tokens) ->
    not lists:any(fun(T) -> token_type(T) =:= '#.' orelse token_type(T) =:= '#B(' end, Tokens).
parse_forms([], Acc) -> {ok, lists:reverse(Acc)};
parse_forms(Tokens, Acc) ->
    case lfe_parse:form(Tokens) of
        {ok, _Line, Form, Rest} when Rest =/= Tokens -> parse_forms(Rest, [Form | Acc]);
        {more, _} -> {error, incomplete_form};
        {error, Why, _} -> {error, {parse, Why}};
        Other -> {error, {unexpected_parser_result, Other}}
    end.

literal_includes(Form) -> [I || F <- literal_forms(Form), I <- maybe_include(F)].
literal_forms(['progn' | Forms]) -> lists:append([literal_forms(F) || F <- Forms]);
literal_forms([Head | _]) when Head =:= 'quote'; Head =:= 'backquote' -> [];
literal_forms(['include-file', Path] = Form) ->
    case is_lfe_string(Path) of true -> [Form]; false -> [] end;
literal_forms(['include-lib', Path] = Form) ->
    case is_lfe_string(Path) of true -> [Form]; false -> [] end;
literal_forms(_) -> [].
maybe_include(Form) -> case literal_include(Form) of none -> []; I -> [I] end.
literal_include(['include-file', Path]) ->
    case is_lfe_string(Path) of true -> {include_file, Path}; false -> none end;
literal_include(['include-lib', Path]) ->
    case is_lfe_string(Path) of true -> {include_lib, Path}; false -> none end;
literal_include(_) -> none.

is_lfe_string([]) -> true;
is_lfe_string([C | Rest]) when is_integer(C), C >= 0, C =< 16#10ffff,
                               not (C >= 16#d800 andalso C =< 16#dfff) ->
    is_lfe_string(Rest);
is_lfe_string(_) -> false.

scan_one(Path, State0) ->
    Abs = filename:absname(Path),
    case sets:is_element(Abs, maps:get(active, State0, sets:new())) of
        true -> conservative(State0);
        false ->
            case sets:is_element(Abs, maps:get(seen, State0)) of
                true -> State0;
                false ->
                    State1 = State0#{seen := sets:add_element(Abs, maps:get(seen, State0)),
                                     active := sets:add_element(Abs, maps:get(active, State0, sets:new())),
                                     files := [Abs | maps:get(files, State0)]},
                    State2 = case filename:extension(Abs) of
                        ".hrl" -> scan_hrl(Abs, State1);
                        _ -> scan_lfe(Abs, State1)
                    end,
                    State2#{active := sets:del_element(Abs, maps:get(active, State2))}
            end
    end.

scan_lfe(Path, State) ->
    case token_file(Path) of
        {ok, Tokens} ->
            case tokens_safe(Tokens) of
                false -> conservative(State);
                true ->
                    case parse_forms(Tokens, []) of
                        {ok, Forms} -> scan_forms(Forms, State);
                        _ -> conservative(State)
                    end
            end;
        _ -> conservative(State)
    end.
token_file(Path) ->
    case file:open(Path, [read]) of
        {ok, Fd} ->
            try
                case io:request(Fd, {get_until, unicode, '', lfe_scan, tokens, [1]}) of
                    {ok, Tokens, _} -> {ok, Tokens};
                    Error -> {error, Error}
                end
            catch Class:Reason -> {error, {Class, Reason}}
            after file:close(Fd) end;
        Error -> Error
    end.

scan_forms([], State) -> State;
scan_forms([Form | Rest], State0) ->
    case scan_form(Form, State0) of
        {ok, State1} -> scan_forms(Rest, State1);
        conservative -> conservative(State0)
    end.
scan_form(['progn' | Forms], State) -> scan_nested(Forms, State);
scan_form(['include-file', Path], State) ->
    case is_lfe_string(Path) of true -> include({include_file, Path}, State); false -> conservative end;
scan_form(['include-lib', Path], State) ->
    case is_lfe_string(Path) of true -> include({include_lib, Path}, State); false -> conservative end;
scan_form([Head | _], State) when Head =:= 'quote'; Head =:= 'backquote' -> {ok, State};
%% defmodule's remaining forms are metadata/attributes; lfe_macro expands them
%% as define-module data rather than executable include forms.
scan_form(['defmodule' | _], State) -> {ok, State};
scan_form([Head | _], State) when Head =:= 'defun'; Head =:= 'defmacro'; Head =:= 'defsyntax';
                                  Head =:= 'defrecord'; Head =:= 'deftype'; Head =:= 'defspec' -> {ok, State};
scan_form([Head | _], _State) when Head =:= 'eval-when-compile' -> conservative;
scan_form(Form, State) ->
    case is_known_top_level(Form) of true -> {ok, State}; false -> conservative end.
scan_nested([], State) -> {ok, State};
scan_nested([Form | Rest], State0) ->
    case scan_form(Form, State0) of
        {ok, State1} -> scan_nested(Rest, State1);
        conservative -> conservative
    end.
is_known_top_level([Head | _]) when Head =:= 'defmodule'; Head =:= 'defun'; Head =:= 'defmacro';
                                        Head =:= 'defrecord'; Head =:= 'deftype'; Head =:= 'defspec';
                                        Head =:= 'progn' -> true;
is_known_top_level(_) -> false.

include(Form, State0) ->
    case resolve_form(Form, State0) of
        {ok, Path} -> {ok, scan_one(Path, State0)};
        error -> conservative
    end.
resolve_form({include_file, Name}, State) -> resolve(Name, maps:get(search, State), undefined);
resolve_form({include_lib, Name}, State) -> resolve(Name, maps:get(search, State), lib).
resolve(Name, Search, Lib) ->
    Candidates = [candidate(D, Name) || D <- Search],
    case first_file(Candidates) of
        {ok, P} -> {ok, filename:absname(P)};
        error when Lib =:= lib -> resolve_lib(Name);
        error -> error
    end.
candidate(Dir, Name) -> case filename:pathtype(Name) of absolute -> Name; _ -> filename:join(Dir, Name) end.
first_file([]) -> error;
first_file([P | Ps]) -> case filelib:is_regular(P) of true -> {ok, P}; false -> first_file(Ps) end.
public_resolution(error) -> {error, not_found};
public_resolution(Result) -> Result.
resolve_lib(Name) ->
    case filename:split(Name) of
        [App | Parts] ->
            try code:lib_dir(list_to_atom(App)) of
                Dir when is_list(Dir) ->
                    Path = filename:join([Dir | Parts]),
                    case filelib:is_regular(Path) of true -> {ok, filename:absname(Path)}; false -> error end;
                _ -> error
            catch _:_ -> error end;
        _ -> error
    end.

scan_hrl(Path, State) ->
    try epp:parse_file(Path, [], []) of
        {ok, Forms} ->
            case [E || {error, E} <- Forms] of
                [] ->
                    IncludedFiles = unique_paths(
                        [filename:absname(File) ||
                            {attribute, _, file, {File, _}} <- Forms,
                            filename:absname(File) =/= Path]),
                    record_epp_files(IncludedFiles, State);
                _ -> conservative(State)
            end;
        _ -> conservative(State)
    catch _:_ -> conservative(State) end.

record_epp_files([], State) -> State;
record_epp_files([Path | Rest], State0) ->
    case filelib:is_regular(Path) of
        false -> conservative(State0);
        true ->
            Abs = filename:absname(Path),
            case sets:is_element(Abs, maps:get(seen, State0)) of
                true -> record_epp_files(Rest, State0);
                false ->
                    State1 = State0#{seen := sets:add_element(Abs, maps:get(seen, State0)),
                                     files := [Abs | maps:get(files, State0)]},
                    record_epp_files(Rest, State1)
            end
    end.
conservative(State) -> State#{status := conservative}.
unique_paths(Paths) -> unique_paths(Paths, sets:new(), []).
unique_paths([], _Seen, Acc) -> lists:reverse(Acc);
unique_paths([Path | Rest], Seen, Acc) ->
    Abs = filename:absname(Path),
    case sets:is_element(Abs, Seen) of
        true -> unique_paths(Rest, Seen, Acc);
        false -> unique_paths(Rest, sets:add_element(Abs, Seen), [Abs | Acc])
    end.
snapshot(Files) -> [{F, filelib:last_modified(F)} || F <- Files].
