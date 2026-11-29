-module(r3lfe_conversion).

-export([write_file/4]).

-include_lib("kernel/include/file.hrl").

-define(TEMP_ATTEMPTS, 16).

%% @doc Publish conversion bytes through an exclusively owned sibling file.
%% Writer must write to Device and return ok or {error, Reason}.
-spec write_file(file:filename(), file:filename(), boolean(),
                 fun((file:io_device()) -> ok | {error, term()})) ->
    ok | {error, term()}.
write_file(Input, Output, Force, Writer) when is_function(Writer, 1) ->
    case validate_paths(Input, Output, Force) of
        {ok, InitialMode} ->
            case open_temp(Output, 1) of
                {ok, Temp, Device} ->
                    try
                        Result = case set_mode(Temp, InitialMode) of
                            ok ->
                                case run_writer(Device, Writer) of
                                    ok -> publish(Input, Output, Force, Temp);
                                    {error, Reason} -> {error, {write_failed, Reason}}
                                end;
                            {error, Reason} ->
                                case close_result(Device) of
                                    ok -> {error, {mode_failed, Reason}};
                                    {error, CloseReason} ->
                                        {error, {mode_and_close_failed,
                                                 Reason, CloseReason}}
                                end
                        end,
                        cleanup_result(Temp, Result)
                    catch
                        Class:CatchReason:Stack ->
                            _ = delete_owned(Temp),
                            erlang:raise(Class, CatchReason, Stack)
                    end;
                {error, Reason} -> {error, {temp_open_failed, Reason}}
            end;
        Error -> Error
    end.

cleanup_result(Temp, ok) ->
    case delete_owned(Temp) of
        ok -> ok;
        {error, Reason} -> {error, {cleanup_failed, Temp, Reason}}
    end;
cleanup_result(Temp, {error, _} = Result) ->
    case delete_owned(Temp) of
        ok -> Result;
        {error, Reason} -> {error, {cleanup_failed, Temp, Reason, Result}}
    end.

run_writer(Device, Writer) ->
    try Writer(Device) of
        ok -> close_result(Device);
        {error, _} = Error ->
            close_after_failure(Device, Error);
        Other ->
            close_after_failure(Device, {error, {bad_writer_result, Other}})
    catch
        Class:Reason:Stack ->
            case close_result(Device) of
                ok -> erlang:raise(Class, Reason, Stack);
                {error, CloseReason} ->
                    {error, {writer_exception_close_failed, Class,
                             Reason, CloseReason}}
            end
    end.

close_after_failure(Device, Failure) ->
    case close_result(Device) of
        ok -> Failure;
        {error, CloseReason} ->
            {error, {writer_and_close_failed, Failure, CloseReason}}
    end.

close_result(Device) ->
    case file:close(Device) of
        ok -> ok;
        {error, Reason} -> {error, {close_failed, Reason}}
    end.

publish(Input, Output, Force, Temp) ->
    case validate_paths(Input, Output, Force) of
        {ok, Mode} ->
            case set_mode(Temp, Mode) of
                ok -> publish_validated(Output, Force, Temp);
                {error, Reason} -> {error, {mode_failed, Reason}}
            end;
        Error -> Error
    end.

publish_validated(Output, true, Temp) ->
    case file:rename(Temp, Output) of
        ok -> ok;
        {error, Reason} -> {error, {publish_failed, Reason}}
    end;
publish_validated(Output, false, Temp) ->
    case file:make_link(Temp, Output) of
        ok ->
            case file:delete(Temp) of
                ok -> ok;
                {error, Reason} ->
                    {error, {published_cleanup_failed, Output, Temp, Reason}}
            end;
        {error, eexist} -> {error, {output_exists, Output}};
        {error, Reason} -> {error, {publish_failed, Reason}}
    end.

validate_paths(Input, Output, Force) ->
    case file:read_file_info(Input) of
        {ok, InputInfo} ->
            case same_path(Input, Output) of
                true -> {error, {input_output_alias, Output}};
                false -> validate_output(InputInfo, Output, Force)
            end;
        {error, enoent} -> {error, {input_not_found, Input}};
        {error, Reason} -> {error, {input_stat_failed, Input, Reason}}
    end.

validate_output(InputInfo, Output, Force) ->
    case file:read_link_info(Output) of
        {ok, #file_info{type = symlink}} ->
            {error, {output_symlink, Output}};
        {ok, #file_info{type = regular}} ->
            case file:read_file_info(Output) of
                {ok, OutputInfo} ->
                    case same_identity(InputInfo, OutputInfo) of
                        true -> {error, {input_output_alias, Output}};
                        false when Force -> {ok, OutputInfo#file_info.mode};
                        false -> {error, {output_exists, Output}}
                    end;
                {error, Reason} -> {error, {output_stat_failed, Output, Reason}}
            end;
        {ok, _Info} -> {error, {output_not_regular, Output}};
        {error, enoent} -> {ok, undefined};
        {error, Reason} -> {error, {output_stat_failed, Output, Reason}}
    end.

same_identity(#file_info{inode = Inode, major_device = Major,
                         minor_device = Minor},
              #file_info{inode = Inode, major_device = Major,
                         minor_device = Minor}) when Inode =/= 0 -> true;
same_identity(_, _) -> false.

same_path(Input, Output) -> normalized_path(Input) =:= normalized_path(Output).

normalized_path(Path) ->
    Parts = filename:split(filename:absname(Path)),
    filename:join(normalize_parts(Parts, [])).

normalize_parts([], Acc) -> lists:reverse(Acc);
normalize_parts(["/" | Rest], []) -> normalize_parts(Rest, ["/"]);
normalize_parts(["." | Rest], Acc) -> normalize_parts(Rest, Acc);
normalize_parts([".." | Rest], ["/" | _] = Acc) -> normalize_parts(Rest, Acc);
normalize_parts([".." | Rest], [_ | Acc]) -> normalize_parts(Rest, Acc);
normalize_parts([Part | Rest], Acc) -> normalize_parts(Rest, [Part | Acc]).

set_mode(_Path, undefined) -> ok;
set_mode(Path, Mode) -> file:change_mode(Path, Mode band 8#7777).

open_temp(Output, Attempt) when Attempt =< ?TEMP_ATTEMPTS ->
    Dir = filename:dirname(Output),
    Name = lists:flatten(io_lib:format(".rebar3_lfe-convert-~s-~B.tmp",
                                       [os:getpid(),
                                        erlang:unique_integer([positive])])),
    Temp = filename:join(Dir, Name),
    case file:open(Temp, [write, binary, exclusive]) of
        {ok, Device} -> {ok, Temp, Device};
        {error, eexist} -> open_temp(Output, Attempt + 1);
        {error, Reason} -> {error, Reason}
    end;
open_temp(_Output, _Attempt) -> {error, temp_name_collisions}.

delete_owned(Path) ->
    case file:delete(Path) of
        ok -> ok;
        {error, enoent} -> ok;
        {error, Reason} -> {error, Reason}
    end.
