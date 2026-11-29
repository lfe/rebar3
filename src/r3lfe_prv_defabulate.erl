-module(r3lfe_prv_defabulate).
-behaviour(provider).

-export([
    init/1,
    do/1,
    format_error/1
]).

%% For testing
-export([
    info/1
]).

-include("r3lfe.hrl").

-define(PROVIDER, defabulate).
-define(DEPS, []).

%%====================================================================
%% Provider API
%%====================================================================

-spec init(rebar_state:t()) -> {ok, rebar_state:t()}.
init(State) ->
    Description = "Convert LFE data files to Erlang data files",

    Opts = [
        {input, $i, "input", string,
         "Input LFE file to convert"},
        {output, $o, "output", string,
         "Output Erlang file (defaults to <input>.erl)"},
        {force, $f, "force", boolean,
         "Overwrite output file if it exists"},
        {unwrap_list, undefined, "unwrap-list", boolean,
         "Unwrap one legacy list envelope"}
    ],

    Provider = providers:create([
        {namespace, ?NAMESPACE},
        {name, ?PROVIDER},
        {module, ?MODULE},
        {bare, true},
        {deps, ?DEPS},
        {example, "rebar3 lfe defabulate --input data.lfe"},
        {opts, Opts},
        {short_desc, Description},
        {desc, info(Description)}
    ]),

    {ok, rebar_state:add_provider(State, Provider)}.

-spec do(rebar_state:t()) -> {ok, rebar_state:t()} | {error, string()}.
do(State) ->
    ?DEBUG("LFE defabulate provider starting", []),

    rebar_paths:set_paths([deps, plugins], State),

    try
        %% Get options
        {Opts, _} = rebar_state:command_parsed_args(State),

        InputFile = proplists:get_value(input, Opts),
        OutputFile = determine_output_file(InputFile, Opts),
        Force = proplists:get_value(force, Opts, false),
        UnwrapList = proplists:get_value(unwrap_list, Opts, false),

        case InputFile of
            undefined ->
                {error, format_error(no_input_file)};
            _ ->
                %% Convert file
                ?INFO("Converting ~s to ~s", [InputFile, OutputFile]),

                case convert_file(InputFile, OutputFile, Force, UnwrapList) of
                    ok ->
                        ?INFO("Conversion successful!", []),
                        {ok, State};
                    {error, Reason} ->
                        {error, format_error(Reason)}
                end
        end
    catch
        throw:{error, ErrorReason} ->
            {error, format_error(ErrorReason)};
        error:ErrorReason:Stack ->
            ?ERROR("Defabulate failed: ~p", [ErrorReason]),
            ?DEBUG("Stack trace: ~p", [Stack]),
            {error, format_error({defabulate_error, ErrorReason})}
    end.

-spec format_error(term()) -> iolist().
format_error(no_input_file) ->
    "No input file specified. Use --input option:\n"
    "  rebar3 lfe defabulate --input data.lfe";
format_error({input_not_found, File}) ->
    io_lib:format("Input file not found: ~s", [File]);
format_error({output_exists, File}) ->
    io_lib:format(
        "Output file already exists: ~s~n"
        "Use --force to overwrite",
        [File]
    );
format_error({parse_error, File, Reason}) ->
    io_lib:format("Failed to parse ~s: ~p", [File, Reason]);
format_error({unrepresentable_term, Reason}) ->
    io_lib:format("LFE input produced a value that cannot be represented as an Erlang data term (~p)",
                  [Reason]);
format_error({write_error, File, Reason}) ->
    io_lib:format("Failed to write ~s: ~p", [File, Reason]);
format_error(invalid_list_envelope) ->
    "--unwrap-list requires exactly one proper-list form";
format_error({input_output_alias, File}) ->
    io_lib:format("Input and output refer to the same file: ~s", [File]);
format_error({output_symlink, File}) ->
    io_lib:format("Refusing to replace output symlink: ~s", [File]);
format_error({output_not_regular, File}) ->
    io_lib:format("Output is not a regular file: ~s", [File]);
format_error({conversion_error, Output, Reason}) ->
    io_lib:format("Failed to publish ~s: ~p", [Output, Reason]);
format_error({defabulate_error, Reason}) ->
    io_lib:format("Conversion failed: ~p", [Reason]);
format_error(Reason) ->
    io_lib:format("~p", [Reason]).

%%====================================================================
%% Internal functions
%%====================================================================

%% @doc Determine output file path
-spec determine_output_file(file:filename() | undefined, proplists:proplist()) ->
    file:filename() | undefined.
determine_output_file(undefined, _Opts) ->
    undefined;
determine_output_file(InputFile, Opts) ->
    case proplists:get_value(output, Opts) of
        undefined ->
            %% Default: replace .lfe with .erl
            filename:rootname(InputFile, ".lfe") ++ ".erl";
        OutputFile ->
            OutputFile
    end.

%% @doc Convert a single LFE file to Erlang format
-spec convert_file(file:filename(), file:filename(), boolean(), boolean()) ->
    ok | {error, term()}.
convert_file(InputFile, OutputFile, Force, UnwrapList) ->
    %% Validate input exists
    case filelib:is_file(InputFile) of
        false ->
            {error, {input_not_found, InputFile}};
        true ->
            do_conversion(InputFile, OutputFile, Force, UnwrapList)
    end.

%% @doc Perform the actual conversion
-spec do_conversion(file:filename(), file:filename(), boolean(), boolean()) ->
    ok | {error, term()}.
do_conversion(InputFile, OutputFile, Force, UnwrapList) ->
    ?DEBUG("Parsing LFE file: ~s", [InputFile]),

    %% Parse LFE file
    case lfe_io:read_file(InputFile) of
        {ok, Forms} ->
            ?DEBUG("Parsed ~p forms", [length(Forms)]),

            case output_terms(Forms, UnwrapList) of
                {ok, Terms} ->
                    case render_erlang(Terms) of
                        {ok, Bytes} ->
                            case r3lfe_conversion:write_file(
                                   InputFile, OutputFile, Force,
                                   fun(Device) -> file:write(Device, Bytes) end) of
                                ok -> ok;
                                {error, {output_exists, _} = Reason} ->
                                    {error, Reason};
                                {error, Reason} ->
                                    {error, {conversion_error, OutputFile, Reason}}
                            end;
                        {error, Reason} -> {error, Reason}
                    end;
                {error, Reason} -> {error, Reason}
            end;

        {error, Reason} ->
            {error, {parse_error, InputFile, Reason}}
    end.

-spec output_terms([term()], boolean()) -> {ok, [term()]} | {error, term()}.
output_terms(Forms, false) -> {ok, Forms};
output_terms([List], true) when is_list(List) ->
    case proper_list(List) of
        true -> {ok, List};
        false -> {error, invalid_list_envelope}
    end;
output_terms(_Forms, true) -> {error, invalid_list_envelope}.

-spec proper_list(term()) -> boolean().
proper_list([]) -> true;
proper_list([_ | Tail]) -> proper_list(Tail);
proper_list(_) -> false.

-spec render_erlang([term()]) -> {ok, binary()} | {error, term()}.
render_erlang(Terms) ->
    case render_terms(Terms, []) of
        {ok, Rendered} -> {ok, iolist_to_binary(lists:reverse(Rendered))};
        Error -> Error
    end.

render_terms([], Acc) -> {ok, Acc};
render_terms([Term | Rest], Acc) ->
    Form = io_lib:format("~tp.~n", [Term]),
    case unicode:characters_to_list(Form) of
        Chars when is_list(Chars) ->
            case erl_scan:string(Chars) of
                {ok, Tokens, _EndLocation} ->
                    case erl_parse:parse_term(Tokens) of
                        {ok, Term} ->
                            case unicode:characters_to_binary(Chars) of
                                Bytes when is_binary(Bytes) ->
                                    render_terms(Rest, [Bytes | Acc]);
                                _ -> {error, {unrepresentable_term, invalid_unicode}}
                            end;
                        _ -> {error, {unrepresentable_term, not_a_literal_term}}
                    end;
                _ -> {error, {unrepresentable_term, invalid_erlang_syntax}}
            end;
        _ -> {error, {unrepresentable_term, invalid_unicode}}
    end.

-spec info(string()) -> iolist().
info(Description) ->
    io_lib:format(
        "~n~s~n"
        "~n"
        "Converts LFE data files to Erlang data files. This is useful for:~n"
        "  - Converting LFE configuration to Erlang format~n"
        "  - Generating Erlang test data from LFE~n"
        "  - Data exchange between LFE and Erlang codebases~n"
        "  - Migration between languages~n"
        "~n"
        "The conversion parses LFE data structures and writes them as~n"
        "Erlang terms, one per line.~n"
        "~n"
        "Input Format (LFE):~n"
        "  ;; data.lfe~n"
        "  #(person \"Alice\" 30)~n"
        "  #(person \"Bob\" 25)~n"
        "~n"
        "Output Format (Erlang):~n"
        "  %% data.erl~n"
        "  {person,\"Alice\",30}.~n"
        "  {person,\"Bob\",25}.~n"
        "~n"
        "Options:~n"
        "  --input FILE    Input LFE file (required)~n"
        "  --output FILE   Output Erlang file (default: <input>.erl)~n"
        "  --force         Overwrite existing output file~n"
        "  --unwrap-list   Unwrap exactly one legacy list envelope~n"
        "~n"
        "Examples:~n"
        "  rebar3 lfe defabulate --input data.lfe~n"
        "  rebar3 lfe defabulate --input legacy.lfe --unwrap-list~n"
        "  rebar3 lfe defabulate --input data.lfe --output config.erl~n"
        "  rebar3 lfe defabulate -i data.lfe -o config.erl --force~n"
        "~n"
        "Note: Only data files are supported, not code modules.~n"
        "The input should contain LFE data structures, not function~n"
        "definitions or module declarations. Treat input as trusted:~n"
        "native LFE 2.2.2 reader expressions may execute while reading.~n"
        "The converter adds no further evaluation or macro-expansion pass.~n"
        "The default preserves each~n"
        "top-level form as one Erlang term. --unwrap-list is only for a~n"
        "single legacy list envelope. Replacing an output uses a new inode;~n"
        "ownership, ACLs, xattrs and crash durability are not preserved.~n",
        [Description]
    ).
