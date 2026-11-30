-module(r3lfe_prv_run_escript).
-behaviour(provider).

-export([
    init/1,
    do/1,
    format_error/1
]).

%% Exported for provider tests
-ifdef(TEST).
-export([
    find_escript/1,
    determine_escript_path/1,
    parse_args/1
]).
-endif.

-include("r3lfe.hrl").

-define(PROVIDER, 'run-escript').
-define(DEPS, [{?NAMESPACE, escriptize}]).

%%====================================================================
%% Provider API
%%====================================================================

-spec init(rebar_state:t()) -> {ok, rebar_state:t()}.
init(State) ->
    Description = "Run an LFE escript",

    Provider = providers:create([
        {namespace, ?NAMESPACE},
        {name, ?PROVIDER},
        {module, ?MODULE},
        {bare, true},
        {deps, ?DEPS},
        {example, "rebar3 lfe run-escript -- arg1 arg2"},
        {opts, []},
        {short_desc, Description},
        {desc, info(Description)}
    ]),

    {ok, rebar_state:add_provider(State, Provider)}.

-spec do(rebar_state:t()) -> {ok, rebar_state:t()} | {error, string()}.
do(State) ->
    ?DEBUG("LFE run-escript provider starting", []),

    rebar_paths:set_paths([deps, plugins], State),

    try
        %% Find the escript
        EscriptPath = find_escript(State),

        case filelib:is_file(EscriptPath) of
            false ->
                {error, format_error({escript_not_found, EscriptPath})};
            true ->
                %% Get arguments
                Args = parse_args(State),

                %% Execute escript
                ?INFO("Running ~s with args: ~p", [EscriptPath, Args]),

                LfeConfig = rebar_state:get(State, lfe, []),
                Timeout = command_timeout(LfeConfig, infinity),
                Result = run_escript(EscriptPath, Args, Timeout),

                ?DEBUG("Escript result: ~p", [Result]),

                case Result of
                    ok ->
                        {ok, State};
                    {error, CommandReason} ->
                        {error, lists:flatten(format_error({execution_failed, CommandReason}))}
                end
        end
    catch
        throw:{error, Reason} ->
            {error, format_error(Reason)};
        error:Reason:Stack ->
            ?ERROR("Run-escript failed: ~p", [Reason]),
            ?DEBUG("Stack trace: ~p", [Stack]),
            {error, format_error({run_error, Reason})}
    end.

-spec format_error(term()) -> iolist().
format_error({escript_not_found, Path}) ->
    io_lib:format(
        "Escript not found: ~s~n"
        "Run 'rebar3 lfe escriptize' first to build the escript.",
        [Path]
    );
format_error({run_error, Reason}) ->
    io_lib:format("Escript execution failed: ~p", [Reason]);
format_error({execution_failed, {command_failed, Status}}) ->
    io_lib:format("Escript exited with status: ~p", [Status]);
format_error({execution_failed, command_timeout}) ->
    "Escript command timed out";
format_error({execution_failed, {command_start_failed, Reason}}) ->
    io_lib:format("Could not start escript: ~p", [Reason]);
format_error({execution_failed, {command_output_failed, Reason}}) ->
    io_lib:format("Could not stream escript output: ~p", [Reason]);
format_error({execution_failed, {command_cleanup_failed, Reason}}) ->
    io_lib:format("Escript child cleanup failed: ~p", [Reason]);
format_error({execution_failed, Reason}) ->
    io_lib:format("Escript execution failed: ~p", [Reason]);
format_error(Reason) ->
    io_lib:format("~p", [Reason]).

%%====================================================================
%% Internal functions
%%====================================================================

%% @doc Find the escript path from rebar3 state
-spec find_escript(rebar_state:t()) -> file:filename().
find_escript(State) ->
    case rebar_state:escript_path(State) of
        undefined ->
            %% Fallback: try to determine from config
            determine_escript_path(State);
        Path ->
            Path
    end.

%% @doc Determine escript path from configuration
-spec determine_escript_path(rebar_state:t()) -> file:filename_all().
determine_escript_path(State) ->
    %% Get escript name from config
    EscriptName = case rebar_state:get(State, escript_name, undefined) of
        undefined ->
            %% Use project app name as fallback
            case rebar_state:project_apps(State) of
                [AppInfo | _] ->
                    Name = rebar_app_info:name(AppInfo),
                    %% Name might be binary or atom
                    case is_binary(Name) of
                        true -> binary_to_list(Name);
                        false -> atom_to_list(Name)
                    end;
                [] ->
                    "escript"
            end;
        Name when is_atom(Name) ->
            atom_to_list(Name);
        Name ->
            Name
    end,

    %% Build path
    BaseDir = rebar_dir:base_dir(State),
    filename:join(BaseDir, EscriptName).

%% @doc Parse arguments after -- separator
-spec parse_args(rebar_state:t()) -> [string()].
parse_args(State) ->
    RawArgs = rebar_state:command_args(State),

    case lists:dropwhile(fun(X) -> X =/= "--" end, RawArgs) of
        [] -> [];
        ["--" | Args] -> Args
    end.

-spec run_escript(string(), [string()], pos_integer() | infinity) ->
    ok | {error, term()}.
run_escript(EscriptPath, Args, Timeout) ->
    r3lfe_command:run(EscriptPath, Args, Timeout).

-spec command_timeout(term(), pos_integer() | infinity) -> term().
command_timeout(Config, Default) when is_list(Config) ->
    proplists:get_value(command_timeout, Config, Default);
command_timeout(Other, _Default) ->
    {invalid_lfe_config, Other}.

-spec info(string()) -> iolist().
info(Description) ->
    io_lib:format(
        "~n~s~n"
        "~n"
        "Executes a previously built LFE escript. The escript must be built~n"
        "first using 'rebar3 lfe escriptize'.~n"
        "~n"
        "The escript path is determined from:~n"
        "  1. rebar3's internal escript_path~n"
        "  2. {escript_name, Name} in rebar.config~n"
        "  3. Project app name as fallback~n"
        "~n"
        "Arguments are passed directly to the escript's main/1 function.~n"
        "The escript stdin is not forwarded. Its output is streamed, and a~n"
        "nonzero exit status is reported as a command failure. The default~n"
        "timeout is infinity; {lfe, [{command_timeout, Milliseconds}]} sets~n"
        "an inactivity timeout (or use infinity explicitly).~n"
        "~n"
        "Examples:~n"
        "  rebar3 lfe run-escript~n"
        "  rebar3 lfe run-escript -- arg1 arg2~n"
        "  rebar3 lfe run-escript -- --verbose --output file.txt~n"
        "~n"
        "Build and run workflow:~n"
        "  rebar3 lfe escriptize     # Build escript~n"
        "  rebar3 lfe run-escript    # Run it~n"
        "~n"
        "Or directly:~n"
        "  ./_build/default/bin/myapp arg1 arg2~n",
        [Description]
    ).
