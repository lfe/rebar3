-module(r3lfe_prv_do).
-behaviour(provider).

-export([init/1, do/1, format_error/1]).

-include("r3lfe.hrl").

-define(PROVIDER, do).

-spec init(rebar_state:t()) -> {ok, rebar_state:t()}.
init(State) ->
    Description = "Run native rebar3 tasks in the LFE namespace",
    Provider = providers:create([
        {namespace, ?NAMESPACE},
        {name, ?PROVIDER},
        {module, ?MODULE},
        {bare, true},
        {deps, []},
        {example, "rebar3 lfe do run-escript -- arg1 arg2"},
        {opts, []},
        {short_desc, Description},
        {desc, Description}
    ]),
    {ok, rebar_state:add_provider(State, Provider)}.

-spec do(rebar_state:t()) -> {ok, rebar_state:t()} | {error, term()}.
do(State) ->
    case rebar_state:command_args(State) of
        ["run-escript", "--" | RawArgs] ->
            rebar_prv_do:do_tasks([{"run-escript", ["--" | RawArgs]}], State);
        ["run-release", "--" | RawArgs] ->
            rebar_prv_do:do_tasks([{"run-release", ["--" | RawArgs]}], State);
        _OtherArgs ->
            rebar_prv_do:do(State)
    end.

-spec format_error(term()) -> iolist().
format_error(Reason) ->
    io_lib:format("~p", [Reason]).
