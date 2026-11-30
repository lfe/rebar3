-module(r3lfe_prv_do_SUITE).

-include_lib("common_test/include/ct.hrl").
-include_lib("stdlib/include/assert.hrl").

-export([all/0, init_per_suite/1, end_per_suite/1]).
-export([namespaced_do_provider_registers/1, raw_escript_vector_uses_native_dispatch/1,
         raw_release_vector_uses_native_dispatch/1,
         legacy_release_vector_delegates_to_native_do/1,
         other_vectors_delegate_to_native_do/1, do/1]).

all() ->
    [namespaced_do_provider_registers,
     raw_escript_vector_uses_native_dispatch,
     raw_release_vector_uses_native_dispatch,
     legacy_release_vector_delegates_to_native_do,
     other_vectors_delegate_to_native_do].

init_per_suite(Config) ->
    Config.

end_per_suite(_Config) ->
    ok.

namespaced_do_provider_registers(_Config) ->
    {ok, State} = r3lfe_prv_do:init(rebar_state:new()),
    ?assert(lists:any(fun(Provider) ->
        providers:module(Provider) =:= r3lfe_prv_do andalso
        providers:namespace(Provider) =:= lfe andalso
        providers:impl(Provider) =:= do
    end, rebar_state:providers(State))),
    ok.

raw_escript_vector_uses_native_dispatch(_Config) ->
    Vector = ["run-escript", "--", "hello world", "", ",", "quote'and\""],
    State0 = rebar_state:namespace(register_spy(rebar_state:new(), 'run-escript'), lfe),
    State = rebar_state:command_args(State0, Vector),
    ?assertMatch({ok, _}, r3lfe_prv_do:do(State)),
    receive
        {native_task_ran, ["--", "hello world", "", ",", "quote'and\""]} -> ok
    after 1000 -> ct:fail(native_run_escript_task_not_dispatched)
    end.

raw_release_vector_uses_native_dispatch(_Config) ->
    Vector = ["escript", "bin/script with spaces.escript", "hello world", "", ",",
              "quote'and\"", "; touch must-not-exist",
              "$(touch also-must-not-exist)"],
    State0 = rebar_state:namespace(register_spy(rebar_state:new(), 'run-release'), lfe),
    State = rebar_state:command_args(State0, ["run-release", "--" | Vector]),
    ?assertMatch({ok, _}, r3lfe_prv_do:do(State)),
    receive
        {native_task_ran, ["--" | Vector]} -> ok
    after 1000 -> ct:fail(native_run_release_task_not_dispatched)
    end.

legacy_release_vector_delegates_to_native_do(_Config) ->
    Vector = ["run-release", "escript", "script.escript", "123", ",", "versions"],
    State0 = rebar_state:namespace(
        register_spy(register_spy(rebar_state:new(), 'run-release'), versions), lfe),
    State = rebar_state:command_args(State0, Vector),
    ?assertMatch({ok, _}, r3lfe_prv_do:do(State)),
    receive
        {native_task_ran, ["123", "script.escript", "escript"]} -> ok
    after 1000 -> ct:fail(legacy_release_vector_did_not_use_native_dispatch)
    end,
    receive
        {native_task_ran, []} -> ok
    after 1000 -> ct:fail(legacy_comma_chain_did_not_dispatch_following_task)
    end.

other_vectors_delegate_to_native_do(_Config) ->
    State0 = rebar_state:namespace(register_spy(rebar_state:new(), versions), lfe),
    State = rebar_state:command_args(State0, ["versions"]),
    ?assertMatch({ok, _}, r3lfe_prv_do:do(State)),
    receive
        {native_task_ran, []} -> ok
    after 1000 -> ct:fail(native_do_did_not_delegate)
    end.

do(State) ->
    Args = rebar_state:command_args(State),
    self() ! {native_task_ran, Args},
    {ok, State}.

register_spy(State, Name) ->
    Provider = providers:create([
        {namespace, lfe},
        {name, Name},
        {module, ?MODULE},
        {bare, true},
        {deps, []},
        {opts, []}
    ]),
    rebar_state:add_provider(State, Provider).
