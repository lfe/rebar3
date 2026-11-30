#!/usr/bin/env escript
%% Parsed rebar.config rewrite used only by template_e2e.sh.
-mode(compile).

main(["rewrite", ConfigPath, GitUrl, Ref]) ->
    rewrite(ConfigPath, GitUrl, Ref);
main(["file-url", Path]) ->
    io:format("file://~ts~n", [uri_string:quote(Path, "/")]);
main(["verify-runtime", ProofPath, ExpectedBootstrap, ExpectedProvider,
      ExpectedRef, RunRoot, Checkout]) ->
    verify_runtime(ProofPath, ExpectedBootstrap, ExpectedProvider,
                   ExpectedRef, RunRoot, Checkout);
main(["assert-app", AppPath, Ebin | Modules]) ->
    assert_app(AppPath, Ebin, Modules);
main(["assert-pin", ConfigPath, GitUrl, Ref]) ->
    assert_pin(ConfigPath, GitUrl, Ref);
main(["assert-fixture", ConfigPath, GitUrl, Ref]) ->
    assert_fixture(ConfigPath, GitUrl, Ref);
main(_) ->
    io:format(standard_error,
              "usage: template_config.escript rewrite CONFIG FILE_URL FULL_SHA\n"
              "       template_config.escript file-url PATH\n"
              "       template_config.escript verify-runtime PROOF BOOTSTRAP_BEAM PROVIDER_BEAM FULL_SHA RUN_ROOT CHECKOUT\n"
              "       template_config.escript assert-app APP EBin MODULE...\n"
              "       template_config.escript assert-pin CONFIG FILE_URL FULL_SHA\n"
              "       template_config.escript assert-fixture CONFIG FILE_URL FULL_SHA~n", []),
    halt(2).

rewrite(ConfigPath, GitUrl, Ref) ->
    case re:run(Ref, "\\A[0-9a-f]{40}\\z", [{capture, none}]) of
        match -> ok;
        nomatch -> fail("candidate ref must be a full 40-character SHA")
    end,
    case file:consult(ConfigPath) of
        {ok, Terms} ->
            {Updated, Count} = rewrite_terms(Terms, GitUrl, Ref, 0, []),
            case Count of
                0 -> fail("rebar.config has no rebar3_lfe entry to replace");
                _ -> write_terms(ConfigPath, lists:reverse(Updated))
            end;
        {error, Reason} -> fail(io_lib:format("cannot consult ~ts: ~p", [ConfigPath, Reason]))
    end.

rewrite_terms([], _GitUrl, _Ref, Count, Acc) -> {Acc, Count};
rewrite_terms([{Key, Plugins} | Rest], GitUrl, Ref, Count, Acc)
  when (Key =:= plugins orelse Key =:= project_plugins), is_list(Plugins) ->
    Candidate = {rebar3_lfe, {git, GitUrl, {ref, Ref}}},
    {Rewritten, Replaced} = replace_candidate_plugins(Plugins, Candidate, 0, []),
    rewrite_terms(Rest, GitUrl, Ref, Count + Replaced,
                  [{Key, Rewritten} | Acc]);
rewrite_terms([Term | Rest], GitUrl, Ref, Count, Acc) ->
    rewrite_terms(Rest, GitUrl, Ref, Count, [Term | Acc]).

replace_candidate_plugins([], _Candidate, Count, Acc) -> {lists:reverse(Acc), Count};
replace_candidate_plugins([rebar3_lfe | Rest], Candidate, Count, Acc) ->
    replace_candidate_plugins(Rest, Candidate, Count + 1, [Candidate | Acc]);
replace_candidate_plugins([{rebar3_lfe, _} | Rest], Candidate, Count, Acc) ->
    replace_candidate_plugins(Rest, Candidate, Count + 1, [Candidate | Acc]);
replace_candidate_plugins([Plugin | Rest], Candidate, Count, Acc) ->
    replace_candidate_plugins(Rest, Candidate, Count, [Plugin | Acc]).

write_terms(ConfigPath, Terms) ->
    TempPath = ConfigPath ++ ".candidate.tmp",
    Data = [io_lib:format("~tp.~n", [Term]) || Term <- Terms],
    case file:write_file(TempPath, Data, [binary]) of
        ok ->
            case file:rename(TempPath, ConfigPath) of
                ok -> ok;
                {error, Reason} -> fail(io_lib:format("cannot replace ~ts: ~p", [ConfigPath, Reason]))
            end;
        {error, Reason} -> fail(io_lib:format("cannot write ~ts: ~p", [TempPath, Reason]))
    end.

fail(Message) ->
    io:format(standard_error, "template config error: ~ts~n", [Message]),
    halt(1).

verify_runtime(ProofPath, ExpectedBootstrap, ExpectedProvider,
               ExpectedRef, RunRoot, Checkout) ->
    {ok, ProofBinary} = file:read_file(ProofPath),
    Loaded = binary_to_term(ProofBinary, [safe]),
    verify_module(rebar3_lfe, Loaded, ExpectedBootstrap, Checkout, RunRoot),
    verify_module(r3lfe_prv_compile, Loaded, ExpectedProvider, Checkout, RunRoot),
    io:format("ref=~ts~nbootstrap=matched~ncompile_provider=matched~n",
              [ExpectedRef]).

verify_module(Module, Loaded, ExpectedBeam, Checkout, RunRoot) ->
    {Module, LoadedPath, LoadedMd5} = lists:keyfind(Module, 1, Loaded),
    CheckoutEbin = filename:join(Checkout, "ebin"),
    ExpectedPath = filename:join(CheckoutEbin, atom_to_list(Module) ++ ".beam"),
    true = (filename:absname(LoadedPath) =:= filename:absname(ExpectedPath)),
    true = filelib:is_regular(ExpectedPath),
    true = filelib:is_regular(ExpectedBeam),
    {ok, {Module, ExpectedMd5}} = beam_lib:md5(ExpectedBeam),
    true = (LoadedMd5 =:= ExpectedMd5),
    true = path_within(LoadedPath, RunRoot),
    io:format("module=~p loaded=~ts expected=~ts md5=matched~n",
              [Module, LoadedPath, ExpectedPath]).

path_within(Path, Parent) ->
    AbsPath = filename:absname(Path),
    AbsParent = filename:absname(Parent),
    lists:prefix(AbsParent ++ "/", AbsPath).

assert_app(AppPath, Ebin, Modules) ->
    {ok, [{application, _Name, Properties}]} = file:consult(AppPath),
    {modules, AppModules} = lists:keyfind(modules, 1, Properties),
    lists:foreach(
      fun(ModuleName) ->
          Module = list_to_atom(ModuleName),
          true = lists:member(Module, AppModules),
          true = filelib:is_regular(filename:join(Ebin, ModuleName ++ ".beam")),
          io:format("app_module=~ts beam=present~n", [ModuleName])
      end, Modules).

assert_pin(ConfigPath, GitUrl, Ref) ->
    {ok, Terms} = file:consult(ConfigPath),
    Expected = {rebar3_lfe, {git, GitUrl, {ref, Ref}}},
    Entries = candidate_entries(Terms, []),
    case Entries of
        [] -> fail("no rebar3_lfe plugin entry in plugins/project_plugins");
        _ ->
            case lists:all(fun(Entry) -> Entry =:= Expected end, Entries) of
                true -> io:format("pin_entries=~p exact=~p~n", [length(Entries), Expected]);
                false -> fail(io_lib:format("candidate plugin entries differ from expected local URL/ref: ~p",
                                            [Entries]))
            end
    end.

candidate_entries([], Acc) -> lists:reverse(Acc);
candidate_entries([{Key, Plugins} | Rest], Acc)
  when (Key =:= plugins orelse Key =:= project_plugins), is_list(Plugins) ->
    Found = [Plugin || Plugin <- Plugins,
                       Plugin =:= rebar3_lfe orelse
                       (is_tuple(Plugin) andalso tuple_size(Plugin) > 0 andalso
                        element(1, Plugin) =:= rebar3_lfe)],
    candidate_entries(Rest, lists:reverse(Found) ++ Acc);
candidate_entries([_Term | Rest], Acc) -> candidate_entries(Rest, Acc).

assert_fixture(ConfigPath, GitUrl, Ref) ->
    {ok, Terms} = file:consult(ConfigPath),
    Candidate = {rebar3_lfe, {git, GitUrl, {ref, Ref}}},
    Expected = [
        {plugins, [{unrelated_plugin, "~> 1.0"}]},
        {project_plugins, [{first_plugin, "~> 2.0"}, Candidate,
                           {last_plugin, "~> 3.0"}]},
        {provider_hooks, [{pre, [{compile, {lfe, compile}}]}]}
    ],
    case Terms =:= Expected of
        true -> io:format("fixture_terms=exact~n", []);
        false -> fail(io_lib:format("parsed rewrite fixture terms differ: ~p", [Terms]))
    end.
