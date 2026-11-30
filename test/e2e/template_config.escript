#!/usr/bin/env escript
%% Parsed rebar.config rewrite used only by template_e2e.sh.
-mode(compile).

main([rewrite, ConfigPath, GitUrl, Ref]) ->
    rewrite(ConfigPath, GitUrl, Ref);
main([file-url, Path]) ->
    io:format("file://~ts~n", [uri_string:quote(Path)]);
main([verify-runtime, ProofPath, ExpectedBeam, ExpectedRef, RunRoot, Checkout]) ->
    verify_runtime(ProofPath, ExpectedBeam, ExpectedRef, RunRoot, Checkout);
main([assert-app, AppPath, Ebin | Modules]) ->
    assert_app(AppPath, Ebin, Modules);
main(_) ->
    io:format(standard_error,
              "usage: template_config.escript rewrite CONFIG FILE_URL FULL_SHA\n"
              "       template_config.escript file-url PATH\n"
              "       template_config.escript verify-runtime PROOF EXPECTED_BEAM FULL_SHA RUN_ROOT CHECKOUT\n"
              "       template_config.escript assert-app APP EBin MODULE...~n", []),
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
  when Key =:= plugins; Key =:= project_plugins, is_list(Plugins) ->
    {Filtered, Removed} = remove_candidate_plugins(Plugins, [] , 0),
    Candidate = {rebar3_lfe, {git, GitUrl, {ref, Ref}}},
    rewrite_terms(Rest, GitUrl, Ref, Count + Removed,
                  [{Key, [Candidate | Filtered]} | Acc]);
rewrite_terms([Term | Rest], GitUrl, Ref, Count, Acc) ->
    rewrite_terms(Rest, GitUrl, Ref, Count, [Term | Acc]).

remove_candidate_plugins([], Acc, Count) -> {lists:reverse(Acc), Count};
remove_candidate_plugins([rebar3_lfe | Rest], Acc, Count) ->
    remove_candidate_plugins(Rest, Acc, Count + 1);
remove_candidate_plugins([{rebar3_lfe, _} | Rest], Acc, Count) ->
    remove_candidate_plugins(Rest, Acc, Count + 1);
remove_candidate_plugins([Plugin | Rest], Acc, Count) ->
    remove_candidate_plugins(Rest, [Plugin | Acc], Count).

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

verify_runtime(ProofPath, ExpectedBeam, ExpectedRef, RunRoot, Checkout) ->
    {ok, ProofBinary} = file:read_file(ProofPath),
    {LoadedPath, LoadedMd5} = binary_to_term(ProofBinary, [safe]),
    ExpectedPrefix = filename:join(Checkout, "_build/default/lib/rebar3_lfe/ebin"),
    ExpectedPath = filename:join(ExpectedPrefix, "r3lfe_prv_compile.beam"),
    true = path_within(LoadedPath, ExpectedPrefix),
    true = filelib:is_regular(LoadedPath),
    true = filelib:is_regular(ExpectedBeam),
    {ok, {r3lfe_prv_compile, ExpectedMd5}} = beam_lib:md5(ExpectedBeam),
    true = (LoadedMd5 =:= ExpectedMd5),
    true = path_within(LoadedPath, RunRoot),
    io:format("loaded_path=~ts~nexpected_path=~ts~nref=~ts~nmd5=matched~n",
              [LoadedPath, ExpectedPath, ExpectedRef]).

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
