-module(r3lfe_conversion_SUITE).

-include_lib("common_test/include/ct.hrl").
-include_lib("stdlib/include/assert.hrl").
-include_lib("kernel/include/file.hrl").

-export([all/0, init_per_testcase/2, end_per_testcase/2]).
-export([sibling_temp_and_delayed_publication/1,
         concurrent_creator_wins/1,
         concurrent_publishers_do_not_clobber/1,
         input_aliases_and_symlinks_rejected/1,
         writer_failure_preserves_destination/1,
         writer_exception_preserves_destination/1,
         publication_failure_preserves_destination/1,
         replacement_preserves_mode/1]).

all() -> [sibling_temp_and_delayed_publication,
          concurrent_creator_wins,
          concurrent_publishers_do_not_clobber,
          input_aliases_and_symlinks_rejected,
          writer_failure_preserves_destination,
          writer_exception_preserves_destination,
          publication_failure_preserves_destination,
          replacement_preserves_mode].

init_per_testcase(_Case, Config) ->
    Dir = test_utils:create_temp_dir("conversion_publish"),
    [{test_dir, Dir} | Config].

end_per_testcase(_Case, Config) ->
    test_utils:cleanup_temp_dir(?config(test_dir, Config)),
    ok.

sibling_temp_and_delayed_publication(Config) ->
    Root = ?config(test_dir, Config),
    lists:foreach(
      fun(Name) ->
          Dir = filename:join(Root, Name),
          ok = file:make_dir(Dir),
          Input = filename:join(Dir, "input"),
          Output = filename:join(Dir, "output"),
          ok = file:write_file(Input, <<"input">>),
          ok = file:write_file(Output, <<"OLD">>),
          Parent = self(),
          Writer = fun(_Fd) ->
              Parent ! {writer_ready, self()},
              receive continue_writer -> ok end
          end,
          {Pid, Ref} = spawn_monitor(fun() ->
              Result = r3lfe_conversion:write_file(Input, Output, true, Writer),
              Parent ! {writer_done, self(), Result}
          end),
          receive {writer_ready, Pid} -> ok after 5000 -> ct:fail(writer_timeout) end,
          {ok, <<"OLD">>} = file:read_file(Output),
          {ok, Names} = file:list_dir(Dir),
          Temps = [N || N <- Names, lists:prefix(".rebar3_lfe-convert-", N)],
          ?assertEqual(1, length(Temps)),
          ?assert(lists:member("input", Names)),
          ?assert(lists:member("output", Names)),
          Pid ! continue_writer,
          receive {writer_done, Pid, Result} -> ?assertEqual(ok, Result)
          after 5000 -> ct:fail(publish_timeout) end,
          receive {'DOWN', Ref, process, Pid, normal} -> ok
          after 5000 -> ct:fail(monitor_timeout) end,
          {ok, <<"">>} = file:read_file(Output),
          {ok, After} = file:list_dir(Dir),
          ?assertEqual([], [N || N <- After,
                                 lists:prefix(".rebar3_lfe-convert-", N)])
      end,
      ["first", "second"]),
    ok.

concurrent_creator_wins(Config) ->
    Dir = ?config(test_dir, Config),
    Input = filename:join(Dir, "input"),
    Output = filename:join(Dir, "output"),
    ok = file:write_file(Input, <<"source">>),
    Parent = self(),
    Writer = fun(_Fd) ->
        Parent ! {writer_ready, self()},
        receive continue_writer -> file:write(_Fd, <<"OURS">>) end
    end,
    {Pid, Ref} = spawn_monitor(fun() ->
        Result = r3lfe_conversion:write_file(Input, Output, false, Writer),
        Parent ! {writer_done, self(), Result}
    end),
    receive {writer_ready, Pid} -> ok after 5000 -> ct:fail(writer_timeout) end,
    ok = file:write_file(Output, <<"OTHER-WRITER">>),
    Pid ! continue_writer,
    receive
        {writer_done, Pid, {error, {output_exists, Output}}} -> ok
    after 5000 -> ct:fail(publish_timeout)
    end,
    receive {'DOWN', Ref, process, Pid, normal} -> ok
    after 5000 -> ct:fail(monitor_timeout) end,
    ?assertEqual({ok, <<"OTHER-WRITER">>}, file:read_file(Output)),
    {ok, Names} = file:list_dir(Dir),
    ?assertEqual([], [N || N <- Names,
                           lists:prefix(".rebar3_lfe-convert-", N)]),
    ok.

concurrent_publishers_do_not_clobber(Config) ->
    Dir = ?config(test_dir, Config),
    Input = filename:join(Dir, "input"),
    Output = filename:join(Dir, "output"),
    ok = file:write_file(Input, <<"source">>),
    Parent = self(),
    Start = fun(Tag, Bytes) ->
        spawn_monitor(fun() ->
            Writer = fun(Fd) ->
                Parent ! {writer_ready, Tag, self()},
                receive {continue_writer, Tag} -> file:write(Fd, Bytes) end
            end,
            Result = r3lfe_conversion:write_file(Input, Output, false, Writer),
            Parent ! {writer_done, Tag, self(), Result}
        end)
    end,
    {Left, LeftRef} = Start(left, <<"LEFT">>),
    {Right, RightRef} = Start(right, <<"RIGHT">>),
    receive {writer_ready, left, Left} -> ok
    after 5000 -> ct:fail(left_writer_timeout) end,
    receive {writer_ready, right, Right} -> ok
    after 5000 -> ct:fail(right_writer_timeout) end,
    Left ! {continue_writer, left},
    Right ! {continue_writer, right},
    LeftResult = receive {writer_done, left, Left, R1} -> R1
                 after 5000 -> ct:fail(left_publish_timeout) end,
    RightResult = receive {writer_done, right, Right, R2} -> R2
                  after 5000 -> ct:fail(right_publish_timeout) end,
    ?assertEqual(1, length([ok || ok <- [LeftResult, RightResult]])),
    ?assert(lists:member({error, {output_exists, Output}},
                         [LeftResult, RightResult])),
    receive {'DOWN', LeftRef, process, Left, normal} -> ok
    after 5000 -> ct:fail(left_monitor_timeout) end,
    receive {'DOWN', RightRef, process, Right, normal} -> ok
    after 5000 -> ct:fail(right_monitor_timeout) end,
    {ok, Bytes} = file:read_file(Output),
    ?assert(lists:member(Bytes, [<<"LEFT">>, <<"RIGHT">>])),
    {ok, Names} = file:list_dir(Dir),
    ?assertEqual([], [N || N <- Names,
                           lists:prefix(".rebar3_lfe-convert-", N)]),
    ok.

input_aliases_and_symlinks_rejected(Config) ->
    Dir = ?config(test_dir, Config),
    Input = filename:join(Dir, "input"),
    Alias = filename:join(Dir, "alias"),
    Link = filename:join(Dir, "link"),
    ok = file:write_file(Input, <<"KEEP">>),
    ok = file:make_link(Input, Alias),
    ?assertMatch({error, {input_output_alias, _}},
                 r3lfe_conversion:write_file(Input, Alias, true,
                   fun(Fd) -> file:write(Fd, <<"bad">>) end)),
    ok = file:make_symlink(Input, Link),
    ?assertMatch({error, {output_symlink, _}},
                 r3lfe_conversion:write_file(Input, Link, true,
                   fun(Fd) -> file:write(Fd, <<"bad">>) end)),
    LinkDir = filename:join(Dir, "parent-link"),
    ok = file:make_symlink(Dir, LinkDir),
    ?assertMatch({error, {input_output_alias, _}},
                 r3lfe_conversion:write_file(
                   Input, filename:join(LinkDir, "input"), true,
                   fun(Fd) -> file:write(Fd, <<"bad">>) end)),
    ?assertEqual({ok, <<"KEEP">>}, file:read_file(Input)),
    ok.

writer_failure_preserves_destination(Config) ->
    Dir = ?config(test_dir, Config),
    Input = filename:join(Dir, "input"),
    Output = filename:join(Dir, "output"),
    ok = file:write_file(Input, <<"source">>),
    ok = file:write_file(Output, <<"OLD">>),
    Writer = fun(Fd) ->
        ok = file:write(Fd, <<"PARTIAL">>),
        {error, enospc}
    end,
    ?assertEqual({error, {write_failed, enospc}},
                 r3lfe_conversion:write_file(Input, Output, true, Writer)),
    ?assertEqual({ok, <<"OLD">>}, file:read_file(Output)),
    {ok, Names} = file:list_dir(Dir),
    ?assertEqual([], [N || N <- Names,
                           lists:prefix(".rebar3_lfe-convert-", N)]),
    ok.

writer_exception_preserves_destination(Config) ->
    Dir = ?config(test_dir, Config),
    Input = filename:join(Dir, "input"),
    Output = filename:join(Dir, "output"),
    ok = file:write_file(Input, <<"source">>),
    ok = file:write_file(Output, <<"OLD">>),
    Writer = fun(Fd) ->
        ok = file:write(Fd, <<"PARTIAL">>),
        erlang:error(writer_boom)
    end,
    ?assertError(writer_boom,
                 r3lfe_conversion:write_file(Input, Output, true, Writer)),
    ?assertEqual({ok, <<"OLD">>}, file:read_file(Output)),
    {ok, Names} = file:list_dir(Dir),
    ?assertEqual([], [N || N <- Names,
                           lists:prefix(".rebar3_lfe-convert-", N)]),
    ok.

publication_failure_preserves_destination(Config) ->
    Dir = ?config(test_dir, Config),
    Input = filename:join(Dir, "input"),
    Output = filename:join(Dir, "output"),
    ok = file:write_file(Input, <<"source">>),
    Writer = fun(Fd) ->
        ok = file:write(Fd, <<"COMPLETE">>),
        {ok, Names} = file:list_dir(Dir),
        [TempName] = [N || N <- Names,
                           lists:prefix(".rebar3_lfe-convert-", N)],
        ok = file:delete(filename:join(Dir, TempName)),
        ok
    end,
    ?assertMatch({error, {publish_failed, _}},
                 r3lfe_conversion:write_file(Input, Output, false, Writer)),
    ?assertEqual({error, enoent}, file:read_file(Output)),
    ok.

replacement_preserves_mode(Config) ->
    Dir = ?config(test_dir, Config),
    Input = filename:join(Dir, "input"),
    Output = filename:join(Dir, "output"),
    ok = file:write_file(Input, <<"source">>),
    ok = file:write_file(Output, <<"OLD">>),
    ok = file:change_mode(Output, 8#640),
    ok = r3lfe_conversion:write_file(Input, Output, true,
           fun(Fd) -> file:write(Fd, <<"NEW">>) end),
    {ok, #file_info{mode = Mode}} = file:read_file_info(Output),
    ?assertEqual(8#640, Mode band 8#777),
    ?assertEqual({ok, <<"NEW">>}, file:read_file(Output)),
    ok.
