-module(r3lfe_prv_defabulate_SUITE).

-include_lib("common_test/include/ct.hrl").
-include_lib("stdlib/include/assert.hrl").

%% CT callbacks
-export([
    all/0,
    init_per_suite/1,
    end_per_suite/1,
    init_per_testcase/2,
    end_per_testcase/2
]).

%% Test cases
-export([
    defabulate_provider_registers/1,
    defabulate_simple_data/1,
    defabulate_complex_data/1,
    defabulate_with_output_option/1,
    defabulate_force_overwrite/1,
    defabulate_no_input_error/1,
    defabulate_input_not_found_error/1,
    defabulate_output_exists_error/1,
    defabulate_multiple_forms/1,
    defabulate_nested_structures/1,
    defabulate_format_error_variants/1,
    defabulate_parse_error/1,
    defabulate_single_form_list/1,
    defabulate_single_form_nonlist/1,
    defabulate_preserves_terms_and_shape/1,
    defabulate_explicit_list_unwrap/1,
    defabulate_unwrap_rejects_invalid_envelopes/1,
    defabulate_empty_unwrapped_list/1,
    defabulate_native_latin1_bytes/1,
    defabulate_rejects_unrepresentable_reader_values/1,
    defabulate_info_output/1
]).

%%====================================================================
%% CT Callbacks
%%====================================================================

all() ->
    [
        defabulate_provider_registers,
        defabulate_simple_data,
        defabulate_complex_data,
        defabulate_with_output_option,
        defabulate_force_overwrite,
        defabulate_no_input_error,
        defabulate_input_not_found_error,
        defabulate_output_exists_error,
        defabulate_multiple_forms,
        defabulate_nested_structures,
        defabulate_format_error_variants,
        defabulate_parse_error,
        defabulate_single_form_list,
        defabulate_single_form_nonlist,
        defabulate_preserves_terms_and_shape,
        defabulate_explicit_list_unwrap,
        defabulate_unwrap_rejects_invalid_envelopes,
        defabulate_empty_unwrapped_list,
        defabulate_native_latin1_bytes,
        defabulate_rejects_unrepresentable_reader_values,
        defabulate_info_output
    ].

init_per_suite(Config) ->
    application:ensure_all_started(lfe),
    Config.

end_per_suite(_Config) ->
    ok.

init_per_testcase(_TestCase, Config) ->
    TestDir = test_utils:create_temp_dir("defabulate"),
    [{test_dir, TestDir} | Config].

end_per_testcase(_TestCase, Config) ->
    TestDir = ?config(test_dir, Config),
    test_utils:cleanup_temp_dir(TestDir),
    ok.

%%====================================================================
%% Test Cases
%%====================================================================

defabulate_provider_registers(_Config) ->
    State = rebar_state:new(),

    {ok, State1} = r3lfe_prv_defabulate:init(State),

    Providers = rebar_state:providers(State1),

    %% Should have at least one provider
    ?assert(length(Providers) > 0, "Confabulate provider should be registered"),

    ok.

defabulate_simple_data(Config) ->
    TestDir = ?config(test_dir, Config),

    %% Create simple LFE data file
    InputFile = filename:join(TestDir, "simple.lfe"),
    test_utils:write_file(InputFile,
        "#(person \"Alice\" 30)\n"
        "#(person \"Bob\" 25)\n"
    ),

    %% Run confabulate
    State = rebar_state:new(),
    State1 = rebar_state:command_parsed_args(State, {[{input, InputFile}], []}),

    Result = r3lfe_prv_defabulate:do(State1),

    ?assertMatch({ok, _}, Result),

    %% Check output file exists
    OutputFile = filename:join(TestDir, "simple.erl"),
    ?assert(filelib:is_file(OutputFile)),

    %% Verify content
    {ok, Content} = file:read_file(OutputFile),
    ContentStr = binary_to_list(Content),

    ?assert(string:find(ContentStr, "{person,") =/= nomatch),
    ?assert(string:find(ContentStr, "Alice") =/= nomatch),
    ?assert(string:find(ContentStr, "Bob") =/= nomatch),

    ok.

defabulate_complex_data(Config) ->
    TestDir = ?config(test_dir, Config),

    %% Create complex LFE data
    InputFile = filename:join(TestDir, "complex.lfe"),
    test_utils:write_file(InputFile,
        "#(name \"Project\")\n"
        "#(version \"1.0.0\")\n"
        "#(deps (#(lfe \"~> 2.0\")\n"
        "        #(cowboy \"2.9.0\")))\n"
    ),

    State = rebar_state:new(),
    State1 = rebar_state:command_parsed_args(State, {[{input, InputFile}], []}),

    Result = r3lfe_prv_defabulate:do(State1),

    ?assertMatch({ok, _}, Result),

    %% Verify output
    OutputFile = filename:join(TestDir, "complex.erl"),
    ?assert(filelib:is_file(OutputFile)),

    {ok, Content} = file:read_file(OutputFile),
    ContentStr = binary_to_list(Content),

    ?assert(string:find(ContentStr, "name") =/= nomatch),
    ?assert(string:find(ContentStr, "deps") =/= nomatch),

    ok.

defabulate_with_output_option(Config) ->
    TestDir = ?config(test_dir, Config),

    InputFile = filename:join(TestDir, "data.lfe"),
    OutputFile = filename:join(TestDir, "custom.erl"),

    test_utils:write_file(InputFile, "(#(test data))\n"),

    State = rebar_state:new(),
    State1 = rebar_state:command_parsed_args(State, {
        [{input, InputFile}, {output, OutputFile}], []
    }),

    Result = r3lfe_prv_defabulate:do(State1),

    ?assertMatch({ok, _}, Result),

    %% Should use custom output name
    ?assert(filelib:is_file(OutputFile)),
    ?assertNot(filelib:is_file(filename:join(TestDir, "data.erl"))),

    ok.

defabulate_force_overwrite(Config) ->
    TestDir = ?config(test_dir, Config),

    InputFile = filename:join(TestDir, "data.lfe"),
    OutputFile = filename:join(TestDir, "data.erl"),

    test_utils:write_file(InputFile, "(#(new data))\n"),

    %% Create existing output file
    test_utils:write_file(OutputFile, "{old, data}.\n"),

    %% Without force, should error
    State = rebar_state:new(),
    State1 = rebar_state:command_parsed_args(State, {[{input, InputFile}], []}),

    Result1 = r3lfe_prv_defabulate:do(State1),
    ?assertMatch({error, _}, Result1),

    %% With force, should succeed
    State2 = rebar_state:command_parsed_args(State, {
        [{input, InputFile}, {force, true}], []
    }),

    Result2 = r3lfe_prv_defabulate:do(State2),
    ?assertMatch({ok, _}, Result2),

    %% Verify new content
    {ok, Content} = file:read_file(OutputFile),
    ContentStr = binary_to_list(Content),

    ?assert(string:find(ContentStr, "new") =/= nomatch),
    ?assert(string:find(ContentStr, "old") =:= nomatch),

    ok.

defabulate_no_input_error(_Config) ->
    State = rebar_state:new(),
    State1 = rebar_state:command_parsed_args(State, {[], []}),

    Result = r3lfe_prv_defabulate:do(State1),

    ?assertMatch({error, _}, Result),

    {error, ErrorMsg} = Result,
    ?assert(string:find(ErrorMsg, "No input") =/= nomatch),

    ok.

defabulate_input_not_found_error(Config) ->
    TestDir = ?config(test_dir, Config),

    InputFile = filename:join(TestDir, "nonexistent.lfe"),

    State = rebar_state:new(),
    State1 = rebar_state:command_parsed_args(State, {[{input, InputFile}], []}),

    Result = r3lfe_prv_defabulate:do(State1),

    ?assertMatch({error, _}, Result),

    {error, ErrorMsg} = Result,
    ?assert(string:find(ErrorMsg, "not found") =/= nomatch),

    ok.

defabulate_output_exists_error(Config) ->
    TestDir = ?config(test_dir, Config),

    InputFile = filename:join(TestDir, "data.lfe"),
    OutputFile = filename:join(TestDir, "data.erl"),

    test_utils:write_file(InputFile, "(#(test))\n"),
    test_utils:write_file(OutputFile, "{existing}.\n"),

    State = rebar_state:new(),
    State1 = rebar_state:command_parsed_args(State, {[{input, InputFile}], []}),

    Result = r3lfe_prv_defabulate:do(State1),

    ?assertMatch({error, _}, Result),

    {error, ErrorMsg} = Result,
    ?assert(string:find(ErrorMsg, "already exists") =/= nomatch),

    ok.

defabulate_multiple_forms(Config) ->
    TestDir = ?config(test_dir, Config),

    InputFile = filename:join(TestDir, "multiple.lfe"),
    test_utils:write_file(InputFile,
        "#(type library)\n"
        "#(name \"mylib\")\n"
        "#(version \"1.0.0\")\n"
        "#(author \"Alice\")\n"
        "#(license apache2)\n"
    ),

    State = rebar_state:new(),
    State1 = rebar_state:command_parsed_args(State, {[{input, InputFile}], []}),

    Result = r3lfe_prv_defabulate:do(State1),

    ?assertMatch({ok, _}, Result),

    OutputFile = filename:join(TestDir, "multiple.erl"),
    {ok, Content} = file:read_file(OutputFile),
    ContentStr = binary_to_list(Content),

    %% Verify we have output
    ?assert(byte_size(Content) > 0),

    %% Should contain all our keys
    ?assert(string:find(ContentStr, "type") =/= nomatch),
    ?assert(string:find(ContentStr, "name") =/= nomatch),
    ?assert(string:find(ContentStr, "version") =/= nomatch),
    ?assert(string:find(ContentStr, "author") =/= nomatch),
    ?assert(string:find(ContentStr, "license") =/= nomatch),

    ok.

defabulate_nested_structures(Config) ->
    TestDir = ?config(test_dir, Config),

    %% Simplified test - just verify tuples work
    InputFile = filename:join(TestDir, "nested.lfe"),
    test_utils:write_file(InputFile,
        "#(config database logging)\n"
        "#(settings host port)\n"
    ),

    State = rebar_state:new(),
    State1 = rebar_state:command_parsed_args(State, {[{input, InputFile}], []}),

    Result = r3lfe_prv_defabulate:do(State1),

    ?assertMatch({ok, _}, Result),

    OutputFile = filename:join(TestDir, "nested.erl"),
    ?assert(filelib:is_file(OutputFile)),

    {ok, Content} = file:read_file(OutputFile),
    ContentStr = binary_to_list(Content),

    %% Should contain the atoms
    ?assert(string:find(ContentStr, "config") =/= nomatch),
    ?assert(string:find(ContentStr, "database") =/= nomatch),
    ?assert(string:find(ContentStr, "settings") =/= nomatch),

    ok.

defabulate_format_error_variants(_Config) ->
    %% Test all format_error clauses
    Errors = [
        no_input_file,
        {input_not_found, "/tmp/test.lfe"},
        {output_exists, "/tmp/output.erl"},
        {parse_error, "file.lfe", "bad syntax"},
        {write_error, "file.erl", eacces},
        {confabulate_error, "unknown"},
        some_other_error
    ],

    lists:foreach(
        fun(Error) ->
            Result = r3lfe_prv_defabulate:format_error(Error),
            ?assert(is_list(Result)),
            ?assert(length(Result) > 0)
        end,
        Errors
    ),

    ok.

defabulate_parse_error(Config) ->
    TestDir = ?config(test_dir, Config),

    %% Create invalid LFE file
    InputFile = filename:join(TestDir, "invalid.lfe"),
    test_utils:write_file(InputFile, "(incomplete form\n"),

    State = rebar_state:new(),
    State1 = rebar_state:command_parsed_args(State, {[{input, InputFile}], []}),

    Result = r3lfe_prv_defabulate:do(State1),

    ?assertMatch({error, _}, Result),

    {error, ErrorMsg} = Result,
    ?assert(string:find(ErrorMsg, "parse") =/= nomatch orelse
            string:find(ErrorMsg, "failed") =/= nomatch),

    ok.

defabulate_single_form_list(Config) ->
    TestDir = ?config(test_dir, Config),

    %% Single form that is a list of items
    InputFile = filename:join(TestDir, "single_list.lfe"),
    test_utils:write_file(InputFile,
        "((item1 value1)\n"
        " (item2 value2)\n"
        " (item3 value3))\n"
    ),

    State = rebar_state:new(),
    State1 = rebar_state:command_parsed_args(State, {[{input, InputFile}], []}),

    Result = r3lfe_prv_defabulate:do(State1),

    ?assertMatch({ok, _}, Result),

    OutputFile = filename:join(TestDir, "single_list.erl"),
    ?assert(filelib:is_file(OutputFile)),

    {ok, Content} = file:read_file(OutputFile),
    ?assert(byte_size(Content) > 0),

    ok.

defabulate_single_form_nonlist(Config) ->
    TestDir = ?config(test_dir, Config),

    %% Single form that is not a list
    InputFile = filename:join(TestDir, "single_atom.lfe"),
    test_utils:write_file(InputFile, "simple-atom\n"),

    State = rebar_state:new(),
    State1 = rebar_state:command_parsed_args(State, {[{input, InputFile}], []}),

    Result = r3lfe_prv_defabulate:do(State1),

    ?assertMatch({ok, _}, Result),

    OutputFile = filename:join(TestDir, "single_atom.erl"),
    ?assert(filelib:is_file(OutputFile)),

    {ok, Content} = file:read_file(OutputFile),
    ContentStr = binary_to_list(Content),
    ?assert(string:find(ContentStr, "simple") =/= nomatch),

    ok.

defabulate_preserves_terms_and_shape(Config) ->
    Dir = ?config(test_dir, Config),
    Input = filename:join(Dir, "shape.lfe"),
    Output = filename:join(Dir, "shape.erl"),
    test_utils:write_file(Input, "#(key value)\n(a b c)\n"),
    State = rebar_state:command_parsed_args(rebar_state:new(), {
        [{input, Input}, {output, Output}], []
    }),
    ?assertMatch({ok, _}, r3lfe_prv_defabulate:do(State)),
    ?assertEqual({ok, [{key, value}, [a, b, c]]}, file:consult(Output)),
    ok.

defabulate_explicit_list_unwrap(Config) ->
    Dir = ?config(test_dir, Config),
    Input = filename:join(Dir, "legacy.lfe"),
    Default = filename:join(Dir, "default.erl"),
    Unwrapped = filename:join(Dir, "unwrapped.erl"),
    test_utils:write_file(Input, "(#(a b) #(c d))\n"),
    State = rebar_state:new(),
    DefaultState = rebar_state:command_parsed_args(State, {
        [{input, Input}, {output, Default}], []
    }),
    LegacyState = rebar_state:command_parsed_args(State, {
        [{input, Input}, {output, Unwrapped}, {unwrap_list, true}], []
    }),
    ?assertMatch({ok, _}, r3lfe_prv_defabulate:do(DefaultState)),
    ?assertMatch({ok, _}, r3lfe_prv_defabulate:do(LegacyState)),
    ?assertEqual({ok, [[{a, b}, {c, d}]]}, file:consult(Default)),
    ?assertEqual({ok, [{a, b}, {c, d}]}, file:consult(Unwrapped)),
    ok.

defabulate_unwrap_rejects_invalid_envelopes(Config) ->
    Dir = ?config(test_dir, Config),
    Cases = [{"empty.lfe", ""},
             {"multiple.lfe", "a\nb\n"},
             {"tuple.lfe", "#(a b)\n"},
             {"scalar.lfe", "a\n"},
             {"improper.lfe", "(a . b)\n"}],
    lists:foreach(
      fun({Name, Data}) ->
          Input = filename:join(Dir, Name),
          Output = filename:join(Dir, Name ++ ".erl"),
          test_utils:write_file(Input, Data),
          ok = file:write_file(Output, <<"KEEP">>),
          State = rebar_state:command_parsed_args(rebar_state:new(), {
              [{input, Input}, {output, Output}, {unwrap_list, true}], []
          }),
          ?assertMatch({error, _}, r3lfe_prv_defabulate:do(State)),
          ?assertEqual({ok, <<"KEEP">>}, file:read_file(Output))
      end,
      Cases),
    ok.

defabulate_empty_unwrapped_list(Config) ->
    Dir = ?config(test_dir, Config),
    Input = filename:join(Dir, "empty-list.lfe"),
    Output = filename:join(Dir, "empty-list.erl"),
    test_utils:write_file(Input, "()\n"),
    State = rebar_state:command_parsed_args(rebar_state:new(), {
        [{input, Input}, {output, Output}, {unwrap_list, true}], []
    }),
    ?assertMatch({ok, _}, r3lfe_prv_defabulate:do(State)),
    ?assertEqual({ok, <<>>}, file:read_file(Output)),
    ok.

defabulate_native_latin1_bytes(Config) ->
    Dir = ?config(test_dir, Config),
    Cases = [
        {"latin1.lfe", <<16#E9, "\n">>, [list_to_atom([233])]},
        {"two-bytes.lfe", <<16#C3, 16#A9, "\n">>,
         [list_to_atom([195, 169])]}
    ],
    lists:foreach(
      fun({Name, Bytes, Expected}) ->
          Input = filename:join(Dir, Name),
          Output = filename:join(Dir, Name ++ ".erl"),
          ok = file:write_file(Input, Bytes),
          State = rebar_state:command_parsed_args(rebar_state:new(), {
              [{input, Input}, {output, Output}], []
          }),
          ?assertMatch({ok, _}, r3lfe_prv_defabulate:do(State)),
          ?assertEqual({ok, Expected}, file:consult(Output))
      end,
      Cases),
    ok.

defabulate_rejects_unrepresentable_reader_values(Config) ->
    Dir = ?config(test_dir, Config),
    Cases = [
        {"reader-pid.lfe", "#.(self)\n"},
        {"nested-reader-pid.lfe", "#(nested #.(self))\n"},
        {"nested-list-reader-pid.lfe", "(#.(self))\n"}
    ],
    lists:foreach(
      fun({Name, Source}) ->
          Input = filename:join(Dir, Name),
          ExistingOutput = filename:join(Dir, Name ++ ".existing.erl"),
          MissingOutput = filename:join(Dir, Name ++ ".missing.erl"),
          ok = file:write_file(Input, Source),
          ok = file:write_file(ExistingOutput, <<"KEEP">>),
          ExistingState = rebar_state:command_parsed_args(rebar_state:new(), {
              [{input, Input}, {output, ExistingOutput}], []
          }),
          ?assertMatch({error, _}, r3lfe_prv_defabulate:do(ExistingState)),
          ?assertEqual({ok, <<"KEEP">>}, file:read_file(ExistingOutput)),
          MissingState = rebar_state:command_parsed_args(rebar_state:new(), {
              [{input, Input}, {output, MissingOutput}], []
          }),
          ?assertMatch({error, _}, r3lfe_prv_defabulate:do(MissingState)),
          ?assertEqual({error, enoent}, file:read_file(MissingOutput))
      end,
      Cases),
    ok.

defabulate_info_output(_Config) ->
    %% Test that info/1 returns proper documentation
    Info = r3lfe_prv_defabulate:info("Test Description"),

    ?assert(is_list(Info)),
    ?assert(length(Info) > 0),

    %% Should contain key documentation elements
    InfoStr = lists:flatten(Info),
    ?assert(string:find(InfoStr, "Test Description") =/= nomatch),
    ?assert(string:find(InfoStr, "input") =/= nomatch),
    ?assert(string:find(InfoStr, "output") =/= nomatch),

    ok.
