-module(r3lfe_compile_worker).

%% API exports
-export([
    compile_file/3,
    compile_file/4,
    compile_file_tracked/4,
    format_errors/1,
    format_warnings/1,
    format_error/1,
    build_compiler_opts/3,
    relative_path/1
]).

-include("r3lfe.hrl").

-type lfe_error() :: {file:filename(), [{integer(), module(), term()}]}.
-type lfe_warning() :: {file:filename(), [{integer(), module(), term()}]}.
-type compile_opts() :: [term()].

-export_type([lfe_error/0, lfe_warning/0, compile_opts/0]).

%%====================================================================
%% API functions
%%====================================================================

%% @doc Compile an LFE source file
%% Returns ok, {ok, Warnings}, or {error, Errors, Warnings}
-spec compile_file(file:filename(), file:filename(), compile_opts()) ->
    ok | {ok, [lfe_warning()]} | {error, [lfe_error()], [lfe_warning()]}.
compile_file(Source, OutDir, Opts) ->
    compile_file(Source, OutDir, Opts, #{}).

%% @doc Compile with additional options
-spec compile_file(file:filename(), file:filename(), compile_opts(), map()) ->
    ok | {ok, [lfe_warning()]} | {error, [lfe_error()], [lfe_warning()]}.
compile_file(Source, OutDir, Opts, ExtraOpts) ->
    case compile_file_tracked(Source, OutDir, Opts, ExtraOpts) of
        {ok, _Outputs, []} -> ok;
        {ok, _Outputs, Warnings} -> {ok, Warnings};
        {tracked, _Tracked, []} -> ok;
        {tracked, _Tracked, Warnings} -> {ok, Warnings};
        {error, Errors, Warnings} -> {error, Errors, Warnings}
    end.

%% Same compilation and diagnostics as compile_file/4, with the module names
%% returned by LFE so callers can track the artifacts actually emitted.
-spec compile_file_tracked(file:filename(), file:filename(), compile_opts(), map()) ->
    {ok, [file:filename()], [lfe_warning()]} |
    {tracked, [{file:filename(), file:filename(), term()}], [lfe_warning()]} |
    {error, [lfe_error()], [lfe_warning()]}.
compile_file_tracked(Source, OutDir, Opts, ExtraOpts) ->
    %% Ensure output directory exists
    ok = r3lfe_paths:ensure_dir(OutDir),

    %% Build complete compiler options
    CompilerOpts = build_compiler_opts(Source, OutDir, Opts),

    %% A selector hands the worker the exact immutable options/context that it
    %% measured. Check that the options actually built here still describe the
    %% same fingerprint before invoking LFE.
    case checked_fingerprint(Source, CompilerOpts, ExtraOpts) of
        {error, Reason} -> tracking_error(Source, Reason);
        {ok, CompilerFingerprint} ->
            compile_with_fingerprint(Source, OutDir, CompilerOpts,
                                     ExtraOpts#{successful_fingerprint => CompilerFingerprint})
    end.

compile_with_fingerprint(Source, OutDir, CompilerOpts, ExtraOpts) ->

    %% Report what we're doing
    Verbose = maps:get(verbose, ExtraOpts, false),
    report_compilation(Source, Verbose),

    %% Call LFE compiler
    %% LFE compiler can return various formats
    case lfe_comp:file(Source, CompilerOpts) of
        {ok, Modules, Warnings} when is_list(Warnings) ->
            successful_compile(Source, OutDir, Modules, Warnings, ExtraOpts);

        {ok, Module} ->
            successful_compile(Source, OutDir, Module, [], ExtraOpts);

        {error, Errors, Warnings} ->
            %% Compilation failed
            ?ERROR("Failed to compile ~ts", [Source]),
            ?ERROR("Errors: ~p", [Errors]),
            FormattedErrors = format_errors(Errors),
            FormattedWarnings = format_warnings(Warnings),
            {error, FormattedErrors, FormattedWarnings};

        {error, [], FileErrors, []} when is_list(FileErrors) ->
            %% LFE error format: {error, [], [{File, Errors}], []}
            ?ERROR("Failed to compile ~ts", [Source]),
            ?ERROR("File Errors: ~p", [FileErrors]),
            FormattedErrors = format_errors(FileErrors),
            {error, FormattedErrors, []};

        {error, NestedErrors, [], []} when is_list(NestedErrors) ->
            %% LFE nested error format: {error, [{error, FileErrors, []}], [], []}
            %% This happens with certain compiler warnings treated as errors
            ?ERROR("Failed to compile ~ts", [Source]),
            ?ERROR("Nested Errors: ~p", [NestedErrors]),
            %% Extract file errors from nested format
            FileErrors = lists:flatmap(
                fun({error, Errs, _Warns}) -> Errs;
                   (Other) -> [Other]
                end,
                NestedErrors
            ),
            FormattedErrors = format_errors(FileErrors),
            {error, FormattedErrors, []};
        Other ->
            tracking_error(Source, {unknown_lfe_result, Other})
    end.

successful_compile(Source, OutDir, Modules, Warnings, ExtraOpts) ->
    case output_paths(OutDir, Modules) of
        {ok, Outputs} ->
            FormattedWarnings = normalize_warnings(Warnings),
            case tracking_result(Source, OutDir, Outputs, ExtraOpts) of
                {ok, Tracked} -> {tracked, Tracked, FormattedWarnings};
                none -> {ok, Outputs, FormattedWarnings};
                {error, Reason} -> tracking_error(Source, Reason)
            end;
        {error, Reason} -> tracking_error(Source, {unknown_success_shape, Reason})
    end.

tracking_result(Source, EbinDir, Outputs,
                #{closure := #{status := complete, snapshot := Snapshot},
                  last_successful_inputs := PreviousInputs,
                  cache_root := CacheRoot, success_stamp := Stamp,
                  successful_fingerprint := Fingerprint}) when is_binary(Fingerprint) ->
    r3lfe_incremental:track_success(
        Source, CacheRoot, EbinDir, Snapshot, Outputs, Stamp, PreviousInputs, Fingerprint);
tracking_result(Source, EbinDir, Outputs,
                #{closure := #{status := conservative, snapshot := Snapshot},
                  last_successful_inputs := PreviousInputs,
                  cache_root := CacheRoot, success_stamp := Stamp,
                  successful_fingerprint := Fingerprint}) when is_binary(Fingerprint) ->
    r3lfe_incremental:track_conservative(
        Source, CacheRoot, EbinDir, Snapshot, Outputs, Stamp, PreviousInputs, Fingerprint);
tracking_result(_Source, _EbinDir, _Outputs, _ExtraOpts) -> none.

checked_fingerprint(Source, CompilerOpts, ExtraOpts) ->
    case {maps:find(fingerprint_context, ExtraOpts),
          maps:find(expected_fingerprint, ExtraOpts)} of
        {error, error} -> {ok, undefined};
        {{ok, Context}, {ok, Expected}} ->
            Actual = r3lfe_incremental:compiler_opts_fingerprint(CompilerOpts, Context),
            case Actual =:= Expected of
                true -> {ok, Actual};
                false -> {error, {compiler_options_changed_after_selection, Source}}
            end;
        _ -> {error, {incomplete_fingerprint_context, Source}}
    end.

tracking_error(Source, Reason) ->
    {error, [{Source, [{0, ?MODULE, {tracking_failed, Reason}}]}], []}.

output_paths(OutDir, Modules) ->
    case module_names(Modules) of
        {ok, Names} ->
            {ok, [filename:join(OutDir, Name ++ ".beam") || Name <- lists:usort(Names)]};
        Error -> Error
    end.

module_names([]) -> {ok, []};
module_names(Name) when is_atom(Name) -> {ok, [atom_to_list(Name)]};
module_names(Name) when is_binary(Name) -> {ok, [binary_to_list(Name)]};
module_names(Name) when is_list(Name) ->
    case io_lib:char_list(Name) of
        true -> {ok, [Name]};
        false -> module_names_list(Name, [])
    end;
module_names({ok, Name}) -> module_names(Name);
module_names({ok, Name, _}) -> module_names(Name);
module_names(Other) -> {error, Other}.

module_names_list([], Acc) -> {ok, lists:append(lists:reverse(Acc))};
module_names_list([Item | Rest], Acc) ->
    case module_names(Item) of
        {ok, Names} -> module_names_list(Rest, [Names | Acc]);
        Error -> Error
    end.

normalize_warnings(Items) ->
    NonEmpty = [Item || Item <- Items, not empty_warning(Item)],
    format_warnings(NonEmpty).
empty_warning({_File, []}) -> true;
empty_warning(_) -> false.

%%====================================================================
%% Compiler Options
%%====================================================================

%% @doc Build complete compiler options for LFE
-spec build_compiler_opts(file:filename(), file:filename(), compile_opts()) ->
    compile_opts().
build_compiler_opts(Source, OutDir, BaseOpts) ->
    %% Merge with required options
    RequiredOpts = [
        {outdir, OutDir},
        return,
        report_errors,
        report_warnings
    ],

    %% Remove any conflicting options from BaseOpts
    FilteredBase = lists:filter(
        fun(Opt) ->
            Key = option_key(Opt),
            not lists:keymember(Key, 1, RequiredOpts)
        end,
        BaseOpts
    ),

    %% Add source file directory to include path
    SourceDir = filename:dirname(Source),
    IncludeOpt = {i, SourceDir},

    %% Combine all options
    RequiredOpts ++ FilteredBase ++ [IncludeOpt].

%% @doc Extract key from an option for comparison
-spec option_key(term()) -> term().
option_key({Key, _}) -> Key;
option_key(Atom) when is_atom(Atom) -> Atom;
option_key(Other) -> Other.

%%====================================================================
%% Error/Warning Formatting
%%====================================================================

%% @doc Format compilation errors for rebar3
%% LFE errors come in various formats, normalize them
-spec format_errors([term()]) -> [lfe_error()].
format_errors(Errors) when is_list(Errors) ->
    lists:flatmap(fun format_error_item/1, Errors);
format_errors(Error) ->
    format_error_item(Error).

%% @doc Format a single error item
-spec format_error_item(term()) -> [lfe_error()].
format_error_item({File, FileErrors}) when is_list(FileErrors) ->
    %% Standard format: {Filename, [{Line, Module, Description}]}
    [{File, FileErrors}];
format_error_item({error, File, FileErrors}) ->
    %% Alternative format with error tag
    [{File, FileErrors}];
format_error_item(Other) ->
    %% Unknown format, wrap it
    ?WARN("Unknown error format: ~p", [Other]),
    [{"unknown", [{0, ?MODULE, {unknown_error, Other}}]}].

%% @doc Format compilation warnings for rebar3
-spec format_warnings([term()]) -> [lfe_warning()].
format_warnings(Warnings) when is_list(Warnings) ->
    lists:flatmap(fun format_warning_item/1, Warnings);
format_warnings(Warning) ->
    format_warning_item(Warning).

%% @doc Format a single warning item
-spec format_warning_item(term()) -> [lfe_warning()].
format_warning_item({File, FileWarnings}) when is_list(FileWarnings) ->
    [{File, FileWarnings}];
format_warning_item({warning, File, FileWarnings}) ->
    [{File, FileWarnings}];
format_warning_item(Other) ->
    ?WARN("Unknown warning format: ~p", [Other]),
    [{"unknown", [{0, ?MODULE, {unknown_warning, Other}}]}].

%% @doc Format a single error for display (callback for rebar3)
-spec format_error(term()) -> unicode:chardata().
format_error({unknown_error, Term}) ->
    io_lib:format("Unknown compilation error: ~p", [Term]);
format_error({unknown_warning, Term}) ->
    io_lib:format("Unknown compilation warning: ~p", [Term]);
format_error({compilation_failed, File}) ->
    io_lib:format("Compilation failed: ~ts", [File]);
format_error(Reason) ->
    io_lib:format("~p", [Reason]).

%%====================================================================
%% Progress Reporting
%%====================================================================

%% @doc Report compilation progress
-spec report_compilation(file:filename(), boolean()) -> ok.
report_compilation(Source, _Verbose) ->
    RelPath = relative_path(Source),
    ?INFO("Compiling ~ts", [RelPath]),
    ok.

%% @doc Make path relative to current directory for cleaner output
-spec relative_path(file:filename()) -> file:filename().
relative_path(Path) ->
    case file:get_cwd() of
        {ok, Cwd} ->
            case string:prefix(Path, Cwd) of
                nomatch ->
                    Path;
                RelPath ->
                    %% Remove leading slash
                    case RelPath of
                        "/" ++ Rest -> Rest;
                        Rest -> Rest
                    end
            end;
        _ ->
            Path
    end.
