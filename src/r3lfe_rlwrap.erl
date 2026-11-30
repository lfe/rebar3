-module(r3lfe_rlwrap).

%% Exported for rlwrap integration
-export([
    should_use_rlwrap/1,
    is_under_rlwrap/0,
    has_rlwrap/0,
    build_rlwrap_command/2,
    get_rebar3_command/0,
    shell_quote/1,
    get_history_file/1,
    get_completion_files/1,
    trampoline_via_rlwrap/2,
    warn_no_rlwrap/0,
    expand_home/1
]).

-include("r3lfe.hrl").

-define(RLWRAP_ACTIVE_ENV, "REBAR3_LFE_RLWRAP_ACTIVE").

%%====================================================================
%% rlwrap Integration Functions
%%====================================================================

-spec should_use_rlwrap(map()) -> boolean().
should_use_rlwrap(Opts) ->
    %% Check if explicitly disabled
    case maps:get(use_rlwrap, Opts, true) of
        false -> false;
        true ->
            %% Check for --no-rlwrap flag
            not maps:get(no_rlwrap, Opts, false)
    end.

-spec is_under_rlwrap() -> boolean().
is_under_rlwrap() ->
    case os:getenv(?RLWRAP_ACTIVE_ENV) of
        "1" -> true;
        _ -> is_under_legacy_rlwrap()
    end.

-spec is_under_legacy_rlwrap() -> boolean().
is_under_legacy_rlwrap() ->
    %% Preserve the historical RLWRAP_COMMAND and parent-process checks.
    case os:getenv("RLWRAP_COMMAND") of
        false ->
            %% Method 2: Check parent process (Unix only)
            case os:type() of
                {unix, _} ->
                    check_parent_is_rlwrap();
                {win32, _} ->
                    false
            end;
        _ ->
            true
    end.

-spec check_parent_is_rlwrap() -> boolean().
check_parent_is_rlwrap() ->
    %% Get parent process ID and check its name
    case os:cmd("ps -o comm= -p $PPID 2>/dev/null") of
        "rlwrap" ++ _ -> true;
        _ -> false
    end.

-spec has_rlwrap() -> boolean().
has_rlwrap() ->
    case os:find_executable("rlwrap") of
        false -> false;
        Path when is_list(Path) -> filelib:is_file(Path)
    end.

-spec warn_no_rlwrap() -> ok.
warn_no_rlwrap() ->
    Msg = "~n"
          "╔════════════════════════════════════════════════════════════════╗~n"
          "║  rlwrap not found - enhanced REPL features unavailable        ║~n"
          "╠════════════════════════════════════════════════════════════════╣~n"
          "║  Install rlwrap for:                                          ║~n"
          "║    • Command history with Up/Down arrows                      ║~n"
          "║    • Tab completion for functions and modules                 ║~n"
          "║    • Better line editing (Ctrl+A, Ctrl+E, etc.)              ║~n"
          "║                                                                ║~n"
          "║  Install with:                                                ║~n"
          "║    macOS:    brew install rlwrap                              ║~n"
          "║    Ubuntu:   apt-get install rlwrap                           ║~n"
          "║    Fedora:   dnf install rlwrap                               ║~n"
          "║                                                                ║~n"
          "║  To disable this warning:                                     ║~n"
          "║    rebar3 lfe repl --no-rlwrap                                ║~n"
          "║    or add to rebar.config:                                    ║~n"
          "║    {lfe, [{repl, [{use_rlwrap, false}]}]}                    ║~n"
          "╚════════════════════════════════════════════════════════════════╝~n~n",
    io:format(standard_error, Msg, []),
    ok.

%%====================================================================
%% Trampoline Execution Functions
%%====================================================================

-spec trampoline_via_rlwrap(rebar_state:t(), map()) -> no_return().
trampoline_via_rlwrap(State, Opts) ->
    ?INFO("Restarting under rlwrap for enhanced REPL features...", []),

    %% Build the rlwrap command as a shell command string
    %% We have to use the shell approach because rlwrap needs a TTY
    RlwrapCmd = build_rlwrap_command(State, Opts),

    ?DEBUG("Executing: ~ts", [RlwrapCmd]),

    %% Let the shell replace itself with rlwrap. The marker belongs only to
    %% this child process tree; the caller's environment and argv stay intact.
    ShellCommand = "exec " ++ RlwrapCmd,
    Port = erlang:open_port(
        {spawn_executable, "/bin/sh"},
        [
            nouse_stdio,
            exit_status,
            {args, ["-c", ShellCommand]},
            {env, [{?RLWRAP_ACTIVE_ENV, "1"}]}
        ]
    ),

    %% Wait for the wrapper/REPL and preserve its actual exit status.
    receive
        {Port, {exit_status, Status}} ->
            erlang:halt(Status)
    end.

-spec get_rebar3_command() -> string().
get_rebar3_command() ->
    {_ScriptName, ScriptPath, AppArgs} = current_escript_invocation(),
    shell_join([ScriptPath | AppArgs]).

-spec current_escript_invocation() -> {string(), string(), [string()]}.
current_escript_invocation() ->
    case init:get_plain_arguments() of
        [FirstArg | AppArgs] ->
            ScriptName = escript:script_name(),
            case ScriptName of
                FirstArg when FirstArg =/= [] ->
                    {ScriptName, resolve_escript_path(ScriptName), AppArgs};
                _ -> erlang:error({invalid_escript_invocation, ScriptName, FirstArg})
            end;
        [] ->
            erlang:error({invalid_escript_invocation, missing_script_name})
    end.

%% Resolve the lexical escript head without re-running PATH lookup after a
%% rebar invocation has had an opportunity to change its working directory.
-spec resolve_escript_path(string()) -> string().
resolve_escript_path(ScriptName) ->
    case filename:pathtype(ScriptName) of
        absolute ->
            require_escript_file(ScriptName, ScriptName);
        relative ->
            case code:is_loaded(rebar3) of
                false ->
                    require_escript_file(
                        ScriptName,
                        filename:absname(ScriptName)
                    );
                {file, LoadedModule} when is_list(LoadedModule) ->
                    resolve_loaded_rebar_archive(ScriptName, LoadedModule);
                Loaded ->
                    erlang:error({unsupported_loaded_rebar3, ScriptName, Loaded})
            end
    end.

-spec resolve_loaded_rebar_archive(string(), string()) -> string().
resolve_loaded_rebar_archive(ScriptName, LoadedModule) ->
    Suffix = ["rebar", "ebin", "rebar3.beam"],
    Parts = filename:split(LoadedModule),
    SuffixLength = length(Suffix),
    case length(Parts) > SuffixLength andalso
        lists:nthtail(length(Parts) - SuffixLength, Parts) =:= Suffix of
        true ->
            ArchiveParts = lists:sublist(Parts, length(Parts) - SuffixLength),
            ArchivePath = filename:join(ArchiveParts),
            case filename:pathtype(LoadedModule) =:= absolute andalso
                filelib:is_regular(ArchivePath) andalso
                filename:basename(ArchivePath) =:= filename:basename(ScriptName) of
                true -> ArchivePath;
                false -> erlang:error(
                    {unsupported_loaded_rebar3_archive, ScriptName, LoadedModule}
                )
            end;
        false -> erlang:error(
            {unsupported_loaded_rebar3_archive, ScriptName, LoadedModule}
        )
    end.

-spec require_escript_file(string(), string()) -> string().
require_escript_file(ScriptName, ScriptPath) ->
    case filename:pathtype(ScriptPath) =:= absolute andalso
        filelib:is_regular(ScriptPath) of
        true -> ScriptPath;
        false -> erlang:error({escript_not_found, ScriptName, ScriptPath})
    end.

%%====================================================================
%% rlwrap Command Builder
%%====================================================================

%% Build rlwrap command as shell command string
-spec build_rlwrap_command(rebar_state:t(), map()) -> string().
build_rlwrap_command(_State, Opts) ->
    %% Get configuration
    HistoryFile = get_history_file(Opts),
    CompletionFiles = get_completion_files(Opts),
    BreakChars = maps:get(break_chars, Opts, "(){}[]"),
    %% rlwrap expects format: <attr>;<fg> or <attr>;<fg>;<bg>
    %% According to error message: attr=[0-8], fg=[30-37], bg=[40-47]
    %% Let's use just "1;32" which should work (bold green)
    %% If rlwrap is being strict, we may need to test without -p flag
    _PromptColor = maps:get(prompt_color, Opts, "1;32"),  % Bright green

    %% Build the rlwrap argv first; quote each element only at serialization.
    BaseFlags = [
        "-b", BreakChars,
        "-H", HistoryFile,
        "-c",
        "-r",
        "-s", "10000",
        "--always-readline",
        "-n"
    ],

    %% Add completion files that exist
    CompletionFlags = lists:flatmap(
        fun(File) ->
            case filelib:is_file(File) of
                true -> ["-f", File];
                false ->
                    ?DEBUG("Completion file not found: ~s", [File]),
                    []
            end
        end,
        CompletionFiles
    ),

    RlwrapExe = case os:find_executable("rlwrap") of
        false -> erlang:error(rlwrap_not_found);
        Path -> Path
    end,
    {_ScriptName, ScriptPath, AppArgs} = current_escript_invocation(),
    shell_join([RlwrapExe | BaseFlags ++ CompletionFlags ++ [ScriptPath | AppArgs]]).

-spec get_history_file(map()) -> file:filename_all().
get_history_file(Opts) ->
    case maps:get(history_file, Opts, undefined) of
        undefined ->
            %% Default location
            Home = os:getenv("HOME", "/tmp"),
            LfeDir = filename:join([Home, ".lfe"]),
            %% Ensure directory exists
            ok = filelib:ensure_dir(filename:join(LfeDir, "dummy")),
            filename:join(LfeDir, "history");
        Path ->
            %% Expand ~ if present
            expand_home(Path)
    end.

-spec get_completion_files(map()) -> [string()].
get_completion_files(Opts) ->
    %% Base completion files
    Home = os:getenv("HOME", "/tmp"),
    LfeDir = filename:join(Home, ".lfe"),
    CompletionDir = filename:join(LfeDir, "completions"),

    BaseFiles = [
        filename:join(CompletionDir, "erlang.txt"),
        filename:join(CompletionDir, "lfe.txt")
    ],

    %% User-provided additional files
    UserFiles = maps:get(completion_files, Opts, []),
    ExpandedUserFiles = [expand_home(F) || F <- UserFiles],

    %% Return all files (we filter for existence in build_rlwrap_command)
    BaseFiles ++ ExpandedUserFiles.

-spec shell_quote(string()) -> string().
shell_quote(Str) ->
    %% Escape single quotes by replacing ' with '\''
    Escaped = re:replace(Str, "'", "'\\\\''", [global, unicode, {return, list}]),
    "'" ++ Escaped ++ "'".

-spec shell_join([string()]) -> string().
shell_join(Args) ->
    string:join([shell_quote(Arg) || Arg <- Args], " ").

-spec expand_home(string()) -> string().
expand_home("~/" ++ Rest) ->
    Home = os:getenv("HOME", "/tmp"),
    filename:join(Home, Rest);
expand_home("~" ++ Rest) ->
    Home = os:getenv("HOME", "/tmp"),
    filename:join(Home, Rest);
expand_home(Path) ->
    Path.
