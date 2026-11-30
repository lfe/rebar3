#!/usr/bin/env bash
set -euo pipefail

SOURCE_DIR="$1"
SOURCE_BRANCH="$2"
SOURCE_HEAD="$3"
SCRATCH_ROOT="$4"
SCRATCH_OWNER="$5"
REBAR3="${REBAR3:-/opt/homebrew/bin/rebar3}"

fail() {
    printf '  FAIL  %s\n' "$*" >&2
    if [ -n "${OUT:-}" ] && [ -s "$OUT" ]; then cat "$OUT" >&2; fi
    exit 1
}
pass() { printf '  PASS  %s\n' "$*"; }

case "$SOURCE_DIR" in /*) ;; *) fail "source directory must be absolute" ;; esac
case "$SCRATCH_ROOT" in /*) ;; *) fail "scratch root must be absolute" ;; esac
SOURCE_DIR="$(cd "$SOURCE_DIR" && pwd -P)"
SCRATCH_ROOT="$(cd "$SCRATCH_ROOT" && pwd -P)"
[ -f "$SCRATCH_ROOT/OWNER" ] || fail "scratch ownership marker is missing"
grep -qx 'purpose=arc03-s02-owned-scratch-v1' "$SCRATCH_ROOT/OWNER" ||
    fail "scratch purpose marker does not match this assignment"
[ -n "$SCRATCH_OWNER" ] || fail "scratch owner identity is required"
grep -qx "owner=$SCRATCH_OWNER" "$SCRATCH_ROOT/OWNER" ||
    fail "scratch ownership marker does not match this assignment"

source_guard() {
    [ "$(git -C "$SOURCE_DIR" branch --show-current)" = "$SOURCE_BRANCH" ] || fail "source branch changed"
    [ "$(git -C "$SOURCE_DIR" rev-parse HEAD)" = "$SOURCE_HEAD" ] || fail "source revision changed"
}
source_guard

E2E_TMP="$(mktemp -d "$SCRATCH_ROOT/command-e2e.XXXXXXXX")"
printf 'owner=%s command_e2e\nsource_head=%s\n' "$SCRATCH_OWNER" "$SOURCE_HEAD" > "$E2E_TMP/OWNER"
CONSUMER="$E2E_TMP/consumer"
CONSUMER_REAL="$CONSUMER"
OUT="$E2E_TMP/output.log"
mkdir -p "$E2E_TMP/home" "$E2E_TMP/tmp" "$E2E_TMP/global-config" \
    "$E2E_TMP/cache" "$CONSUMER/src" "$CONSUMER/_checkouts/rebar3_lfe/ebin" \
    "$CONSUMER/_checkouts/lfe/ebin" "$CONSUMER/_checkouts/lfmt/ebin"

PLUGIN_EBIN="$SCRATCH_ROOT/source/_build/default/lib/rebar3_lfe/ebin"
LFMT_EBIN="$SCRATCH_ROOT/source/_build/default/lib/lfmt/ebin"
LFE_EBIN="$SCRATCH_ROOT/source/_build/default/lib/lfe/ebin"
HEX_CACHE_INPUT="$SCRATCH_ROOT/hex-cache-input"
[ -f "$PLUGIN_EBIN/r3lfe_command.beam" ] || fail "candidate command module is not built"
[ -f "$PLUGIN_EBIN/r3lfe_prv_do.beam" ] || fail "candidate namespace adapter is not built"
[ -f "$LFMT_EBIN/lfmt.beam" ] || fail "pinned lfmt runtime is not built"
[ -d "$LFE_EBIN" ] || fail "pinned LFE runtime is not built"
[ -f "$HEX_CACHE_INPUT/OWNER" ] || fail "owned Hex cache input marker is missing"
grep -qx 'purpose=arc03-s02-exact-hex-cache-input' "$HEX_CACHE_INPUT/OWNER" ||
    fail "owned Hex cache input marker does not match this assignment"
grep -qx "owner=$SCRATCH_OWNER" "$HEX_CACHE_INPUT/OWNER" ||
    fail "owned Hex cache input owner does not match this assignment"
[ -f "$HEX_CACHE_INPUT/hex/hexpm/packages/erlexec-2.6.0.tar" ] ||
    fail "owned cache input lacks the exact Hex erlexec package"

mkdir -p "$E2E_TMP/cache/hex"
cp -R "$HEX_CACHE_INPUT/hex/." "$E2E_TMP/cache/hex/"

cp -R "$PLUGIN_EBIN/." "$CONSUMER/_checkouts/rebar3_lfe/ebin/"
cp -R "$LFMT_EBIN/." "$CONSUMER/_checkouts/lfmt/ebin/"
cp -R "$LFE_EBIN/." "$CONSUMER/_checkouts/lfe/ebin/"
cmp "$PLUGIN_EBIN/r3lfe_command.beam" \
    "$CONSUMER/_checkouts/rebar3_lfe/ebin/r3lfe_command.beam" ||
    fail "consumer command runner differs from candidate"
cmp "$PLUGIN_EBIN/r3lfe_prv_do.beam" \
    "$CONSUMER/_checkouts/rebar3_lfe/ebin/r3lfe_prv_do.beam" ||
    fail "consumer namespace adapter differs from candidate"

cat > "$CONSUMER/rebar.config" <<REBAR
{plugins, [rebar3_lfe]}.
{deps, [{lfe, "2.2.2"}, {erlexec, "2.6.0"}]}.
{escript_name, "command_probe"}.
{escript_main_app, command_e2e}.
{relx, [{release, {command_probe_release, "0.1.0"}, [command_e2e]},
        {include_erts, false},
        {extended_start_script, true}]}.
{profiles, [{e2e, [{relx, [{output_dir, "$CONSUMER/rel-e2e"}]}]}]}.
{lfe, [{command_timeout, infinity}]}.
REBAR
cat > "$CONSUMER/src/command_e2e.app.src" <<'APPSRC'
{application, command_e2e, [
    {description, "command outcome integration fixture"},
    {vsn, "0.1.0"},
    {modules, [command_e2e]},
    {applications, [kernel, stdlib]}
]}.
APPSRC
cat > "$CONSUMER/src/command_e2e.erl" <<'ERL'
-module(command_e2e).
-export([main/1]).

main(["timeout", PidFile]) ->
    ok = file:write_file(PidFile, os:getpid()),
    io:format("timeout-child-ready~n"),
    timer:sleep(5000),
    halt(0);
main(["steady"]) ->
    steady_output(3),
    halt(0);
main(["exit7"]) ->
    markers(failure),
    halt(7);
main(["mark", Marker]) ->
    ok = file:write_file(Marker, <<"started">>),
    markers(success),
    halt(0);
main(Args) ->
    io:format("ARGV_HEX:~s~n", [string:join([hex(list_to_binary(Arg)) || Arg <- Args], ",")]),
    markers(success),
    halt(0).

markers(success) ->
    io:format("success-stdout-marker~n"),
    io:format(standard_error, "success-stderr-marker~n", []);
markers(failure) ->
    io:format("failure-stdout-marker~n"),
    io:format(standard_error, "failure-stderr-marker~n", []).

steady_output(0) -> ok;
steady_output(N) ->
    io:format("steady-output~n"),
    timer:sleep(600),
    steady_output(N - 1).

hex(Binary) ->
    lists:flatten([io_lib:format("~2.16.0B", [Byte]) || <<Byte>> <= Binary]).
ERL
cat > "$CONSUMER/src/basic.lfe" <<'LFE'
(defmodule basic
  (export (value 0)))
(defun value () 'basic-ok)
LFE

cd "$CONSUMER"

guard() {
    [ "$PWD" = "$CONSUMER" ] || fail "unexpected logical cwd: $PWD"
    [ "$(pwd -P)" = "$CONSUMER_REAL" ] || fail "unexpected physical cwd: $(pwd -P)"
    source_guard
}

capture() {
    local status=0 PROFILE="${PROFILE:-}"
    local -a DEBUG_ENV=()
    if [ -n "${DEBUG:-}" ]; then DEBUG_ENV=("DEBUG=$DEBUG"); fi
    guard
    if [ -n "$PROFILE" ]; then
        env -u ERL_AFLAGS -u ERL_FLAGS -u ESCRIPT_EMULATOR \
            "${DEBUG_ENV[@]}" \
            HOME="$E2E_TMP/home" TMPDIR="$E2E_TMP/tmp" \
            REBAR_GLOBAL_CONFIG_DIR="$E2E_TMP/global-config" \
            REBAR_CACHE_DIR="$E2E_TMP/cache" ERL_LIBS="$CONSUMER/_checkouts" \
            REBAR_PROFILE="$PROFILE" "$REBAR3" "$@" >"$OUT" 2>&1 || status=$?
    else
        env -u ERL_AFLAGS -u ERL_FLAGS -u ESCRIPT_EMULATOR \
            "${DEBUG_ENV[@]}" \
            HOME="$E2E_TMP/home" TMPDIR="$E2E_TMP/tmp" \
            REBAR_GLOBAL_CONFIG_DIR="$E2E_TMP/global-config" \
            REBAR_CACHE_DIR="$E2E_TMP/cache" ERL_LIBS="$CONSUMER/_checkouts" \
            "$REBAR3" "$@" >"$OUT" 2>&1 || status=$?
    fi
    return "$status"
}

assert_zero() {
    local label="$1" status=0
    shift
    capture "$@" || status=$?
    [ "$status" -eq 0 ] || fail "$label: exit $status (expected 0)"
    pass "$label"
}

assert_nonzero() {
    local label="$1" status=0
    shift
    capture "$@" || status=$?
    [ "$status" -ne 0 ] || fail "$label: exit 0 (expected nonzero)"
    pass "$label"
}

assert_out_has() {
    local label="$1" pattern="$2"
    grep -qF "$pattern" "$OUT" || fail "$label: missing '$pattern'"
    pass "$label"
}

assert_zero "candidate consumer compile with Hex erlexec runtime" compile
assert_zero "native LFE compile provider remains available" lfe compile
assert_zero "native formatter formats consumer fixture" lfe format
assert_zero "native formatter provider remains available" lfe format --check
assert_zero "native versions provider remains available" lfe versions
assert_zero "native namespaced do delegates a single task" lfe do versions
assert_zero "native namespace task chaining remains available" lfe do versions,versions
assert_zero "global do continues to route native namespaced tasks" do lfe versions
assert_zero "native namespace help remains available" help lfe
assert_nonzero "unknown namespaced task remains an error" lfe command-e2e-unknown
assert_zero "native LFE clean provider remains available" lfe clean
assert_zero "native LFE compile still works after clean" lfe compile

# Verify that the consumer VM resolves the actual candidate plugin and the
# actual compiled Hex dependency with its private native helper.
guard
env -u ERL_AFLAGS -u ERL_FLAGS -u ESCRIPT_EMULATOR \
    HOME="$E2E_TMP/home" TMPDIR="$E2E_TMP/tmp" \
    ERL_LIBS="$CONSUMER/_checkouts:$CONSUMER/_build/default/lib" \
    erl -noshell -eval '
      Plugin = code:which(r3lfe_prv_do),
      Command = code:which(r3lfe_command),
      Exec = code:which(exec),
      {ok, _} = application:ensure_all_started(rebar3_lfe),
      {ok, OptionalApps} = application:get_key(rebar3_lfe, optional_applications),
      true = lists:member(erlexec, OptionalApps),
      false = lists:keymember(erlexec, 1, application:which_applications()),
      ok = application:stop(rebar3_lfe),
      ok = application:load(erlexec),
      {ok, "2.6.0"} = application:get_key(erlexec, vsn),
      Priv = code:priv_dir(erlexec),
      [PortExe] = filelib:wildcard(filename:join([Priv, "*", "exec-port"])),
      io:format("plugin=~s~ncommand=~s~nerlexec=~s~nport=~s~n",
                [Plugin, Command, Exec, PortExe]),
      true = filelib:is_regular(PortExe),
      halt(0).' >"$E2E_TMP/runtime-attribution.log" 2>&1 || fail "consumer runtime attribution failed"
grep -Fq "$CONSUMER/_checkouts/rebar3_lfe/ebin/r3lfe_prv_do.beam" \
    "$E2E_TMP/runtime-attribution.log" || fail "dispatch provider was not loaded from candidate checkout"
grep -Fq "$CONSUMER/_build/default/lib/erlexec/ebin/exec.beam" \
    "$E2E_TMP/runtime-attribution.log" || fail "exec beam was not loaded from the owned Hex artifact"
pass "consumer resolves candidate dispatch and Hex-built erlexec ebin/priv"

# Subsequent CLI invocations without `as` read the same configured output
# path selected by the e2e profile used to assemble the release.
cat > "$CONSUMER/rebar.config" <<REBAR
{plugins, [rebar3_lfe]}.
{deps, [{lfe, "2.2.2"}, {erlexec, "2.6.0"}]}.
{escript_name, "command_probe"}.
{escript_main_app, command_e2e}.
{relx, [{release, {command_probe_release, "0.1.0"}, [command_e2e]},
        {include_erts, false},
        {extended_start_script, true},
        {output_dir, "$CONSUMER/rel-e2e"}]}.
{profiles, [{e2e, [{relx, [{output_dir, "$CONSUMER/rel-e2e"}]}]}]}.
{lfe, [{command_timeout, infinity}]}.
REBAR

assert_zero "candidate release builds with configured e2e profile" as e2e release
RELEASE_ROOT="$CONSUMER/rel-e2e/command_probe_release"
RELEASE_BIN="$RELEASE_ROOT/bin"
RELEASE_LAUNCHER="$RELEASE_BIN/command_probe_release"
[ -x "$RELEASE_LAUNCHER" ] || fail "generated release launcher is missing"
RELEASE_PROBE="$RELEASE_BIN/command_probe.escript"
cat > "$RELEASE_PROBE" <<'ESCRIPT'
#!/usr/bin/env escript
main(["timeout", PidFile, StopFile]) ->
    ok = file:write_file(PidFile, os:getpid()),
    io:format("release-timeout-ready~n"),
    wait_for_stop(StopFile, 50),
    halt(0);
main(["exit7"]) ->
    io:format("release-failure-stdout~n"),
    io:format(standard_error, "release-failure-stderr~n", []),
    halt(7);
main(Args) ->
    io:format("RELEASE_ARGV_HEX:~s~n", [string:join([hex(A) || A <- Args], ",")]),
    io:format("release-success-stdout~n"),
    io:format(standard_error, "release-success-stderr~n", []),
    halt(0).
hex(Text) -> hex_bytes(unicode:characters_to_binary(Text)).
hex_bytes(Binary) ->
    lists:flatten([io_lib:format("~2.16.0B", [Byte]) || <<Byte>> <= Binary]).
wait_for_stop(_StopFile, 0) -> ok;
wait_for_stop(StopFile, Count) ->
    case filelib:is_file(StopFile) of
        true -> ok;
        false -> timer:sleep(100), wait_for_stop(StopFile, Count - 1)
    end.
ESCRIPT
chmod 755 "$RELEASE_PROBE"
RELEASE_ARGS=("hello world" "quote'and\"" "雪'x" "123" "" "," "--" "; touch release-must-not-exist" '$(touch release-also-must-not-exist)')
DEBUG=1 PROFILE=e2e assert_zero "run-release reaches generated relx escript launcher" \
    lfe run-release -- escript bin/command_probe.escript "${RELEASE_ARGS[@]}"
assert_out_has "generated release receives exact mixed argv" \
    "RELEASE_ARGV_HEX:68656C6C6F20776F726C64,71756F746527616E6422,E99BAA2778,313233,,2C,2D2D,3B20746F7563682072656C656173652D6D7573742D6E6F742D6578697374,2428746F7563682072656C656173652D616C736F2D6D7573742D6E6F742D657869737429"
if ! grep -F 'Executing:' "$OUT" | grep -Fq '雪'; then
    fail "actual release DEBUG diagnostic does not contain Unicode argv"
fi
pass "actual release DEBUG diagnostic contains Unicode argv"
assert_out_has "generated release stdout is streamed" release-success-stdout
assert_out_has "generated release stderr is streamed" release-success-stderr
[ ! -e "$CONSUMER/release-must-not-exist" ] || fail "release shell separator created a side effect"
[ ! -e "$CONSUMER/release-also-must-not-exist" ] || fail "release command substitution created a side effect"
pass "generated release launcher forwards argv without shell interpretation"

assert_nonzero "relx launcher normalizes child status 7 to nonzero" \
    as e2e lfe run-release escript bin/command_probe.escript exit7
assert_out_has "relx failure stdout is streamed" release-failure-stdout
assert_out_has "relx failure stderr is streamed" release-failure-stderr
assert_out_has "run-release reports the actual relx wrapper status" "status: 1"

cat > "$CONSUMER/rebar.config" <<REBAR
{plugins, [rebar3_lfe]}.
{deps, [{lfe, "2.2.2"}, {erlexec, "2.6.0"}]}.
{escript_name, "command_probe"}.
{escript_main_app, command_e2e}.
{relx, [{release, {command_probe_release, "0.1.0"}, [command_e2e]},
        {include_erts, false},
        {extended_start_script, true}]}.
{profiles, [{e2e, [{relx, [{output_dir, "$CONSUMER/rel-e2e"}]}]}]}.
{lfe, [{command_timeout, 1000}]}.
REBAR
assert_zero "output resets inactivity timeout instead of total deadline" \
    lfe run-escript -- steady
COUNT="$(grep -cF steady-output "$OUT")"
[ "$COUNT" -eq 3 ] || fail "expected three steady output chunks, found $COUNT"
pass "all output chunks arrive across multiple timeout intervals"

PID_FILE="$E2E_TMP/timeout-child.pid"
assert_nonzero "silent child times out through the namespaced CLI" \
    lfe do run-escript -- timeout "$PID_FILE"
assert_out_has "timed child emitted readiness before timeout" timeout-child-ready
[ -s "$PID_FILE" ] || fail "timeout child did not record its PID"
PID="$(cat "$PID_FILE")"
if /bin/kill -0 "$PID" 2>/dev/null; then fail "timeout left child PID $PID alive"; fi
pass "timeout observes the immediate child PID dead"

RELEASE_PID_FILE="$E2E_TMP/release-timeout-child.pid"
RELEASE_STOP_FILE="$E2E_TMP/release-timeout-child.stop"
assert_nonzero "actual generated relx foreground workload times out" \
    as e2e lfe run-release -- escript bin/command_probe.escript timeout "$RELEASE_PID_FILE" "$RELEASE_STOP_FILE"
assert_out_has "generated release workload emitted readiness" release-timeout-ready
[ -s "$RELEASE_PID_FILE" ] || fail "generated release workload did not record its PID"
RELEASE_PID="$(cat "$RELEASE_PID_FILE")"
if /bin/kill -0 "$RELEASE_PID" 2>/dev/null; then
    : > "$RELEASE_STOP_FILE"
    fail "release timeout left foreground workload PID $RELEASE_PID alive"
fi
pass "actual generated relx foreground workload PID is dead after timeout"

MARKER="$E2E_TMP/invalid-timeout-child-started"
cat > "$CONSUMER/rebar.config" <<REBAR
{plugins, [rebar3_lfe]}.
{deps, [{lfe, "2.2.2"}, {erlexec, "2.6.0"}]}.
{escript_name, "command_probe"}.
{escript_main_app, command_e2e}.
{relx, [{release, {command_probe_release, "0.1.0"}, [command_e2e]},
        {include_erts, false},
        {extended_start_script, true}]}.
{profiles, [{e2e, [{relx, [{output_dir, "$CONSUMER/rel-e2e"}]}]}]}.
{lfe, [{command_timeout, 0}]}.
REBAR
assert_nonzero "invalid timeout is rejected by the CLI" \
    lfe do run-escript -- mark "$MARKER"
[ ! -e "$MARKER" ] || fail "invalid timeout started the child"
assert_out_has "invalid timeout diagnostic is present" invalid_command_timeout

cat > "$CONSUMER/rebar.config" <<REBAR
{plugins, [rebar3_lfe]}.
{deps, [{lfe, "2.2.2"}, {erlexec, "2.6.0"}]}.
{escript_name, "command_probe"}.
{escript_main_app, command_e2e}.
{relx, [{release, {command_probe_release, "0.1.0"}, [command_e2e]},
        {include_erts, false},
        {extended_start_script, true},
        {output_dir, "$CONSUMER/rel-e2e"}]}.
{profiles, [{e2e, [{relx, [{output_dir, "$CONSUMER/rel-e2e"}]}]}]}.
{lfe, [{command_timeout, 1000}]}.
REBAR

SHELL_MARKER="$E2E_TMP/missing-shell-child-started"
guard
STATUS=0
env -u SHELL -u ERL_AFLAGS -u ERL_FLAGS -u ESCRIPT_EMULATOR \
    HOME="$E2E_TMP/home" TMPDIR="$E2E_TMP/tmp" \
    REBAR_GLOBAL_CONFIG_DIR="$E2E_TMP/global-config" \
    REBAR_CACHE_DIR="$E2E_TMP/cache" ERL_LIBS="$CONSUMER/_checkouts" \
    "$REBAR3" lfe run-escript -- mark "$SHELL_MARKER" >"$OUT" 2>&1 || STATUS=$?
[ "$STATUS" -ne 0 ] || fail "missing-SHELL command unexpectedly succeeded"
grep -qF erlexec_requires_shell_environment "$OUT" ||
    fail "missing-SHELL command did not report the erlexec prerequisite"
[ ! -e "$SHELL_MARKER" ] || fail "missing-SHELL command started its child"
pass "fresh CLI reports missing SHELL before starting the child"

SHELL_MARKER="$E2E_TMP/unsupported-shell-child-started"
guard
STATUS=0
env -u ERL_AFLAGS -u ERL_FLAGS -u ESCRIPT_EMULATOR \
    SHELL="$E2E_TMP/no-such-shell" HOME="$E2E_TMP/home" TMPDIR="$E2E_TMP/tmp" \
    REBAR_GLOBAL_CONFIG_DIR="$E2E_TMP/global-config" \
    REBAR_CACHE_DIR="$E2E_TMP/cache" ERL_LIBS="$CONSUMER/_checkouts" \
    "$REBAR3" lfe run-escript -- mark "$SHELL_MARKER" >"$OUT" 2>&1 || STATUS=$?
[ "$STATUS" -ne 0 ] || fail "nonexistent SHELL command unexpectedly succeeded"
grep -qF group_cleanup_unavailable "$OUT" ||
    fail "nonexistent SHELL did not report unavailable cleanup"
[ ! -e "$SHELL_MARKER" ] || fail "nonexistent SHELL started its child"
pass "fresh CLI rejects a nonempty nonexistent SHELL before starting the child"

SHELL_MARKER="$E2E_TMP/non-shell-success-child-started"
guard
STATUS=0
env -u ERL_AFLAGS -u ERL_FLAGS -u ESCRIPT_EMULATOR \
    SHELL=/usr/bin/true HOME="$E2E_TMP/home" TMPDIR="$E2E_TMP/tmp" \
    REBAR_GLOBAL_CONFIG_DIR="$E2E_TMP/global-config" \
    REBAR_CACHE_DIR="$E2E_TMP/cache" ERL_LIBS="$CONSUMER/_checkouts" \
    "$REBAR3" lfe run-escript -- mark "$SHELL_MARKER" >"$OUT" 2>&1 || STATUS=$?
[ "$STATUS" -ne 0 ] || fail "non-shell success executable unexpectedly passed preflight"
grep -qF group_cleanup_unavailable "$OUT" ||
    fail "non-shell success executable did not report unavailable cleanup"
[ ! -e "$SHELL_MARKER" ] || fail "non-shell success executable started its child"
pass "fresh CLI rejects SHELL=/usr/bin/true before starting the child"

echo "==> All candidate command E2E assertions passed."
