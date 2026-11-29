#!/usr/bin/env bash
set -euo pipefail

SOURCE_DIR="$1"
SOURCE_BRANCH="$2"
SOURCE_HEAD="$3"
SCRATCH_ROOT="$4"
REBAR3="${REBAR3:-/opt/homebrew/bin/rebar3}"
E2E_TMP="$SCRATCH_ROOT/command-e2e"
CONSUMER="$E2E_TMP/consumer with spaces"
OUT="$E2E_TMP/output.log"

fail() {
    printf '  FAIL  %s\n' "$*" >&2
    if [ -s "$OUT" ]; then cat "$OUT" >&2; fi
    exit 1
}
pass() { printf '  PASS  %s\n' "$*"; }

guard() {
    [ "$(pwd -P)" = "$CONSUMER" ] || fail "unexpected cwd: $(pwd -P)"
    [ "$(git -C "$SOURCE_DIR" branch --show-current)" = "$SOURCE_BRANCH" ] || fail "source branch changed"
    [ "$(git -C "$SOURCE_DIR" rev-parse HEAD)" = "$SOURCE_HEAD" ] || fail "source revision changed"
}

capture() {
    local status=0
    guard
    env HOME="$E2E_TMP/home" TMPDIR="$E2E_TMP/tmp" \
        REBAR_GLOBAL_CONFIG_DIR="$E2E_TMP/global-config" \
        REBAR_CACHE_DIR="$E2E_TMP/cache" ERL_LIBS="$CONSUMER/_checkouts" \
        "$REBAR3" "$@" >"$OUT" 2>&1 || status=$?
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

rm -rf "$E2E_TMP"
mkdir -p "$E2E_TMP/home" "$E2E_TMP/tmp" "$E2E_TMP/global-config" \
    "$E2E_TMP/cache" "$CONSUMER/src" "$CONSUMER/_checkouts/rebar3_lfe/ebin" \
    "$CONSUMER/_checkouts/lfe/ebin"

PLUGIN_EBIN="$SCRATCH_ROOT/_build/default/lib/rebar3_lfe/ebin"
LFMT_EBIN="$SCRATCH_ROOT/_build/default/lib/lfmt/ebin"
LFE_APP="$SCRATCH_ROOT/_build/default/lib/lfe"
[ -f "$PLUGIN_EBIN/r3lfe_command.beam" ] || fail "candidate command module is not built"
[ -f "$LFMT_EBIN/lfmt.beam" ] || fail "pinned lfmt runtime is not built"
[ -d "$LFE_APP/ebin" ] || fail "pinned LFE runtime is not built"
cp -R "$PLUGIN_EBIN/." "$CONSUMER/_checkouts/rebar3_lfe/ebin/"
cp "$LFMT_EBIN"/*.beam "$CONSUMER/_checkouts/rebar3_lfe/ebin/"
cp -R "$LFE_APP/ebin/." "$CONSUMER/_checkouts/lfe/ebin/"
cmp "$PLUGIN_EBIN/r3lfe_command.beam" \
    "$CONSUMER/_checkouts/rebar3_lfe/ebin/r3lfe_command.beam" ||
    fail "consumer command runner differs from candidate"

cat > "$CONSUMER/rebar.config" <<'REBAR'
{plugins, [rebar3_lfe]}.
{escript_name, "command_probe"}.
{escript_main_app, command_e2e}.
{lfe, [{command_timeout, infinity}]}.
REBAR
cat > "$CONSUMER/src/command_e2e.app.src" <<'APPSRC'
{application, command_e2e, [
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
    timer:sleep(30000),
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

cd "$CONSUMER"
REPO_EBIN_PLUGIN="$CONSUMER/_checkouts/rebar3_lfe/ebin"
assert_zero "consumer compile from candidate plugin checkout" compile
assert_zero "candidate escriptize creates built probe" lfe escriptize

ARGS=("hello world" "quote'and\"" "123" "; touch must-not-exist"
      '$(touch also-must-not-exist)')
assert_zero "run-escript preserves exact argv through CLI" lfe run-escript -- "${ARGS[@]}"
assert_out_has "child records full argument vector" \
    "ARGV_HEX:68656C6C6F20776F726C64,71756F746527616E6422,313233,3B20746F756368206D7573742D6E6F742D6578697374,2428746F75636820616C736F2D6D7573742D6E6F742D657869737429"
assert_out_has "successful child stdout is streamed" success-stdout-marker
assert_out_has "successful child stderr is streamed" success-stderr-marker
[ ! -e "$CONSUMER/must-not-exist" ] || fail "shell separator created a side-effect file"
[ ! -e "$CONSUMER/also-must-not-exist" ] || fail "command substitution created a side-effect file"
pass "shell metacharacters have no side effects"

assert_nonzero "run-escript propagates child status 7" lfe run-escript -- exit7
assert_out_has "failed child stdout is streamed" failure-stdout-marker
assert_out_has "failed child stderr is streamed" failure-stderr-marker
assert_out_has "provider reports child status 7" "status: 7"

cat > "$CONSUMER/rebar.config" <<'REBAR'
{plugins, [rebar3_lfe]}.
{escript_name, "command_probe"}.
{escript_main_app, command_e2e}.
{lfe, [{command_timeout, 1000}]}.
REBAR
assert_zero "output resets the inactivity timeout rather than a total deadline" \
    lfe run-escript -- steady
COUNT="$(grep -cF steady-output "$OUT")"
[ "$COUNT" -eq 3 ] || fail "expected three steady output chunks, found $COUNT"
pass "all three chunks arrive across more than one timeout interval"

PID_FILE="$E2E_TMP/timeout-child.pid"
assert_nonzero "silent child times out through the CLI" lfe run-escript -- timeout "$PID_FILE"
assert_out_has "silent child emitted readiness before timeout" timeout-child-ready
[ -s "$PID_FILE" ] || fail "timeout child did not record its PID"
PID="$(cat "$PID_FILE")"
if /bin/kill -0 "$PID" 2>/dev/null; then fail "timeout left child PID $PID alive"; fi
pass "timeout observes the immediate child PID dead"

MARKER="$E2E_TMP/invalid-timeout-child-started"
cat > "$CONSUMER/rebar.config" <<'REBAR'
{plugins, [rebar3_lfe]}.
{escript_name, "command_probe"}.
{escript_main_app, command_e2e}.
{lfe, [{command_timeout, 0}]}.
REBAR
assert_nonzero "invalid timeout is rejected by the CLI" lfe run-escript -- mark "$MARKER"
[ ! -e "$MARKER" ] || fail "invalid timeout started the child"
assert_out_has "invalid timeout diagnostic is present" invalid_command_timeout

echo "==> All candidate command E2E assertions passed."
