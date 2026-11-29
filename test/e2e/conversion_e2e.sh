#!/usr/bin/env bash
# Candidate-pinned end-to-end checks for the real conversion providers.
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_ROOT="$(cd "$SCRIPT_DIR/../.." && pwd)"
REBAR3="${REBAR3:-rebar3}"
E2E_TMP="$(mktemp -d)"
GLOBAL_CONFIG="$E2E_TMP/global"
CACHE_DIR="$E2E_TMP/cache"
CONSUMER="$E2E_TMP/consumer"

cleanup() {
    rm -rf "$E2E_TMP"
}
trap cleanup EXIT

fail() {
    printf '  FAIL  %s\n' "$*" >&2
    if [ -s "$E2E_TMP/output.log" ]; then cat "$E2E_TMP/output.log" >&2; fi
    exit 1
}
pass() { printf '  PASS  %s\n' "$*"; }

PLUGIN_EBIN="$REPO_ROOT/_build/default/lib/rebar3_lfe/ebin"
LFE_APP="$REPO_ROOT/_build/default/lib/lfe"
LFMT_EBIN="$REPO_ROOT/_build/default/lib/lfmt/ebin"
[ -f "$PLUGIN_EBIN/r3lfe_prv_defabulate.beam" ] || fail "candidate plugin is not built"
[ -d "$LFE_APP/ebin" ] || fail "pinned LFE runtime is not built"
[ -f "$LFMT_EBIN/lfmt.beam" ] || fail "pinned lfmt runtime is not built"

mkdir -p "$GLOBAL_CONFIG" "$CACHE_DIR" \
    "$CONSUMER/_checkouts/rebar3_lfe/ebin" "$CONSUMER/_checkouts/lfe" "$CONSUMER/src"
cp -R "$PLUGIN_EBIN/." "$CONSUMER/_checkouts/rebar3_lfe/ebin/"
cp "$LFMT_EBIN"/*.beam "$CONSUMER/_checkouts/rebar3_lfe/ebin/"
cp -R "$LFE_APP/." "$CONSUMER/_checkouts/lfe/"
cmp "$PLUGIN_EBIN/r3lfe_prv_defabulate.beam" \
    "$CONSUMER/_checkouts/rebar3_lfe/ebin/r3lfe_prv_defabulate.beam" ||
    fail "consumer defabulate beam differs from candidate"
cmp "$PLUGIN_EBIN/r3lfe_conversion.beam" \
    "$CONSUMER/_checkouts/rebar3_lfe/ebin/r3lfe_conversion.beam" ||
    fail "consumer publisher beam differs from candidate"

cat > "$CONSUMER/rebar.config" <<'REBAR'
{plugins, [rebar3_lfe]}.
{deps, [{lfe, "2.2.2"}]}.
REBAR
cat > "$CONSUMER/src/conversion_e2e.app.src" <<'APPSRC'
{application, conversion_e2e, [
    {vsn, "0.1.0"},
    {modules, []},
    {applications, [kernel, stdlib, lfe]}
]}.
APPSRC

export REBAR_GLOBAL_CONFIG_DIR="$GLOBAL_CONFIG"
export REBAR_CACHE_DIR="$CACHE_DIR"
export ERL_LIBS="$CONSUMER/_checkouts"
cd "$CONSUMER"
"$REBAR3" compile >"$E2E_TMP/output.log" 2>&1 || fail "consumer compile failed"

cat > input.erl <<'ERL'
{key, value}.
[alpha, {nested, 2}].
ERL
"$REBAR3" lfe confabulate --input input.erl --output canonical.lfe >"$E2E_TMP/output.log" 2>&1 || fail "confabulate failed"
"$REBAR3" lfe defabulate --input canonical.lfe --output roundtrip.erl >"$E2E_TMP/output.log" 2>&1 || fail "defabulate failed"
erl -noshell -eval '
    {ok, Input} = file:consult("input.erl"),
    {ok, Output} = file:consult("roundtrip.erl"),
    Input = Output,
    halt(0).
' || fail "provider roundtrip changed consulted terms"
pass "both providers preserve consulted values and shape"

printf '(#(a b) #(c d))\n' > legacy.lfe
"$REBAR3" lfe defabulate --input legacy.lfe --output wrapped.erl >"$E2E_TMP/output.log" 2>&1 || fail "canonical list conversion failed"
"$REBAR3" lfe defabulate --input legacy.lfe --output unwrapped.erl --unwrap-list >"$E2E_TMP/output.log" 2>&1 || fail "explicit list unwrap failed"
erl -noshell -eval '
    {ok, Wrapped} = file:consult("wrapped.erl"),
    [[{a,b},{c,d}]] = Wrapped,
    {ok, Unwrapped} = file:consult("unwrapped.erl"),
    [{a,b},{c,d}] = Unwrapped,
    halt(0).
' || fail "canonical or explicit legacy list shape changed"
pass "default list shape and explicit --unwrap-list"

printf '' > empty.lfe
printf 'OLD-BYTES' > empty.erl
"$REBAR3" lfe defabulate --input empty.lfe --output empty.erl --force >"$E2E_TMP/output.log" 2>&1 || fail "empty forced conversion failed"
[ -f empty.erl ] && [ ! -s empty.erl ] || fail "empty output was not published"
pass "empty --force publishes a real empty file"

printf 'KEEP' > protected.erl
if "$REBAR3" lfe defabulate --input legacy.lfe --output protected.erl >"$E2E_TMP/output.log" 2>&1; then
    fail "no-force conversion unexpectedly replaced an existing output"
fi
[ "$(cat protected.erl)" = KEEP ] || fail "no-force failure changed existing bytes"
pass "no-force failure preserves prior bytes"

printf '#.(self)\n' > opaque.lfe
printf 'KEEP-PID' > opaque.erl
if "$REBAR3" lfe defabulate --input opaque.lfe --output opaque.erl --force >"$E2E_TMP/output.log" 2>&1; then
    fail "opaque trusted-reader result unexpectedly converted"
fi
[ "$(cat opaque.erl)" = KEEP-PID ] || fail "unrepresentable result replaced prior bytes"
if "$REBAR3" lfe defabulate --input opaque.lfe --output absent-opaque.erl >"$E2E_TMP/output.log" 2>&1; then
    fail "opaque trusted-reader result unexpectedly converted without prior output"
fi
[ ! -e absent-opaque.erl ] || fail "opaque result created an output"
pass "opaque native reader result is rejected before publication"

echo "==> All conversion e2e assertions passed."
