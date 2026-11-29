#!/usr/bin/env bash
# End-to-end package compilation checks through the real rebar3 provider hooks.
# Run after `rebar3 compile` has built this checkout and its pinned dependencies.
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_ROOT="$(cd "$SCRIPT_DIR/../.." && pwd)"
REBAR3="${REBAR3:-rebar3}"
KEEP_TMP="${1:-}"
E2E_TMP="$(mktemp -d)"
GLOBAL_CONFIG="$E2E_TMP/global"
CACHE_DIR="$E2E_TMP/cache"
mkdir -p "$GLOBAL_CONFIG" "$CACHE_DIR"
cleanup() {
    if [ "$KEEP_TMP" = "--keep-tmp" ]; then
        echo "(temp dir kept at $E2E_TMP)"
    else
        rm -rf "$E2E_TMP"
    fi
}
trap cleanup EXIT

pass() { printf '  PASS  %s\n' "$*"; }
fail() {
    printf '  FAIL  %s\n' "$*" >&2
    if [ -s "$E2E_TMP/output.log" ]; then cat "$E2E_TMP/output.log" >&2; fi
    exit 1
}
run_ok() {
    if ! REBAR_GLOBAL_CONFIG_DIR="$GLOBAL_CONFIG" REBAR_CACHE_DIR="$CACHE_DIR" \
        "$REBAR3" "$@" >"$E2E_TMP/output.log" 2>&1; then
        fail "command failed: $*"
    fi
}
run_reject() {
    local status=0
    REBAR_GLOBAL_CONFIG_DIR="$GLOBAL_CONFIG" REBAR_CACHE_DIR="$CACHE_DIR" \
        "$REBAR3" "$@" >"$E2E_TMP/output.log" 2>&1 || status=$?
    [ "$status" -ne 0 ] || fail "command unexpectedly succeeded: $*"
}

PLUGIN_EBIN="$REPO_ROOT/_build/default/lib/rebar3_lfe/ebin"
LFE_APP="$REPO_ROOT/_build/default/lib/lfe"
LFMT_EBIN="$REPO_ROOT/_build/default/lib/lfmt/ebin"
[ -f "$PLUGIN_EBIN/r3lfe_prv_compile.beam" ] || fail "candidate plugin is not built; run rebar3 compile first"
[ -d "$LFE_APP/ebin" ] || fail "pinned LFE runtime is not built"
[ -f "$LFMT_EBIN/lfmt.beam" ] || fail "pinned lfmt runtime is not built"

setup_consumer() {
    local dir="$1" app="$2"
    mkdir -p "$dir/_checkouts/rebar3_lfe/ebin" "$dir/_checkouts/lfe"
    cp -R "$PLUGIN_EBIN/." "$dir/_checkouts/rebar3_lfe/ebin/"
    cp "$LFMT_EBIN"/*.beam "$dir/_checkouts/rebar3_lfe/ebin/"
    cp -R "$LFE_APP/." "$dir/_checkouts/lfe/"
    cmp "$PLUGIN_EBIN/r3lfe_prv_compile.beam" \
        "$dir/_checkouts/rebar3_lfe/ebin/r3lfe_prv_compile.beam" ||
        fail "consumer plugin beams do not match the current candidate"
    cat > "$dir/rebar.config" <<'REBAR'
{plugins, [rebar3_lfe]}.
{deps, [{lfe, "2.2.2"}]}.
{provider_hooks, [{pre, [{compile, {lfe, compile}}]}]}.
REBAR
    mkdir -p "$dir/src"
    cat > "$dir/src/$app.app.src" <<APPSRC
{application, $app, [
    {description, "package safety e2e fixture"},
    {vsn, "0.1.0"},
    {applications, [kernel, stdlib, lfe]}
]}.
APPSRC
}

# Mixed flat/nested source reaches the real pre-compile hook and explicit
# provider. Original-directory includes and dependency include-lib are used.
MIXED="$E2E_TMP/mixed"
setup_consumer "$MIXED" package_mixed
mkdir -p "$MIXED/src/my"
cat > "$MIXED/src/flat@ok.lfe" <<'LFE'
(defmodule flat@ok
  (export (value 0)))
(defun value () 'flat-ok)
LFE
cat > "$MIXED/src/my/local.lfe" <<'LFE'
(defmacro local-value () 42)
LFE
cat > "$MIXED/src/my/nested.lfe" <<'LFE'
(include-file "local.lfe")
(include-lib "lfe/include/clj.lfe")
(defmodule my.nested
  (export (value 0) (source-path 0)))
(defun value () (-> 40 (+ (local-value))))
(defun source-path () (FILE))
LFE
cp "$MIXED/src/flat@ok.lfe" "$E2E_TMP/flat.orig"
cp "$MIXED/src/my/nested.lfe" "$E2E_TMP/nested.orig"

cd "$MIXED"
MIXED_REAL="$(pwd -P)"
run_ok compile
pass "real rebar3 compile hook compiles mixed flat/nested sources"
EBIN="$MIXED/_build/default/lib/package_mixed/ebin"
[ -f "$EBIN/flat@ok.beam" ] && [ -f "$EBIN/my.nested.beam" ] || fail "expected beams missing from normal app ebin"
cat > "$E2E_TMP/inspect.erl" <<'ERL'
#!/usr/bin/env escript
main([Ebin, ExpectedSource]) ->
    _ = code:add_patha(Ebin),
    {module, 'flat@ok'} = code:load_file('flat@ok'),
    {module, 'my.nested'} = code:load_file('my.nested'),
    'flat-ok' = 'flat@ok':value(),
    82 = 'my.nested':value(),
    ExpectedSource = 'my.nested':'source-path'(),
    {ok, {'my.nested', [{compile_info, CompileInfo}]}} =
        beam_lib:chunks(filename:join(Ebin, "my.nested.beam"), [compile_info]),
    ExpectedSource = proplists:get_value(source, CompileInfo),
    io:format("values='flat-ok',82~nfile=~p~ncompile_info_source=~p~n",
              [ExpectedSource, proplists:get_value(source, CompileInfo)]).
ERL
escript "$E2E_TMP/inspect.erl" "$EBIN" "$MIXED_REAL/src/my/nested.lfe" \
    >"$E2E_TMP/runtime.log" 2>&1 || fail "compiled modules/metadata assertion failed"
grep -q "values='flat-ok',82" "$E2E_TMP/runtime.log" || fail "included source did not execute as expected"
grep -Fq "$MIXED_REAL/src/my/nested.lfe" "$E2E_TMP/runtime.log" || fail "FILE/compile metadata lost the original source path"
cmp "$E2E_TMP/flat.orig" "$MIXED/src/flat@ok.lfe" || fail "flat source bytes changed"
cmp "$E2E_TMP/nested.orig" "$MIXED/src/my/nested.lfe" || fail "nested source bytes changed"
[ ! -e "$MIXED/src/my.nested.lfe" ] || fail "flattened package copy was created"
pass "flat@ok, relative include, dependency include-lib, FILE, BEAM metadata, and source bytes"

run_ok lfe compile
pass "explicit rebar3 lfe compile succeeds"
mkdir -p "$MIXED/_build/prod/checkouts/lfe"
cp -R "$LFE_APP/." "$MIXED/_build/prod/checkouts/lfe/"
run_ok as prod lfe compile
[ -f "$MIXED/_build/prod/lib/package_mixed/ebin/my.nested.beam" ] || fail "prod profile beam missing"
pass "nondefault profile writes to its normal application ebin"

# Custom build base is an isolated rebar output root. Seed only its pinned LFE
# dependency runtime, as would be supplied by an already-built dependency.
cat >> "$MIXED/rebar.config" <<'REBAR'
{base_dir, "custom-build"}.
REBAR
for profile in default prod; do
    mkdir -p "$MIXED/custom-build/$profile/lib" "$MIXED/custom-build/$profile/checkouts/lfe"
    cp -R "$LFE_APP" "$MIXED/custom-build/$profile/lib/lfe"
    cp -R "$LFE_APP/." "$MIXED/custom-build/$profile/checkouts/lfe/"
done
run_ok as prod lfe compile
[ -f "$MIXED/custom-build/prod/lib/package_mixed/ebin/my.nested.beam" ] ||
    fail "custom base_dir profile beam missing"
pass "custom base_dir preserves the normal profile/app output layout"

# A source-level compiler failure must retain originals and report the actual
# source path and line, never a flattened temporary path.
cp "$MIXED/src/my/nested.lfe" "$E2E_TMP/nested.valid"
cat >> "$MIXED/src/my/nested.lfe" <<'LFE'
(defun broken () (missing-call
LFE
run_reject lfe compile
LINE="$(wc -l < "$MIXED/src/my/nested.lfe" | tr -d ' ')"
grep -Fq "$MIXED_REAL/src/my/nested.lfe" "$E2E_TMP/output.log" || fail "compile error omitted original source path"
grep -Fq "[{$LINE,lfe_parse," "$E2E_TMP/output.log" || fail "compile error omitted original source line"
! grep -Fq 'my.nested.lfe' "$E2E_TMP/output.log" || fail "compile error referred to a flattened source path"
cmp "$E2E_TMP/flat.orig" "$MIXED/src/flat@ok.lfe" || fail "flat source changed on compile failure"
cp "$E2E_TMP/nested.valid" "$MIXED/src/my/nested.lfe"
pass "compile failure reports original path/line and preserves source bytes"

# Real compile hook rejection for an identity collision across configured roots.
COLLISION="$E2E_TMP/collision"
setup_consumer "$COLLISION" package_collision
mkdir -p "$COLLISION/src" "$COLLISION/extra/my"
cat >> "$COLLISION/rebar.config" <<'REBAR'
{src_dirs, ["src", "extra"]}.
REBAR
cat > "$COLLISION/src/my.pkg.lfe" <<'LFE'
(defmodule my.pkg (export (value 0)))
(defun value () 'flat-sentinel)
LFE
cat > "$COLLISION/extra/my/pkg.lfe" <<'LFE'
(defmodule my.pkg (export (value 0)))
(defun value () 'nested-source)
LFE
cp "$COLLISION/src/my.pkg.lfe" "$E2E_TMP/collision-flat.orig"
cp "$COLLISION/extra/my/pkg.lfe" "$E2E_TMP/collision-nested.orig"
cd "$COLLISION"
COLLISION_REAL="$(pwd -P)"
run_reject compile
grep -Fq 'module_collision' "$E2E_TMP/output.log" || fail "collision error omitted the error tag"
grep -Fq "$COLLISION_REAL/src/my.pkg.lfe" "$E2E_TMP/output.log" || fail "collision error omitted flat source path"
grep -Fq "$COLLISION_REAL/extra/my/pkg.lfe" "$E2E_TMP/output.log" || fail "collision error omitted nested source path"
cmp "$E2E_TMP/collision-flat.orig" "$COLLISION/src/my.pkg.lfe" || fail "flat collision source changed"
cmp "$E2E_TMP/collision-nested.orig" "$COLLISION/extra/my/pkg.lfe" || fail "nested collision source changed"
if find "$COLLISION/_build/default/lib/package_collision/ebin" -name '*.beam' -print -quit 2>/dev/null | grep -q .; then
    fail "collision reached LFE beam output"
fi
pass "real rebar3 compile hook rejects cross-root collision before LFE beam output"
