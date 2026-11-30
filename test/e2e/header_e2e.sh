#!/usr/bin/env bash
# Real candidate-pinned CLI checks for literal transitive LFE header freshness.
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)"
SOURCE_DIR="$(cd "$SCRIPT_DIR/../.." && pwd -P)"
SOURCE_BRANCH="$(git -C "$SOURCE_DIR" branch --show-current)"
SOURCE_SHA="$(git -C "$SOURCE_DIR" rev-parse --verify HEAD^{commit})"
[ -z "$(git -C "$SOURCE_DIR" status --porcelain=v1 --untracked-files=all)" ] || {
    echo "candidate source is not clean" >&2; exit 1;
}
: "${CI_PIN_HEX_CACHE_SEED:?set to a physical third-party Hex cache seed}"
resolve_executable() {
    local input="$1" found
    if [[ "$input" = */* ]]; then
        [ -x "$input" ] || { echo "executable missing: $input" >&2; return 1; }
        found="$input"
    else
        found="$(command -v "$input")" || { echo "executable not found: $input" >&2; return 1; }
    fi
    printf '%s/%s\n' "$(cd "$(dirname "$found")" && pwd -P)" "$(basename "$found")"
}
REAL_REBAR3="$(resolve_executable "${REBAR3:-/opt/homebrew/bin/rebar3}")"
REAL_ESCRIPT="$(resolve_executable "${CI_PIN_REAL_ESCRIPT:-/opt/homebrew/bin/escript}")"
REAL_ERL="$(resolve_executable "${CI_PIN_REAL_ERL:-/opt/homebrew/bin/erl}")"
RUN_ROOT="$(mktemp -d "/private/tmp/rebar3-lfe-header-e2e.XXXXXXXX")"
RUN_ROOT="$(cd "$RUN_ROOT" && pwd -P)"
OWNER=codex-cc
printf 'owner=%s\npurpose=ci-pin-launch-v1\n' "$OWNER" > "$RUN_ROOT/OWNER"
mkdir -p "$RUN_ROOT/home" "$RUN_ROOT/tmp" "$RUN_ROOT/global-config" \
    "$RUN_ROOT/cache" "$RUN_ROOT/logs" "$RUN_ROOT/bin" "$RUN_ROOT/candidate"
: > "$RUN_ROOT/source-stage.tsv"
LAUNCHER="$SCRIPT_DIR/ci_pin_launch.sh"
for name in rebar3 escript erl; do
    cp /private/tmp/rebar3-lfe-arc04-s01-review-6wn4v1j1/validation05_vm_shim.py "$RUN_ROOT/bin/$name"
    chmod 755 "$RUN_ROOT/bin/$name"
done
[ "$(shasum -a 256 "$LAUNCHER" | awk '{print $1}')" = \
  067eef072fca4237d0d7bc422b545a21f53292e6496ca0a639752a1ad0a9021a ]
[ "$(shasum -a 256 "$RUN_ROOT/bin/rebar3" | awk '{print $1}')" = \
  4cb8fa60a50496cebd9d8ad4688a12a05ac9ab861465f38ce60a9210f2d08d1e ]
SEED="$(cd "$CI_PIN_HEX_CACHE_SEED" && pwd -P)"
[ -d "$SEED/hex" ] && SEED="$SEED/hex"
cp -RL "$SEED/." "$RUN_ROOT/cache/hex/"
find "$RUN_ROOT/cache/hex" -type f \( -name 'rebar3_lfe-*.tar' -o -name 'rebar3_lfe-*.etag' \) -delete
export CI_PIN_RUN_ROOT="$RUN_ROOT" CI_PIN_OWNER="$OWNER" CI_PIN_SOURCE="$SOURCE_DIR"
export CI_PIN_BRANCH="$SOURCE_BRANCH" CI_PIN_SHA="$SOURCE_SHA"
export CI_PIN_MANIFEST="$RUN_ROOT/source-stage.tsv" CI_PIN_LAUNCHER="$LAUNCHER"
export CI_PIN_REAL_REBAR3="$REAL_REBAR3" CI_PIN_REAL_ESCRIPT="$REAL_ESCRIPT" CI_PIN_REAL_ERL="$REAL_ERL"
export CI_PIN_STREAM_OUTPUT=1
export PATH="$RUN_ROOT/bin:/opt/homebrew/bin:/usr/bin:/bin" SHELL=/bin/bash

ATTEMPT=0
new_log() {
    ATTEMPT=$((ATTEMPT + 1))
    LOG="$(mktemp "$RUN_ROOT/logs/$(printf '%03d' "$ATTEMPT")-$1.XXXXXXXX")"
}
run_rebar() {
    local cwd="$1" label="$2" status=0
    shift 2
    case "$cwd" in "$RUN_ROOT"|"$RUN_ROOT"/*) ;; *) echo "cwd escapes owned root" >&2; return 1 ;; esac
    [ "$(git -C "$SOURCE_DIR" rev-parse HEAD)" = "$SOURCE_SHA" ] || return 1
    [ -z "$(git -C "$SOURCE_DIR" status --porcelain=v1 --untracked-files=all)" ] || return 1
    new_log "$label"
    (cd "$cwd" && "$RUN_ROOT/bin/rebar3" "$@") > "$LOG" 2>&1 || status=$?
    echo "exit=$status" >> "$LOG"
    [ "$status" -eq 0 ] || { cat "$LOG" >&2; return "$status"; }
    echo "PASS $label exit=0 log=$LOG"
}
run_escript() {
    local cwd="$1" label="$2" status=0
    shift 2
    new_log "$label"
    (cd "$cwd" && "$RUN_ROOT/bin/escript" "$@") > "$LOG" 2>&1 || status=$?
    echo "exit=$status" >> "$LOG"
    [ "$status" -eq 0 ] || { cat "$LOG" >&2; return "$status"; }
}
fail() { echo "FAIL $* (root=$RUN_ROOT log=${LOG:-none})" >&2; exit 1; }

# A fresh source clone is the producer; no first-party output or BEAM is copied.
git clone --bare --no-hardlinks "$SOURCE_DIR" "$RUN_ROOT/candidate/rebar3-lfe.git" \
    > "$RUN_ROOT/logs/git-copy.log" 2>&1
git clone --no-hardlinks "$RUN_ROOT/candidate/rebar3-lfe.git" "$RUN_ROOT/candidate-build" \
    >> "$RUN_ROOT/logs/git-copy.log" 2>&1
git -C "$RUN_ROOT/candidate-build" checkout --detach "$SOURCE_SHA" \
    >> "$RUN_ROOT/logs/git-copy.log" 2>&1
mkdir -p "$RUN_ROOT/candidate-build/include" "$RUN_ROOT/candidate-build/priv"
[ -z "$(git -C "$RUN_ROOT/candidate-build" status --porcelain=v1 --untracked-files=all)" ]
run_rebar "$RUN_ROOT/candidate-build" candidate-build compile
PLUGIN_EBIN="$RUN_ROOT/candidate-build/_build/default/lib/rebar3_lfe/ebin"
[ -f "$PLUGIN_EBIN/r3lfe_prv_compile.beam" ] || fail "candidate provider BEAM missing"
run_escript "$RUN_ROOT" candidate-file-url "$SCRIPT_DIR/template_config.escript" \
    file-url "$RUN_ROOT/candidate/rebar3-lfe.git"
PLUGIN_URL="$(grep '^file:' "$LOG" | tail -n 1)"
[ -n "$PLUGIN_URL" ] || fail "candidate Git URL missing"

write_project() {
    local dir="$1" app="$2" relative="$3" module="$4"
    mkdir -p "$dir/src" "$(dirname "$dir/src/$relative")"
    cat > "$dir/rebar.config" <<REBAR
{plugins, [{rebar3_lfe, {git, "$PLUGIN_URL", {ref, "$SOURCE_SHA"}}}]}.
{deps, [{lfe, "2.2.2"}]}.
{provider_hooks, [{pre, [{compile, {lfe, compile}}]}]}.
REBAR
    cat > "$dir/src/$app.app.src" <<APPSRC
{application, $app, [{vsn, "0.1.0"}, {applications, [kernel, stdlib, lfe]}]}.
APPSRC
    local basedir="$(dirname "$dir/src/$relative")"
    mkdir -p "$basedir/my"
    cat > "$basedir/leaf.lfe" <<'LEAF'
(defmacro answer () 40)
LEAF
    cat > "$basedir/root.lfe" <<'ROOT'
(include-file "leaf.lfe")
ROOT
    cat > "$basedir/my/local.lfe" <<'LOCAL'
(defmacro local-bonus () 2)
LOCAL
    cat > "$dir/src/$relative" <<LFE
(include-file "root.lfe")
(include-file "my/local.lfe")
(defmodule $module (export (value 0)))
(defun value () (+ (answer) (local-bonus)))
LFE
    cp "$dir/src/$relative" "$dir/main.original"
}
write_reader() {
    cat > "$RUN_ROOT/read_value.escript" <<'ESCRIPT'
#!/usr/bin/env escript
main([Ebin, ModuleText, ExpectedText]) ->
    Module = list_to_atom(ModuleText),
    Expected = list_to_integer(ExpectedText),
    true = code:add_patha(Ebin),
    {module, Module} = code:load_file(Module),
    Expected = apply(Module, value, []),
    io:format("module=~p value=~p~n", [Module, Expected]).
ESCRIPT
}
worker_count() {
    local count
    count="$(grep -E -c 'Compiling .*\.lfe' "$1" || true)"
    printf '%s\n' "$count"
}
set_input_stamp() {
    python3 - "$1" <<'PY'
import os, sys
p = sys.argv[1]
stamp = 2000000000 * 1_000_000_000
os.utime(p, ns=(stamp, stamp))
PY
}
check_value() {
    local dir="$1" app="$2" module="$3" expected="$4" label="$5"
    local ebin="$dir/_build/default/lib/$app/ebin"
    [ -f "$ebin/$module.beam" ] || fail "$label output BEAM missing"
    write_reader
    run_escript "$dir" "$label-runtime" "$RUN_ROOT/read_value.escript" "$ebin" "$module" "$expected"
    grep -Fq "value=$expected" "$LOG" || fail "$label runtime value mismatch"
}
exercise_noop_edit() {
    local dir="$1" app="$2" module="$3" label="$4" relative="$5"
    local main="$dir/src/$relative"
    local leaf log count
    leaf="$(dirname "$main")/leaf.lfe"
    run_rebar "$dir" "$label-cold" compile
    log="$LOG"; count="$(worker_count "$log")"
    [ "$count" -gt 0 ] || fail "$label cold compile selected no workers"
    echo "POPULATION $label cold_workers=$count log=$log"
    check_value "$dir" "$app" "$module" 42 "$label-cold"
    cmp "$dir/main.original" "$main" || fail "$label source changed during cold compile"

    run_rebar "$dir" "$label-noop" compile
    log="$LOG"; count="$(worker_count "$log")"
    [ "$count" -eq 0 ] || fail "$label no-op ran $count workers"
    echo "POPULATION $label noop_workers=$count log=$log"
    check_value "$dir" "$app" "$module" 42 "$label-noop"

    cat > "$leaf" <<'LEAF'
(defmacro answer () 50)
LEAF
    set_input_stamp "$leaf"
    run_rebar "$dir" "$label-transitive-edit" compile
    log="$LOG"; count="$(worker_count "$log")"
    [ "$count" -gt 0 ] || fail "$label transitive edit selected no workers"
    echo "POPULATION $label transitive_edit_workers=$count log=$log"
    check_value "$dir" "$app" "$module" 52 "$label-transitive-edit"
    cmp "$dir/main.original" "$main" || fail "$label importer source changed during transitive edit"

    run_rebar "$dir" "$label-after-edit-noop" compile
    log="$LOG"; count="$(worker_count "$log")"
    [ "$count" -eq 0 ] || fail "$label post-edit no-op ran $count workers"
    echo "POPULATION $label post_edit_noop_workers=$count log=$log"
    check_value "$dir" "$app" "$module" 52 "$label-after-edit-noop"
}

mkdir -p "$RUN_ROOT/consumers"
FLAT="$RUN_ROOT/consumers/flat"
write_project "$FLAT" flat_e2e src/main.lfe flat_probe
exercise_noop_edit "$FLAT" flat_e2e flat_probe flat src/main.lfe

MIXED="$RUN_ROOT/consumers/mixed"
write_project "$MIXED" mixed_e2e nested/main.lfe nested_probe
exercise_noop_edit "$MIXED" mixed_e2e nested_probe mixed src/nested/main.lfe

echo "PASS early flat+mixed cold/no-op/transitive-edit/no-op vertical slice"
echo "PIN $SOURCE_SHA"
echo "ROOT $RUN_ROOT"
