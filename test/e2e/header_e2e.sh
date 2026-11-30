#!/usr/bin/env bash
# Real candidate-pinned CLI checks for flat and mixed LFE header freshness.
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)"
SOURCE_DIR="$(cd "$SCRIPT_DIR/../.." && pwd -P)"
SOURCE_BRANCH="$(git -C "$SOURCE_DIR" branch --show-current)"
SOURCE_SHA="$(git -C "$SOURCE_DIR" rev-parse --verify HEAD^{commit})"
[ -z "$(git -C "$SOURCE_DIR" status --porcelain=v1 --untracked-files=all)" ] || {
    echo "candidate source is not clean" >&2; exit 1;
}
: "${CI_PIN_HEX_CACHE_SEED:?set to an ordinary third-party Hex cache seed}"
resolve_executable() {
    local input="$1" found
    if [[ "$input" = */* ]]; then
        [ -x "$input" ] || { echo "executable missing: $input" >&2; return 1; }
        found="$input"
    else
        found="$(command -v "$input")" || { echo "executable not found: $input" >&2; return 1; }
        [ -x "$found" ] || return 1
    fi
    printf '%s/%s\n' "$(cd "$(dirname "$found")" && pwd -P)" "$(basename "$found")"
}
REAL_REBAR3="$(resolve_executable "${REBAR3:-/opt/homebrew/bin/rebar3}")"
REAL_ESCRIPT="$(resolve_executable "${CI_PIN_REAL_ESCRIPT:-/opt/homebrew/bin/escript}")"
REAL_ERL="$(resolve_executable "${CI_PIN_REAL_ERL:-/opt/homebrew/bin/erl}")"
export PATH="$(dirname "$REAL_REBAR3"):$(dirname "$REAL_ESCRIPT"):$(dirname "$REAL_ERL"):/usr/bin:/bin"
TMP_PARENT="${TMPDIR:-/tmp}"
mkdir -p "$TMP_PARENT"
TMP_PARENT="$(cd "$TMP_PARENT" && pwd -P)"
RUN_ROOT="$(mktemp -d "$TMP_PARENT/rebar3-lfe-header-e2e.XXXXXXXX")"
RUN_ROOT="$(cd "$RUN_ROOT" && pwd -P)"
OWNER=codex-cc
printf 'owner=%s\npurpose=ci-pin-launch-v1\n' "$OWNER" > "$RUN_ROOT/OWNER"
mkdir -p "$RUN_ROOT/home" "$RUN_ROOT/tmp" "$RUN_ROOT/global-config" \
    "$RUN_ROOT/cache" "$RUN_ROOT/logs" "$RUN_ROOT/candidate" "$RUN_ROOT/consumers"
: > "$RUN_ROOT/source-stage.tsv"
LAUNCHER="$SCRIPT_DIR/ci_pin_launch.sh"
MANIFEST="$RUN_ROOT/source-stage.tsv"
[ "$(shasum -a 256 "$LAUNCHER" | awk '{print $1}')" = \
  067eef072fca4237d0d7bc422b545a21f53292e6496ca0a639752a1ad0a9021a ]
SEED="$(cd "$CI_PIN_HEX_CACHE_SEED" && pwd -P)"
[ -d "$SEED/hex" ] && SEED="$SEED/hex"
mkdir -p "$RUN_ROOT/cache/hex"
cp -RL "$SEED/." "$RUN_ROOT/cache/hex/"
find "$RUN_ROOT/cache/hex" -type f \( -name 'rebar3_lfe-*.tar' -o -name 'rebar3_lfe-*.etag' \) -delete
export CI_PIN_STREAM_OUTPUT=1
ATTEMPT=0
new_log() {
    ATTEMPT=$((ATTEMPT + 1))
    LOG="$(mktemp "$RUN_ROOT/logs/$(printf '%03d' "$ATTEMPT")-$1.XXXXXXXX")"
}
fail() { echo "FAIL $* (root=$RUN_ROOT log=${LOG:-none})" >&2; exit 1; }
run_rebar() {
    local cwd="$1" label="$2" status=0
    shift 2
    case "$cwd" in "$RUN_ROOT"|"$RUN_ROOT"/*) ;; *) fail "cwd escapes owned root" ;; esac
    [ -d "$cwd" ] && [ "$(cd "$cwd" && pwd -P)" = "$cwd" ] || fail "cwd is not physical"
    [ "$(git -C "$SOURCE_DIR" branch --show-current)" = "$SOURCE_BRANCH" ] || fail "source branch changed"
    [ "$(git -C "$SOURCE_DIR" rev-parse HEAD^{commit})" = "$SOURCE_SHA" ] || fail "source pin changed"
    [ -z "$(git -C "$SOURCE_DIR" status --porcelain=v1 --untracked-files=all)" ] || fail "source became dirty"
    new_log "$label"
    /bin/bash "$LAUNCHER" "$RUN_ROOT" "$OWNER" "$SOURCE_DIR" \
        "$SOURCE_BRANCH" "$SOURCE_SHA" "$MANIFEST" "$cwd" "$label" -- \
        "$REAL_REBAR3" "$@" > "$LOG" 2>&1 || status=$?
    echo "exit=$status" >> "$LOG"
    [ "$status" -eq 0 ] || { cat "$LOG" >&2; fail "$label rebar command failed with $status"; }
    echo "PASS $label exit=0 log=$LOG"
}
run_reject() {
    local cwd="$1" label="$2" status=0
    shift 2
    new_log "$label"
    /bin/bash "$LAUNCHER" "$RUN_ROOT" "$OWNER" "$SOURCE_DIR" \
        "$SOURCE_BRANCH" "$SOURCE_SHA" "$MANIFEST" "$cwd" "$label" -- \
        "$REAL_REBAR3" "$@" > "$LOG" 2>&1 || status=$?
    echo "exit=$status" >> "$LOG"
    [ "$status" -ne 0 ] || fail "$label unexpectedly succeeded"
    grep -Fq 'command=' "$LOG" || fail "$label was rejected before executing the consumer command"
    echo "EXPECTED-FAIL $label exit=$status log=$LOG"
}
run_escript() {
    local cwd="$1" label="$2" status=0
    shift 2
    new_log "$label"
    /bin/bash "$LAUNCHER" "$RUN_ROOT" "$OWNER" "$SOURCE_DIR" \
        "$SOURCE_BRANCH" "$SOURCE_SHA" "$MANIFEST" "$cwd" "$label" -- \
        "$REAL_ESCRIPT" "$@" > "$LOG" 2>&1 || status=$?
    echo "exit=$status" >> "$LOG"
    [ "$status" -eq 0 ] || { cat "$LOG" >&2; fail "$label escript failed with $status"; }
}

# Copy only third-party Hex cache data. The candidate producer is a clean,
# no-hardlinks clone; no first-party BEAM or _build output is seeded.
git clone --bare --no-hardlinks "$SOURCE_DIR" "$RUN_ROOT/candidate/rebar3-lfe.git" \
    > "$RUN_ROOT/logs/git-copy.log" 2>&1
git clone --no-hardlinks "$RUN_ROOT/candidate/rebar3-lfe.git" "$RUN_ROOT/candidate-build" \
    >> "$RUN_ROOT/logs/git-copy.log" 2>&1
git -C "$RUN_ROOT/candidate-build" checkout --detach "$SOURCE_SHA" \
    >> "$RUN_ROOT/logs/git-copy.log" 2>&1
mkdir -p "$RUN_ROOT/candidate-build/include" "$RUN_ROOT/candidate-build/priv"
[ -z "$(git -C "$RUN_ROOT/candidate-build" status --porcelain=v1 --untracked-files=all)" ] || fail "producer clone not clean"
run_rebar "$RUN_ROOT/candidate-build" candidate-build compile
PLUGIN_EBIN="$RUN_ROOT/candidate-build/_build/default/lib/rebar3_lfe/ebin"
[ -f "$PLUGIN_EBIN/r3lfe_incremental.beam" ] || fail "candidate incremental helper BEAM missing"
[ "$(git -C "$RUN_ROOT/candidate-build" rev-parse HEAD^{commit})" = "$SOURCE_SHA" ] || fail "producer candidate ref mismatch"
[ -z "$(git -C "$RUN_ROOT/candidate-build" status --porcelain=v1 --untracked-files=all)" ] || fail "producer clone dirty after build"
run_escript "$RUN_ROOT" candidate-file-url "$SCRIPT_DIR/template_config.escript" \
    file-url "$RUN_ROOT/candidate/rebar3-lfe.git"
PLUGIN_URL="$(grep '^file:' "$LOG" | tail -n 1)"
[ -n "$PLUGIN_URL" ] || fail "candidate Git URL missing"

write_project() {
    local dir="$1" app="$2" relative="$3" module="$4"
    local basedir="$dir/src/$relative"
    basedir="$(dirname "$basedir")"
    mkdir -p "$dir/src" "$dir/include" "$dir/priv" "$basedir"
    cat > "$dir/rebar.config" <<REBAR
{plugins, [{rebar3_lfe, {git, "$PLUGIN_URL", {ref, "$SOURCE_SHA"}}}]}.
{deps, [{lfe, "2.2.2"}]}.
{provider_hooks, [{pre, [{compile, {lfe, compile}}]}]}.
{lfe_include_dirs, ["include"]}.
REBAR
    cat > "$dir/src/$app.app.src" <<APPSRC
{application, $app, [{vsn, "0.1.0"}, {applications, [kernel, stdlib, lfe]}]}.
APPSRC
    mkdir -p "$basedir/my"
    cat > "$basedir/leaf.lfe" <<'LEAF'
(defmacro answer () 40)
LEAF
    cat > "$basedir/root.lfe" <<'ROOT'
(include-file "leaf.lfe")
(defmacro root-bonus () 0)
ROOT
    cat > "$basedir/local.lfe" <<'LOCAL'
(defmacro local-bonus () 2)
LOCAL
    cat > "$basedir/choose.lfe" <<'CHOOSE'
(defmacro selected-choice () 3)
CHOOSE
    cat > "$dir/include/choose.lfe" <<'ALT'
(defmacro selected-choice () 9)
ALT
    cat > "$basedir/context-root.hrl" <<'HRL'
-define(HEADER_ENABLED, 1).
-include("context-child.hrl").
HRL
    cat > "$basedir/context-child.hrl" <<'HRL'
-ifdef(HEADER_ENABLED).
-include("context-active.hrl").
-else.
-include("context-inactive-missing.hrl").
-endif.
HRL
    cat > "$basedir/context-active.hrl" <<'HRL'
-define(ACTIVE_HEADER, 1).
HRL
    cat > "$dir/src/$relative" <<LFE
(include-file "choose.lfe")
(include-file "root.lfe")
(include-file "local.lfe")
(include-file "context-root.hrl")
(defmodule $module (export (value 0) (choice 0)))
(defun value () (+ (answer) (local-bonus) (root-bonus)))
(defun choice () (selected-choice))
LFE
    cp "$dir/src/$relative" "$dir/main.original"
    cat > "$dir/src/unrelated.lfe" <<'OTHER'
(defmodule unrelated (export (value 0)))
(defun value () 777)
OTHER
}
source_population() {
    local dir="$1" expected="$2" nested=0 flat=0 path rel
    while IFS= read -r -d '' path; do
        rel="${path#"$dir/src/"}"
        if [[ "$rel" == */* ]]; then nested=$((nested + 1)); else flat=$((flat + 1)); fi
    done < <(find "$dir/src" -type f -name '*.lfe' -print0)
    if [ "$expected" = flat ]; then
        [ "$flat" -gt 0 ] && [ "$nested" -eq 0 ] || fail "flat source population is not all immediate files: flat=$flat nested=$nested"
    else
        [ "$flat" -gt 0 ] && [ "$nested" -gt 0 ] || fail "mixed population lacks real flat+nested sources: flat=$flat nested=$nested"
    fi
    echo "STRUCTURE $expected flat_sources=$flat nested_sources=$nested"
}
worker_lines() {
    grep -E 'Compiling src/.*\.lfe' "$1" || true
}
worker_count() { worker_lines "$1" | wc -l | tr -d ' '; }
unique_worker_count() { worker_lines "$1" | awk -F'Compiling ' '{print $2}' | sort -u | wc -l | tr -d ' '; }
report_workers() {
    local label="$1" log="$2" count unique out
    out="$RUN_ROOT/logs/$label-worker-sources.txt"
    worker_lines "$log" > "$out"
    count="$(worker_count "$log")"; unique="$(unique_worker_count "$log")"
    echo "POPULATION $label app_worker_events=$count unique_app_sources=$unique log=$log sources=$out"
    cat "$out"
}
set_input_stamp() {
    python3 - "$1" "$2" <<'PY'
import os, sys
path, seconds = sys.argv[1], int(sys.argv[2])
stamp = seconds * 1_000_000_000
os.utime(path, ns=(stamp, stamp))
PY
}
capture_snapshot() {
    python3 - "$1" "$2" <<'PY'
import hashlib, json, os, sys
p, out = sys.argv[1:]
st = os.stat(p)
with open(p, "rb") as f:
    digest = hashlib.sha256(f.read()).hexdigest()
with open(out, "w") as f:
    json.dump({"sha256": digest, "mtime_ns": st.st_mtime_ns}, f)
PY
}
assert_snapshot() {
    python3 - "$1" "$2" <<'PY'
import hashlib, json, os, sys
p, saved = sys.argv[1:]
expected = json.load(open(saved))
st = os.stat(p)
with open(p, "rb") as f:
    actual = {"sha256": hashlib.sha256(f.read()).hexdigest(), "mtime_ns": st.st_mtime_ns}
assert actual == expected, (p, expected, actual)
PY
}
write_readers() {
    cat > "$RUN_ROOT/read_value.escript" <<'ESCRIPT'
#!/usr/bin/env escript
main([Ebin, ModuleText, ExpectedText, ChoiceText]) ->
    Module = list_to_atom(ModuleText),
    Expected = list_to_integer(ExpectedText),
    Choice = list_to_integer(ChoiceText),
    true = code:add_patha(Ebin),
    {module, Module} = code:load_file(Module),
    Expected = apply(Module, value, []),
    Choice = apply(Module, choice, []),
    io:format("module=~p value=~p choice=~p~n", [Module, Expected, Choice]).
ESCRIPT
    cat > "$RUN_ROOT/runtime_verify.escript" <<'ESCRIPT'
#!/usr/bin/env escript
main([Proof, Checkout, CandidateEbin, ExpectedSha, RunRoot]) ->
    {ok, Bytes} = file:read_file(Proof),
    Loaded = binary_to_term(Bytes, [safe]),
    Modules = [rebar3_lfe, r3lfe_prv_compile, r3lfe_dependency_scanner,
               r3lfe_compiler_mod, r3lfe_compile_worker, r3lfe_incremental],
    lists:foreach(fun(M) -> verify(M, Loaded, Checkout, CandidateEbin, RunRoot) end, Modules),
    io:format("plugin_source_sha=~ts loaded_modules=~p md5=matched~n", [ExpectedSha, Modules]).
verify(Module, Loaded, Checkout, CandidateEbin, RunRoot) ->
    {Module, LoadedPath, LoadedMd5} = lists:keyfind(Module, 1, Loaded),
    CheckoutBeam = filename:join([Checkout, "ebin", atom_to_list(Module) ++ ".beam"]),
    CandidateBeam = filename:join(CandidateEbin, atom_to_list(Module) ++ ".beam"),
    {ok, {Module, CheckoutMd5}} = beam_lib:md5(CheckoutBeam),
    {ok, {Module, CandidateMd5}} = beam_lib:md5(CandidateBeam),
    true = (LoadedMd5 =:= CheckoutMd5),
    true = (LoadedMd5 =:= CandidateMd5),
    true = (filename:absname(LoadedPath) =:= filename:absname(CheckoutBeam)),
    true = within(LoadedPath, RunRoot),
    io:format("module=~p loaded=~ts md5=matched~n", [Module, LoadedPath]).
within(Path, Parent) ->
    AbsPath = filename:absname(Path),
    AbsParent = filename:absname(Parent),
    lists:prefix(AbsParent ++ "/", AbsPath).
ESCRIPT
}
assert_candidate_runtime() {
    local dir="$1" label="$2" proof="$1/$2-runtime-proof.term"
    local expression gitdir checkout matches=0
    expression="(: file write_file \"$proof\" (: erlang term_to_binary (list (tuple 'rebar3_lfe (: code which 'rebar3_lfe) (: rebar3_lfe module_info 'md5)) (tuple 'r3lfe_prv_compile (: code which 'r3lfe_prv_compile) (: r3lfe_prv_compile module_info 'md5)) (tuple 'r3lfe_dependency_scanner (: code which 'r3lfe_dependency_scanner) (: r3lfe_dependency_scanner module_info 'md5)) (tuple 'r3lfe_compiler_mod (: code which 'r3lfe_compiler_mod) (: r3lfe_compiler_mod module_info 'md5)) (tuple 'r3lfe_compile_worker (: code which 'r3lfe_compile_worker) (: r3lfe_compile_worker module_info 'md5)) (tuple 'r3lfe_incremental (: code which 'r3lfe_incremental) (: r3lfe_incremental module_info 'md5)))))"
    run_rebar "$dir" "$label-runtime-attribution" lfe eval "$expression"
    [ -f "$proof" ] || fail "$label runtime proof term missing"
    while IFS= read -r -d '' gitdir; do
        checkout="$(dirname "$gitdir")"
        if [ "$(basename "$checkout")" = rebar3_lfe ]; then matches=$((matches + 1)); fi
    done < <(find "$dir/_build" \( -type d -o -type f \) -name .git -print0)
    [ "$matches" -eq 1 ] || fail "$label expected one candidate plugin checkout, found $matches"
    [ "$(git -C "$checkout" rev-parse HEAD^{commit})" = "$SOURCE_SHA" ] || fail "$label plugin checkout ref mismatch"
    [ -z "$(git -C "$checkout" status --porcelain=v1 --untracked-files=all)" ] || fail "$label plugin checkout dirty"
    write_readers
    run_escript "$RUN_ROOT" "$label-runtime-attribution-proof" \
        "$RUN_ROOT/runtime_verify.escript" "$proof" "$checkout" "$PLUGIN_EBIN" "$SOURCE_SHA" "$RUN_ROOT"
}
check_value() {
    local dir="$1" app="$2" module="$3" expected="$4" choice="$5" label="$6"
    local ebin="$dir/_build/default/lib/$app/ebin"
    [ -f "$ebin/$module.beam" ] || fail "$label output BEAM missing"
    write_readers
    run_escript "$dir" "$label-runtime-value" "$RUN_ROOT/read_value.escript" "$ebin" "$module" "$expected" "$choice"
    grep -Fq "value=$expected choice=$choice" "$LOG" || fail "$label runtime value mismatch"
}
assert_moduleless_marker() {
    local dir="$1" app="$2" local_source="$3" marker proof
    proof="$dir/moduleless-marker.term"
    local expression ebin="$dir/_build/default/lib/$app/ebin"
    local marker_dir="$dir/_build/default/lib/$app/.rebar3/r3lfe"
    [ -d "$marker_dir" ] || fail "moduleless marker directory missing"
    [ -z "$(find "$ebin" -maxdepth 1 -type f -name 'local.beam' -print -quit)" ] || fail "moduleless header produced a guessed beam"
    expression="(: file write_file \"$proof\" (: erlang term_to_binary (: r3lfe_incremental marker_path \"$dir/_build/default/lib/$app\" \"$local_source\")))"
    run_rebar "$dir" moduleless-marker-path lfe eval "$expression"
    cat > "$RUN_ROOT/read_marker.escript" <<'ESCRIPT'
#!/usr/bin/env escript
main([Proof]) ->
    {ok, Bytes} = file:read_file(Proof),
    io:format("~ts~n", [binary_to_term(Bytes, [safe])]).
ESCRIPT
    run_escript "$RUN_ROOT" moduleless-marker-proof "$RUN_ROOT/read_marker.escript" "$proof"
    marker="$(grep '/.*\.r3lfe-complete$' "$LOG" | head -n 1)"
    [ -f "$marker" ] && [ ! -s "$marker" ] || fail "moduleless header did not leave its exact empty marker"
    echo "MODULELESS $local_source output_beam=absent marker=$marker"
}
run_compile_success() {
    local dir="$1" app="$2" module="$3" label="$4" expected="$5" choice="$6" min_workers="$7"
    run_rebar "$dir" "$label" compile
    COMPILE_LOG="$LOG"
    report_workers "$label" "$COMPILE_LOG"
    local count
    count="$(worker_count "$COMPILE_LOG")"
    if [ "$min_workers" -eq 0 ]; then
        [ "$count" -eq 0 ] || fail "$label selected $count app workers, expected no-op"
    else
        [ "$count" -gt 0 ] || fail "$label selected no app workers"
    fi
    check_value "$dir" "$app" "$module" "$expected" "$choice" "$label"
    assert_snapshot "$dir/src/$MAIN_RELATIVE" "$dir/main.snapshot"
    if [ -f "$dir/unrelated-source.snapshot" ]; then
        assert_snapshot "$dir/src/unrelated.lfe" "$dir/unrelated-source.snapshot"
    fi
    if [ -f "$dir/unrelated-beam.snapshot" ]; then
        assert_snapshot "$dir/_build/default/lib/$app/ebin/unrelated.beam" "$dir/unrelated-beam.snapshot"
    fi
}
exercise_early() {
    local dir="$1" app="$2" module="$3" mode="$4" relative="$5"
    local main="$dir/src/$relative" basedir leaf
    basedir="$(dirname "$main")"; leaf="$basedir/leaf.lfe"
    source_population "$dir" "$mode"
    run_escript "$dir" "$mode-early-config-pin" "$SCRIPT_DIR/template_config.escript" \
        assert-pin "$dir/rebar.config" "$PLUGIN_URL" "$SOURCE_SHA"
    capture_snapshot "$main" "$dir/main.snapshot"
    run_compile_success "$dir" "$app" "$module" "$mode-early-cold" 42 3 1
    local cold_log="$COMPILE_LOG" source_log="$RUN_ROOT/logs/$mode-early-cold-required-sources.txt"
    worker_lines "$cold_log" > "$source_log"
    grep -Fq "Compiling src/$relative" "$source_log" || fail "$mode early cold population omitted importer"
    grep -Fq "Compiling src/unrelated.lfe" "$source_log" || fail "$mode early cold population omitted unrelated flat module"
    if [ "$mode" = flat ]; then
        if grep -Fq 'Compiling src/nested/' "$source_log"; then fail "flat early gate selected nested sources"; fi
    else
        grep -Fq 'Compiling src/nested/' "$source_log" || fail "mixed early gate omitted nested importer"
    fi
    assert_candidate_runtime "$dir" "$mode-early-cold"
    assert_moduleless_marker "$dir" "$app" "$basedir/local.lfe"
    capture_snapshot "$dir/src/unrelated.lfe" "$dir/unrelated-source.snapshot"
    capture_snapshot "$dir/_build/default/lib/$app/ebin/unrelated.beam" "$dir/unrelated-beam.snapshot"

    run_compile_success "$dir" "$app" "$module" "$mode-early-noop" 42 3 0
    cat > "$leaf" <<'LEAF'
(defmacro answer () 50)
LEAF
    set_input_stamp "$leaf" 2000000000
    run_compile_success "$dir" "$app" "$module" "$mode-early-leaf-edit" 52 3 1
    run_compile_success "$dir" "$app" "$module" "$mode-early-post-edit-noop" 52 3 0
}
exercise_matrix() {
    local dir="$1" app="$2" module="$3" mode="$4" relative="$5"
    local main="$dir/src/$relative" basedir leaf root extra choose alt ebin count
    basedir="$(dirname "$main")"; leaf="$basedir/leaf.lfe"; root="$basedir/root.lfe"
    extra="$basedir/extra.lfe"; choose="$basedir/choose.lfe"; alt="$dir/include/choose.lfe"
    ebin="$dir/_build/default/lib/$app/ebin"
    source_population "$dir" "$mode"
    run_escript "$dir" "$mode-config-pin" "$SCRIPT_DIR/template_config.escript" \
        assert-pin "$dir/rebar.config" "$PLUGIN_URL" "$SOURCE_SHA"
    capture_snapshot "$main" "$dir/main.snapshot"
    run_compile_success "$dir" "$app" "$module" "$mode-cold" 42 3 1
    local cold_log="$COMPILE_LOG" source_log="$RUN_ROOT/logs/$mode-cold-required-sources.txt"
    worker_lines "$cold_log" > "$source_log"
    grep -Fq "Compiling src/$relative" "$source_log" || fail "$mode cold worker population omitted importer"
    grep -Fq "Compiling src/unrelated.lfe" "$source_log" || fail "$mode cold population omitted flat unrelated module"
    if [ "$mode" = flat ]; then
        if grep -Fq 'Compiling src/nested/' "$source_log"; then fail "flat cold gate selected nested sources"; fi
    else
        grep -Fq 'Compiling src/nested/' "$source_log" || fail "mixed cold gate omitted nested importer"
    fi
    assert_candidate_runtime "$dir" "$mode-cold"
    assert_moduleless_marker "$dir" "$app" "$basedir/local.lfe"
    capture_snapshot "$dir/src/unrelated.lfe" "$dir/unrelated-source.snapshot"
    capture_snapshot "$ebin/unrelated.beam" "$dir/unrelated-beam.snapshot"

    run_compile_success "$dir" "$app" "$module" "$mode-noop" 42 3 0

    cat > "$root" <<'ROOT'
(include-file "leaf.lfe")
(defmacro root-bonus () 3)
ROOT
    set_input_stamp "$root" 2000000000
    run_compile_success "$dir" "$app" "$module" "$mode-direct-header" 45 3 1
    run_compile_success "$dir" "$app" "$module" "$mode-direct-noop" 45 3 0

    cat > "$leaf" <<'LEAF'
(defmacro answer () 50)
LEAF
    set_input_stamp "$leaf" 2000000001
    run_compile_success "$dir" "$app" "$module" "$mode-transitive-leaf" 55 3 1
    run_compile_success "$dir" "$app" "$module" "$mode-transitive-noop" 55 3 0

    cat > "$extra" <<'EXTRA'
(defmacro extra-bonus () 7)
EXTRA
    cat > "$root" <<'ROOT'
(include-file "leaf.lfe")
(include-file "extra.lfe")
(defmacro root-bonus () (extra-bonus))
ROOT
    set_input_stamp "$root" 2000000002
    run_compile_success "$dir" "$app" "$module" "$mode-added-transitive" 59 3 1
    run_compile_success "$dir" "$app" "$module" "$mode-added-noop" 59 3 0

    rm "$extra"
    run_reject "$dir" "$mode-missing-header-first" compile
    [ "$(worker_count "$LOG")" -gt 0 ] || fail "$mode missing-header attempt did not reach LFE worker"
    grep -Fq 'no_include,file,"extra.lfe"' "$LOG" || fail "$mode first missing-header rejection lacked the compiler diagnostic"
    run_reject "$dir" "$mode-missing-header-repeat" compile
    [ "$(worker_count "$LOG")" -gt 0 ] || fail "$mode missing-header retry did not reach LFE worker"
    grep -Fq 'no_include,file,"extra.lfe"' "$LOG" || fail "$mode repeated missing-header rejection lacked the compiler diagnostic"

    cat > "$root" <<'ROOT'
(include-file "leaf.lfe")
(include-file "extra.lfe")
(defmacro root-bonus () (extra-bonus))
ROOT
    cat > "$extra" <<'EXTRA'
(defmacro extra-bonus () 7)
EXTRA
    set_input_stamp "$root" 2000000003
    run_compile_success "$dir" "$app" "$module" "$mode-header-recovered" 59 3 1
    run_compile_success "$dir" "$app" "$module" "$mode-header-recovered-noop" 59 3 0

    # The source-directory choice is newer; deleting it must select the older
    # effective include-root alternative by identity, even when that alternative
    # predates the existing output beam.
    set_input_stamp "$alt" 946684800
    rm "$choose"
    run_compile_success "$dir" "$app" "$module" "$mode-search-fallback" 59 9 1
    run_compile_success "$dir" "$app" "$module" "$mode-search-fallback-noop" 59 9 0

    rm "$ebin/$module.beam"
    run_compile_success "$dir" "$app" "$module" "$mode-missing-output" 59 9 1
    run_compile_success "$dir" "$app" "$module" "$mode-missing-output-noop" 59 9 0
}

exercise_syntax() {
    local dir="$1" app="$2" module="$3" main
    main="$dir/src/main.lfe"
    # Isolate include-lib's path-first search to the configured include root.
    rm "$dir/src/root.lfe"
    mkdir -p "$dir/include"
    cat > "$dir/include/inert.lfe" <<'INERT'
(defmacro should-not-load () 999)
INERT
    cat > "$dir/include/root.lfe" <<'ROOT'
(defmacro root-bonus () 0)
ROOT
    cat > "$main" <<'LFE'
;; (include-file "inert.lfe")
(defmodule syntax_probe (export (value 0) (choice 0))
  (include-file "inert.lfe"))
(progn (include-file "leaf.lfe") ; whitespace/comment boundary
       (include-file "local.lfe" ))
(progn (include-lib "root.lfe" )
       (include-lib "lfe/include/clj.lfe"))
(include-file "choose.lfe")
(defun value () (+ (answer) (local-bonus) (root-bonus)))
(defun choice () (selected-choice))
(defun quoted-data () '(include-file "inert.lfe"))
(defun backquoted-data () `(include-file "inert.lfe"))
(defun string-data () "(include-file \"inert.lfe\")")
LFE
    cp "$main" "$dir/main.original"
    source_population "$dir" flat
    capture_snapshot "$main" "$dir/main.snapshot"
    run_compile_success "$dir" "$app" "$module" syntax-flat-cold 42 3 1
    grep -Fq 'Compiling src/main.lfe' "$COMPILE_LOG" || fail "syntax cold compile omitted importer"
    assert_candidate_runtime "$dir" syntax-flat-cold
    capture_snapshot "$dir/_build/default/lib/$app/ebin/$module.beam" "$dir/syntax-beam.snapshot"
    run_compile_success "$dir" "$app" "$module" syntax-flat-noop 42 3 0

    cat > "$dir/include/inert.lfe" <<'INERT'
(defmacro should-not-load () 1000)
INERT
    set_input_stamp "$dir/include/inert.lfe" 2000000004
    run_compile_success "$dir" "$app" "$module" syntax-inert-edit 42 3 0
    assert_snapshot "$dir/_build/default/lib/$app/ebin/$module.beam" "$dir/syntax-beam.snapshot"

    cat > "$dir/include/root.lfe" <<'ROOT'
(defmacro root-bonus () 10)
ROOT
    set_input_stamp "$dir/include/root.lfe" 2000000005
    run_compile_success "$dir" "$app" "$module" syntax-includelib-root-edit 52 3 1
    run_compile_success "$dir" "$app" "$module" syntax-includelib-post-edit-noop 52 3 0
}

EARLY_FLAT="$RUN_ROOT/consumers/early-flat-é"
write_project "$EARLY_FLAT" early_flat_e2e main.lfe flat_probe
MAIN_RELATIVE=main.lfe
exercise_early "$EARLY_FLAT" early_flat_e2e flat_probe flat main.lfe
EARLY_MIXED="$RUN_ROOT/consumers/early-mixed"
write_project "$EARLY_MIXED" early_mixed_e2e nested/main.lfe nested_probe
MAIN_RELATIVE=nested/main.lfe
exercise_early "$EARLY_MIXED" early_mixed_e2e nested_probe mixed nested/main.lfe

SYNTAX_FLAT="$RUN_ROOT/consumers/syntax-flat-é"
write_project "$SYNTAX_FLAT" syntax_flat_e2e main.lfe syntax_probe
MAIN_RELATIVE=main.lfe
exercise_syntax "$SYNTAX_FLAT" syntax_flat_e2e syntax_probe

MATRIX_FLAT="$RUN_ROOT/consumers/matrix-flat-λ"
write_project "$MATRIX_FLAT" matrix_flat_e2e main.lfe flat_probe
MAIN_RELATIVE=main.lfe
exercise_matrix "$MATRIX_FLAT" matrix_flat_e2e flat_probe flat main.lfe
MATRIX_MIXED="$RUN_ROOT/consumers/matrix-mixed"
write_project "$MATRIX_MIXED" matrix_mixed_e2e nested/main.lfe nested_probe
MAIN_RELATIVE=nested/main.lfe
exercise_matrix "$MATRIX_MIXED" matrix_mixed_e2e nested_probe mixed nested/main.lfe

printf 'PASS full flat and mixed header freshness matrix\nPIN %s\nROOT %s\n' "$SOURCE_SHA" "$RUN_ROOT"
