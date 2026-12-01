#!/usr/bin/env bash
# Real candidate-pinned first-file order and remote macro bootstrap proof.
set -euo pipefail
SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)"
SOURCE_DIR="$(cd "$SCRIPT_DIR/../.." && pwd -P)"
SOURCE_BRANCH="$(git -C "$SOURCE_DIR" branch --show-current)"
SOURCE_SHA="$(git -C "$SOURCE_DIR" rev-parse --verify HEAD^{commit})"
[ -z "$(git -C "$SOURCE_DIR" status --porcelain=v1 --untracked-files=all)" ] || { echo "candidate source is not clean" >&2; exit 1; }
: "${CI_PIN_HEX_CACHE_SEED:?set an ordinary third-party Hex cache seed}"
resolve_executable() {
    local path="$1"
    if [[ "$path" != */* ]]; then path="$(command -v "$path")"; fi
    [ -x "$path" ] || { echo "executable missing: $path" >&2; return 1; }
    printf '%s/%s\n' "$(cd "$(dirname "$path")" && pwd -P)" "$(basename "$path")"
}
REAL_REBAR3="$(resolve_executable "${REBAR3:-/opt/homebrew/bin/rebar3}")"
REAL_ESCRIPT="$(resolve_executable "${CI_PIN_REAL_ESCRIPT:-/opt/homebrew/bin/escript}")"
REAL_ERL="$(resolve_executable "${CI_PIN_REAL_ERL:-/opt/homebrew/bin/erl}")"
export PATH="$(dirname "$REAL_REBAR3"):$(dirname "$REAL_ESCRIPT"):$(dirname "$REAL_ERL"):/usr/bin:/bin"
TMP_PARENT="${TMPDIR:-/tmp}"; mkdir -p "$TMP_PARENT"; TMP_PARENT="$(cd "$TMP_PARENT" && pwd -P)"
RUN_ROOT="$(mktemp -d "$TMP_PARENT/rebar3-lfe-bootstrap-e2e.XXXXXXXX")"
RUN_ROOT="$(cd "$RUN_ROOT" && pwd -P)"; OWNER=codex-cc
printf 'owner=%s\npurpose=ci-pin-launch-v1\n' "$OWNER" > "$RUN_ROOT/OWNER"
mkdir -p "$RUN_ROOT/home" "$RUN_ROOT/tmp" "$RUN_ROOT/global-config" "$RUN_ROOT/cache/hex" "$RUN_ROOT/logs" "$RUN_ROOT/candidate"
: > "$RUN_ROOT/source-stage.tsv"
LAUNCHER="$SCRIPT_DIR/ci_pin_launch.sh"; MANIFEST="$RUN_ROOT/source-stage.tsv"
[ "$(shasum -a 256 "$LAUNCHER" | awk '{print $1}')" = 067eef072fca4237d0d7bc422b545a21f53292e6496ca0a639752a1ad0a9021a ]
SEED="$(cd "$CI_PIN_HEX_CACHE_SEED" && pwd -P)"; [ -d "$SEED/hex" ] && SEED="$SEED/hex"
cp -RL "$SEED/." "$RUN_ROOT/cache/hex/"
find "$RUN_ROOT/cache/hex" -type f \( -name 'rebar3_lfe-*.tar' -o -name 'rebar3_lfe-*.etag' \) -delete
export CI_PIN_STREAM_OUTPUT=1
ATTEMPT=0
new_log() { ATTEMPT=$((ATTEMPT + 1)); LOG="$(mktemp "$RUN_ROOT/logs/$(printf '%03d' "$ATTEMPT")-$1.XXXXXXXX")"; }
fail() { echo "FAIL $* root=$RUN_ROOT log=${LOG:-none}" >&2; exit 1; }
run_rebar() {
    local cwd="$1" label="$2" status=0; shift 2
    case "$cwd" in "$RUN_ROOT"|"$RUN_ROOT"/*) ;; *) fail "cwd escaped owned root" ;; esac
    [ -d "$cwd" ] && [ "$(cd "$cwd" && pwd -P)" = "$cwd" ] || fail "cwd is not physical"
    [ "$(git -C "$SOURCE_DIR" branch --show-current)" = "$SOURCE_BRANCH" ] || fail "source branch changed"
    [ "$(git -C "$SOURCE_DIR" rev-parse HEAD^{commit})" = "$SOURCE_SHA" ] || fail "source pin changed"
    [ -z "$(git -C "$SOURCE_DIR" status --porcelain=v1 --untracked-files=all)" ] || fail "source became dirty"
    new_log "$label"
    /bin/bash "$LAUNCHER" "$RUN_ROOT" "$OWNER" "$SOURCE_DIR" "$SOURCE_BRANCH" "$SOURCE_SHA" "$MANIFEST" "$cwd" "$label" -- "$REAL_REBAR3" "$@" > "$LOG" 2>&1 || status=$?
    echo "exit=$status" >> "$LOG"; [ "$status" -eq 0 ] || { cat "$LOG" >&2; fail "$label failed"; }
    echo "PASS $label log=$LOG"
}
run_escript() {
    local cwd="$1" label="$2" status=0; shift 2; new_log "$label"
    /bin/bash "$LAUNCHER" "$RUN_ROOT" "$OWNER" "$SOURCE_DIR" "$SOURCE_BRANCH" "$SOURCE_SHA" "$MANIFEST" "$cwd" "$label" -- "$REAL_ESCRIPT" "$@" > "$LOG" 2>&1 || status=$?
    echo "exit=$status" >> "$LOG"; [ "$status" -eq 0 ] || { cat "$LOG" >&2; fail "$label escript failed"; }
}

git clone --bare --no-hardlinks "$SOURCE_DIR" "$RUN_ROOT/candidate/rebar3-lfe.git" > "$RUN_ROOT/logs/git-copy.log" 2>&1
git clone --no-hardlinks "$RUN_ROOT/candidate/rebar3-lfe.git" "$RUN_ROOT/candidate-build" >> "$RUN_ROOT/logs/git-copy.log" 2>&1
git -C "$RUN_ROOT/candidate-build" checkout --detach "$SOURCE_SHA" >> "$RUN_ROOT/logs/git-copy.log" 2>&1
mkdir -p "$RUN_ROOT/candidate-build/include" "$RUN_ROOT/candidate-build/priv"
[ -z "$(git -C "$RUN_ROOT/candidate-build" status --porcelain=v1 --untracked-files=all)" ] || fail "candidate clone is dirty"
run_rebar "$RUN_ROOT/candidate-build" producer-build compile
PLUGIN_EBIN="$RUN_ROOT/candidate-build/_build/default/lib/rebar3_lfe/ebin"
[ -f "$PLUGIN_EBIN/r3lfe_incremental.beam" ] || fail "candidate helper beam missing"
run_escript "$RUN_ROOT" candidate-file-url "$SCRIPT_DIR/template_config.escript" file-url "$RUN_ROOT/candidate/rebar3-lfe.git"
PLUGIN_URL="$(grep '^file:' "$LOG" | tail -n 1)"; [ -n "$PLUGIN_URL" ] || fail "candidate URL missing"

write_project() {
    local dir="$1" app="$2" rel="$3"
    mkdir -p "$dir/src" "$dir/include" "$dir/priv" "$(dirname "$dir/src/$rel")"
    cat > "$dir/rebar.config" <<REBAR
{plugins, [{rebar3_lfe, {git, "$PLUGIN_URL", {ref, "$SOURCE_SHA"}}}]}.
{deps, [{lfe, "2.2.2"}]}.
{provider_hooks, [{pre, [{compile, {lfe, compile}}]}]}.
{lfe_first_files, ["z_provider.lfe", "$rel"]}.
REBAR
    cat > "$dir/src/$app.app.src" <<APPSRC
{application, $app, [{vsn, "0.1.0"}, {applications, [kernel, stdlib, lfe]}]}.
APPSRC
    cat > "$dir/src/$rel" <<'CONSUMER'
(defmodule a_consumer (export (value 0)))
(defun value () (z_provider:literal))
CONSUMER
    cat > "$dir/src/z_provider.lfe" <<'PROVIDER'
(defmodule z_provider (export-macro literal))
(defmacro literal () 901)
PROVIDER
}
cat > "$RUN_ROOT/read_value.escript" <<'ESCRIPT'
#!/usr/bin/env escript
main([Ebin]) ->
    true = code:add_patha(Ebin),
    {module, a_consumer} = code:load_file(a_consumer),
    901 = a_consumer:value(),
    io:format("module=a_consumer value=901~n").
ESCRIPT
cat > "$RUN_ROOT/discover_sources.escript" <<'ESCRIPT'
#!/usr/bin/env escript
main([Ebin, SourceDir]) ->
    true = code:add_patha(Ebin),
    Files = r3lfe_package:discover_files(SourceDir),
    lists:foreach(fun(File) -> io:format("DISCOVERED ~ts~n", [File]) end, Files).
ESCRIPT
cat > "$RUN_ROOT/verify_runtime.escript" <<'ESCRIPT'
#!/usr/bin/env escript
main([Proof, Checkout, ProducerEbin, ExpectedSha, RunRoot]) ->
    {ok, Bytes} = file:read_file(Proof),
    Loaded = binary_to_term(Bytes, [safe]),
    Modules = [rebar3_lfe, r3lfe_config, r3lfe_prv_compile,
               r3lfe_dependency_scanner, r3lfe_compiler_mod,
               r3lfe_compile_worker, r3lfe_incremental, r3lfe_package],
    lists:foreach(fun(M) -> verify(M, Loaded, Checkout, ProducerEbin, RunRoot) end, Modules),
    io:format("plugin_source_sha=~ts loaded_modules=~p md5=matched~n", [ExpectedSha, Modules]).
verify(Module, Loaded, Checkout, ProducerEbin, RunRoot) ->
    {Module, LoadedPath, LoadedMd5} = lists:keyfind(Module, 1, Loaded),
    CheckoutBeam = filename:join([Checkout, "ebin", atom_to_list(Module) ++ ".beam"]),
    ProducerBeam = filename:join(ProducerEbin, atom_to_list(Module) ++ ".beam"),
    {ok, {Module, CheckoutMd5}} = beam_lib:md5(CheckoutBeam),
    {ok, {Module, ProducerMd5}} = beam_lib:md5(ProducerBeam),
    true = (LoadedMd5 =:= CheckoutMd5),
    true = (LoadedMd5 =:= ProducerMd5),
    true = (filename:absname(LoadedPath) =:= filename:absname(CheckoutBeam)),
    true = within(LoadedPath, RunRoot),
    io:format("module=~p loaded=~ts md5=matched~n", [Module, LoadedPath]).
within(Path, Parent) ->
    AbsPath = filename:absname(Path),
    AbsParent = filename:absname(Parent),
    lists:prefix(AbsParent ++ "/", AbsPath).
ESCRIPT
worker_lines() { grep -E 'Compiling src/.*\.lfe' "$1" || true; }
worker_count() { worker_lines "$1" | wc -l | tr -d ' '; }
assert_candidate_runtime() {
    local dir="$1" label="$2" proof="$1/$2-runtime-proof.term" gitdir checkout matches=0 module
    local expression="(: file write_file \"$proof\" (: erlang term_to_binary (list"
    for module in rebar3_lfe r3lfe_config r3lfe_prv_compile r3lfe_dependency_scanner \
                  r3lfe_compiler_mod r3lfe_compile_worker r3lfe_incremental r3lfe_package; do
        expression="$expression (tuple '$module (: code which '$module) (: $module module_info 'md5))"
    done
    expression="$expression)))"
    run_rebar "$dir" "$label-runtime-attribution" lfe eval "$expression"
    [ -f "$proof" ] || fail "$label runtime proof term missing"
    while IFS= read -r -d '' gitdir; do
        checkout="$(dirname "$gitdir")"
        if [ "$(basename "$checkout")" = rebar3_lfe ]; then matches=$((matches + 1)); fi
    done < <(find "$dir/_build" \( -type d -o -type f \) -name .git -print0)
    [ "$matches" -eq 1 ] || fail "$label expected one local plugin checkout, found $matches"
    [ "$(git -C "$checkout" rev-parse HEAD^{commit})" = "$SOURCE_SHA" ] || fail "$label plugin checkout pin mismatch"
    [ -z "$(git -C "$checkout" status --porcelain=v1 --untracked-files=all)" ] || fail "$label plugin checkout is dirty"
    new_log "$label-loaded-module-proof"
    /bin/bash "$LAUNCHER" "$RUN_ROOT" "$OWNER" "$SOURCE_DIR" "$SOURCE_BRANCH" \
        "$SOURCE_SHA" "$MANIFEST" "$RUN_ROOT" "$label-loaded-module-proof" -- \
        "$REAL_ESCRIPT" "$RUN_ROOT/verify_runtime.escript" "$proof" "$checkout" \
        "$PLUGIN_EBIN" "$SOURCE_SHA" "$RUN_ROOT" > "$LOG" 2>&1 || fail "$label loaded-module proof failed"
    grep -Fq "plugin_source_sha=$SOURCE_SHA" "$LOG" || fail "$label runtime pin proof missing"
    echo "RUNTIME-ATTRIBUTION $label checkout=$checkout log=$LOG"
}
run_case() {
    local dir="$1" app="$2" label="$3" relative="$4" expected="$5" cold_log count provider_line consumer_line
    run_escript "$dir" "$label-discovery" "$RUN_ROOT/discover_sources.escript" \
        "$PLUGIN_EBIN" "$dir/src"
    local discovery_log="$LOG" discovered_consumer discovered_provider
    discovered_consumer="$(grep -n -F "$dir/src/$relative" "$discovery_log" | cut -d: -f1 | head -n 1)"
    discovered_provider="$(grep -n -F "$dir/src/z_provider.lfe" "$discovery_log" | cut -d: -f1 | head -n 1)"
    [ -n "$discovered_consumer" ] && [ -n "$discovered_provider" ] || fail "$label discovery omitted a source"
    [ "$discovered_consumer" -lt "$discovered_provider" ] || fail "$label fixture is not reverse-discovery"
    echo "DISCOVERY $label consumer-before-provider log=$discovery_log"
    run_rebar "$dir" "$label" compile; cold_log="$LOG"; count="$(worker_count "$cold_log")"
    if [ "$expected" = noop ]; then
        [ "$count" -eq 0 ] || fail "$label expected no workers, got $count"
    else
        [ "$count" -gt 0 ] || fail "$label selected no app workers"
        provider_line="$(grep -n -F 'Compiling src/z_provider.lfe' "$cold_log" | head -n 1 | cut -d: -f1)"
        consumer_line="$(grep -n -F "Compiling src/$relative" "$cold_log" | head -n 1 | cut -d: -f1)"
        [ -n "$provider_line" ] && [ -n "$consumer_line" ] || fail "$label omitted a source worker"
        [ "$provider_line" -lt "$consumer_line" ] || fail "$label compiled provider after consumer"
        worker_lines "$cold_log" > "$RUN_ROOT/logs/$label-workers.txt"
        echo "WORKERS $label count=$count order=$RUN_ROOT/logs/$label-workers.txt"
        assert_candidate_runtime "$dir" "$label"
    fi
    new_log "$label-runtime"
    /bin/bash "$LAUNCHER" "$RUN_ROOT" "$OWNER" "$SOURCE_DIR" "$SOURCE_BRANCH" "$SOURCE_SHA" "$MANIFEST" "$dir" "$label-runtime" -- "$REAL_ESCRIPT" "$RUN_ROOT/read_value.escript" "$dir/_build/default/lib/$app/ebin" > "$LOG" 2>&1 || fail "$label runtime failed"
    grep -Fq 'module=a_consumer value=901' "$LOG" || fail "$label macro runtime result mismatch"
    echo "RUNTIME $label value=901 log=$LOG"
}
for mode in flat mixed; do
    dir="$RUN_ROOT/$mode"
    if [ "$mode" = flat ]; then app=bootstrap_flat_e2e; rel=a_consumer.lfe;
    else app=bootstrap_mixed_e2e; rel=nested/a_consumer.lfe; fi
    write_project "$dir" "$app" "$rel"
    run_case "$dir" "$app" "$mode-cold" "$rel" cold
    run_case "$dir" "$app" "$mode-noop" "$rel" noop
done
printf 'PASS flat and mixed remote-macro bootstrap order/value/no-op\nPIN %s\nROOT %s\n' "$SOURCE_SHA" "$RUN_ROOT"
