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
REAL_REBAR3="$(resolve_executable "${CI_PIN_REAL_REBAR3:-/opt/homebrew/bin/rebar3}")"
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
    local dir="$1" app="$2" rel="$3" first_entry
    case "$rel" in */*) first_entry="src/$rel" ;; *) first_entry="$rel" ;; esac
    mkdir -p "$dir/src" "$dir/include" "$dir/priv" "$(dirname "$dir/src/$rel")"
    write_config "$dir" "{provider_hooks, [{pre, [{compile, {lfe, compile}}]}]}." "" "" \
        "{lfe_first_files, [\"z_provider.lfe\", \"$first_entry\"]}." ""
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
write_config() {
    local dir="$1" hooks="$2" src_dirs="$3" profiles="$4" first_files="$5" lfe_opts="$6"
    cat > "$dir/rebar.config" <<REBAR
{plugins, [{rebar3_lfe, {git, "$PLUGIN_URL", {ref, "$SOURCE_SHA"}}}]}.
{deps, [{lfe, "2.2.2"}]}.
$hooks
$src_dirs
$profiles
$first_files
$lfe_opts
REBAR
    run_escript "$dir" semantic-config-pin "$SCRIPT_DIR/template_config.escript" \
        assert-pin "$dir/rebar.config" "$PLUGIN_URL" "$SOURCE_SHA"
}
write_values_reader() {
    cat > "$RUN_ROOT/read_values.escript" <<'ESCRIPT'
#!/usr/bin/env escript
main([Ebin]) ->
    true = code:add_patha(Ebin),
    {module, a_consumer} = code:load_file(a_consumer),
    {module, Left} = code:load_file(list_to_atom("left.shared")),
    {module, Right} = code:load_file(list_to_atom("right.shared")),
    io:format("consumer=~p left=~p right=~p~n",
              [a_consumer:value(), apply(Left, value, []), apply(Right, value, [])]).
ESCRIPT
}
write_guard_macro_reader() {
    cat > "$RUN_ROOT/read_guard_macro.escript" <<'ESCRIPT'
#!/usr/bin/env escript
main([Ebin]) ->
    true = code:add_patha(Ebin),
    {module, a_consumer} = code:load_file(a_consumer),
    901 = a_consumer:value(),
    902 = a_consumer:proof(),
    io:format("module=a_consumer value=901 proof=902~n").
ESCRIPT
}
write_extra_scope_reader() {
    cat > "$RUN_ROOT/read_extra_scope.escript" <<'ESCRIPT'
#!/usr/bin/env escript
main([MainEbin, ExtraEbin]) ->
    true = code:add_patha(ExtraEbin),
    true = code:add_patha(MainEbin),
    {module, a_consumer} = code:load_file(a_consumer),
    {module, extra_support} = code:load_file(extra_support),
    901 = a_consumer:value(),
    77 = extra_support:value(),
    io:format("main_consumer=901 extra_support=77~n").
ESCRIPT
}
write_debug_reader() {
    cat > "$RUN_ROOT/check_debug_info.escript" <<'ESCRIPT'
#!/usr/bin/env escript
main([Beam, ModuleText, Wanted]) ->
    Module = list_to_atom(ModuleText),
    {ok, {Module, Chunks}} = beam_lib:chunks(Beam, [debug_info, compile_info]),
    {debug_info_v1, Backend, Opaque} = proplists:get_value(debug_info, Chunks),
    Abstract = Backend:debug_info(erlang_v1, Module, Opaque, []),
    {ok, {Module, [{compile_info, Info}]}} = beam_lib:chunks(Beam, [compile_info]),
    Options = proplists:get_value(options, Info),
    [Flag] = [Opt || Opt <- Options, Opt =:= debug_info orelse Opt =:= no_debug_info],
    case Wanted of
        "yes" -> debug_info = Flag, {ok, Forms} = Abstract, true = Forms =/= [];
        "no" -> no_debug_info = Flag, {error, missing} = Abstract
    end,
    io:format("module=~p debug_info=~p flag=~p~n",
              [Module, Abstract =/= {error, missing}, Flag]).
ESCRIPT
}
write_choice_reader() {
    cat > "$RUN_ROOT/read_choice.escript" <<'ESCRIPT'
#!/usr/bin/env escript
main([Ebin, ExpectedText]) ->
    Expected = list_to_integer(ExpectedText),
    true = code:add_patha(Ebin),
    {module, a_consumer} = code:load_file(a_consumer),
    Expected = a_consumer:choice(),
    io:format("module=a_consumer choice=~p~n", [Expected]).
ESCRIPT
}
unique_workers() {
    worker_lines "$1" | sed 's/^.*Compiling //' | LC_ALL=C sort -u
}
assert_population() {
    local log="$1"; shift
    local expected actual
    expected="$(printf '%s\n' "$@" | LC_ALL=C sort -u)"
    actual="$(unique_workers "$log")"
    [ "$actual" = "$expected" ] || fail "worker population mismatch expected=[$expected] actual=[$actual] log=$log"
    echo "POPULATION events=$(worker_count "$log") unique=$(printf '%s\n' "$actual" | wc -l | tr -d ' ') log=$log"
}
assert_order() {
    local log="$1" previous=0 relative line pattern; shift
    for relative in "$@"; do
        case "$relative" in
            src-extra/*) pattern="Compiling $relative" ;;
            *) pattern="Compiling src/$relative" ;;
        esac
        line="$(grep -n -F "$pattern" "$log" | head -n 1 | cut -d: -f1)"
        [ -n "$line" ] || fail "worker order omitted src/$relative log=$log"
        [ "$line" -gt "$previous" ] || fail "worker order did not follow configured sequence at src/$relative log=$log"
        previous="$line"
    done
}
cat > "$RUN_ROOT/read_value.escript" <<'ESCRIPT'
#!/usr/bin/env escript
main([Ebin, ExpectedText]) ->
    Expected = list_to_integer(ExpectedText),
    true = code:add_patha(Ebin),
    {module, a_consumer} = code:load_file(a_consumer),
    Expected = a_consumer:value(),
    io:format("module=a_consumer value=~p~n", [Expected]).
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
main([Proof, ProducerEbin, ExpectedSha, RunRoot]) ->
    {ok, Bytes} = file:read_file(Proof),
    Loaded = binary_to_term(Bytes, [safe]),
    Modules = [rebar3_lfe, r3lfe_compile_opts, r3lfe_config, r3lfe_prv_compile,
               r3lfe_dependency_scanner, r3lfe_compiler_mod,
               r3lfe_compile_worker, r3lfe_incremental, r3lfe_package],
    {rebar3_lfe, RebarPath, _} = lists:keyfind(rebar3_lfe, 1, Loaded),
    Checkout = filename:dirname(filename:dirname(RebarPath)),
    lists:foreach(fun(M) -> verify(M, Loaded, Checkout, ProducerEbin, RunRoot) end, Modules),
    io:format("plugin_source_sha=~ts plugin_checkout=~ts loaded_modules=~p md5=matched~n",
              [ExpectedSha, Checkout, Modules]).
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
worker_lines() { grep -E 'Compiling (src/|src-extra/|test-support/).*\.lfe' "$1" || true; }
worker_count() { worker_lines "$1" | wc -l | tr -d ' '; }
assert_candidate_runtime() {
    local dir="$1" label="$2" proof="$1/$2-runtime-proof.term" checkout module
    local expression="(: file write_file \"$proof\" (: erlang term_to_binary (list"
    for module in rebar3_lfe r3lfe_compile_opts r3lfe_config r3lfe_prv_compile r3lfe_dependency_scanner \
                  r3lfe_compiler_mod r3lfe_compile_worker r3lfe_incremental r3lfe_package; do
        expression="$expression (tuple '$module (: code which '$module) (: $module module_info 'md5))"
    done
    expression="$expression)))"
    shift 2
    run_rebar "$dir" "$label-runtime-attribution" "$@" lfe eval "$expression"
    [ -f "$proof" ] || fail "$label runtime proof term missing"
    new_log "$label-loaded-module-proof"
    /bin/bash "$LAUNCHER" "$RUN_ROOT" "$OWNER" "$SOURCE_DIR" "$SOURCE_BRANCH" \
        "$SOURCE_SHA" "$MANIFEST" "$RUN_ROOT" "$label-loaded-module-proof" -- \
        "$REAL_ESCRIPT" "$RUN_ROOT/verify_runtime.escript" "$proof" \
        "$PLUGIN_EBIN" "$SOURCE_SHA" "$RUN_ROOT" > "$LOG" 2>&1 || fail "$label loaded-module proof failed"
    checkout="$(grep '^plugin_source_sha=' "$LOG" | sed 's/.*plugin_checkout=//' | awk '{print $1}')"
    [ -n "$checkout" ] || fail "$label runtime proof omitted its loaded checkout"
    case "$checkout" in "$dir/_build/"*) ;; *) fail "$label loaded checkout escaped consumer _build" ;; esac
    [ "$(git -C "$checkout" rev-parse HEAD^{commit})" = "$SOURCE_SHA" ] || fail "$label plugin checkout pin mismatch"
    [ -z "$(git -C "$checkout" status --porcelain=v1 --untracked-files=all)" ] || fail "$label plugin checkout is dirty"
    grep -Fq "plugin_source_sha=$SOURCE_SHA" "$LOG" || fail "$label runtime pin proof missing"
    echo "RUNTIME-ATTRIBUTION $label checkout=$checkout log=$LOG"
}
find_app_ebin() {
    local dir="$1" app="$2" beam
    beam="$(find "$dir/_build" -type f -path "*/lib/$app/ebin/a_consumer.beam" -print -quit)"
    [ -n "$beam" ] || fail "no a_consumer beam for $app under $dir/_build"
    dirname "$beam"
}
run_value() {
    local dir="$1" app="$2" label="$3" expected="$4" ebin
    ebin="$(find_app_ebin "$dir" "$app")"
    run_value_ebin "$dir" "$label" "$expected" "$ebin"
}
run_value_ebin() {
    local dir="$1" label="$2" expected="$3" ebin="$4"
    run_escript "$dir" "$label-runtime-value" "$RUN_ROOT/read_value.escript" "$ebin" "$expected"
    grep -Fq "module=a_consumer value=$expected" "$LOG" || fail "$label runtime value mismatch"
    echo "RUNTIME $label value=$expected log=$LOG"
}
run_reject() {
    local dir="$1" label="$2" diagnostic="$3" status=0
    shift 3
    new_log "$label"
    /bin/bash "$LAUNCHER" "$RUN_ROOT" "$OWNER" "$SOURCE_DIR" "$SOURCE_BRANCH" \
        "$SOURCE_SHA" "$MANIFEST" "$dir" "$label" -- "$REAL_REBAR3" "$@" > "$LOG" 2>&1 || status=$?
    echo "exit=$status" >> "$LOG"
    [ "$status" -ne 0 ] || fail "$label unexpectedly succeeded"
    grep -Fq "$diagnostic" "$LOG" || fail "$label diagnostic missing: $diagnostic"
    [ "$(worker_count "$LOG")" -eq 0 ] || fail "$label started an LFE worker before rejection"
    echo "EXPECTED-REJECT $label diagnostic=$diagnostic log=$LOG"
}
run_expected_first_worker_reject() {
    local dir="$1" label="$2" diagnostic="$3" consumer_path="$4" status=0 first_worker beams
    shift 4
    new_log "$label"
    /bin/bash "$LAUNCHER" "$RUN_ROOT" "$OWNER" "$SOURCE_DIR" "$SOURCE_BRANCH" \
        "$SOURCE_SHA" "$MANIFEST" "$dir" "$label" -- "$REAL_REBAR3" "$@" > "$LOG" 2>&1 || status=$?
    echo "exit=$status" >> "$LOG"
    [ "$status" -ne 0 ] || fail "$label unexpectedly succeeded"
    grep -Fq "$diagnostic" "$LOG" || fail "$label diagnostic missing: $diagnostic"
    grep -Fq "$consumer_path" "$LOG" || fail "$label diagnostic omitted consumer path: $consumer_path"
    first_worker="$(worker_lines "$LOG" | head -n 1)"
    case "$first_worker" in
        *"Compiling src/a_consumer.lfe"*) ;;
        *) fail "$label first worker was not the consumer: $first_worker" ;;
    esac
    if grep -Fq 'Compiling src/z_provider.lfe' "$LOG"; then
        fail "$label compiled provider after its expected first-worker failure"
    fi
    beams="$(find "$dir/_build" -type f \( -name a_consumer.beam -o -name z_provider.beam \) -print -quit 2>/dev/null || true)"
    [ -z "$beams" ] || fail "$label unexpectedly published a consumer/provider BEAM: $beams"
    echo "EXPECTED-FIRST-WORKER-REJECT $label diagnostic=$diagnostic log=$LOG"
}
assert_candidate_checkout_static() {
    local dir="$1" label="$2" checkout actual_sha status
    checkout="$(find "$dir/_build" -type d -path '*/plugins/rebar3_lfe' -print -quit 2>/dev/null || true)"
    [ -n "$checkout" ] || fail "$label did not produce a plugin checkout under its private _build"
    actual_sha="$(git -C "$checkout" rev-parse --verify HEAD^{commit})" || \
        fail "$label plugin checkout is not a Git worktree: $checkout"
    [ "$actual_sha" = "$SOURCE_SHA" ] || \
        fail "$label plugin checkout pin mismatch expected=$SOURCE_SHA actual=$actual_sha"
    status="$(git -C "$checkout" status --porcelain=v1 --untracked-files=all)"
    [ -z "$status" ] || fail "$label plugin checkout is dirty: $checkout"
    echo "STATIC-PLUGIN-ATTRIBUTION $label checkout=$checkout source_sha=$actual_sha clean=yes"
}
capture_snapshot() {
    python3 - "$@" <<'PY'
import hashlib, json, os, sys
out, *paths = sys.argv[1:]
rows = []
for path in paths:
    st = os.stat(path)
    with open(path, "rb") as stream:
        digest = hashlib.sha256(stream.read()).hexdigest()
    rows.append({"path": path, "sha256": digest, "mtime_ns": st.st_mtime_ns})
with open(out, "w") as stream:
    json.dump(rows, stream)
PY
}
assert_snapshot() {
    python3 - "$1" <<'PY'
import hashlib, json, os, sys
for expected in json.load(open(sys.argv[1])):
    st = os.stat(expected["path"])
    with open(expected["path"], "rb") as stream:
        actual = {"path": expected["path"], "sha256": hashlib.sha256(stream.read()).hexdigest(), "mtime_ns": st.st_mtime_ns}
    assert actual == expected, (expected, actual)
PY
}
run_case() {
    local dir="$1" app="$2" label="$3" relative="$4" expected="$5" cold_log count provider_line consumer_line snapshot_key beam source
    if [ "$expected" = noop ]; then snapshot_key="${label%-noop}";
    else snapshot_key="${label%-cold}"; fi
    run_escript "$dir" "$label-discovery" "$RUN_ROOT/discover_sources.escript" \
        "$PLUGIN_EBIN" "$dir/src"
    local discovery_log="$LOG" discovered_consumer discovered_provider
    discovered_consumer="$(grep -n -F "$dir/src/$relative" "$discovery_log" | cut -d: -f1 | head -n 1)"
    discovered_provider="$(grep -n -F "$dir/src/z_provider.lfe" "$discovery_log" | cut -d: -f1 | head -n 1)"
    [ -n "$discovered_consumer" ] && [ -n "$discovered_provider" ] || fail "$label discovery omitted a source"
    [ "$discovered_consumer" -lt "$discovered_provider" ] || fail "$label fixture is not reverse-discovery"
    echo "DISCOVERY $label consumer-before-provider log=$discovery_log"
    run_escript "$dir" "$label-config-pin" "$SCRIPT_DIR/template_config.escript" \
        assert-pin "$dir/rebar.config" "$PLUGIN_URL" "$SOURCE_SHA"
    run_rebar "$dir" "$label" compile; cold_log="$LOG"; count="$(worker_count "$cold_log")"
    beam="$dir/_build/default/lib/$app/ebin/a_consumer.beam"
    source="$dir/src/$relative"
    if [ "$expected" = noop ]; then
        [ "$count" -eq 0 ] || fail "$label expected no workers, got $count"
        assert_snapshot "$RUN_ROOT/logs/$snapshot_key-before-noop.json"
        run_value "$dir" "$app" "$label" 901
    else
        [ "$count" -gt 0 ] || fail "$label selected no app workers"
        provider_line="$(grep -n -F 'Compiling src/z_provider.lfe' "$cold_log" | head -n 1 | cut -d: -f1)"
        consumer_line="$(grep -n -F "Compiling src/$relative" "$cold_log" | head -n 1 | cut -d: -f1)"
        [ -n "$provider_line" ] && [ -n "$consumer_line" ] || fail "$label omitted a source worker"
        [ "$provider_line" -lt "$consumer_line" ] || fail "$label compiled provider after consumer"
        worker_lines "$cold_log" > "$RUN_ROOT/logs/$label-workers.txt"
        echo "WORKERS $label count=$count order=$RUN_ROOT/logs/$label-workers.txt"
        run_value "$dir" "$app" "$label-cold" 901
        echo "COLD-PRODUCT $label value=901 log=$LOG"
        capture_snapshot "$RUN_ROOT/logs/$snapshot_key-before-noop.json" "$source" "$beam"
        assert_candidate_runtime "$dir" "$label"
    fi
}

# A native extra-source consumer must validate first identities across the
# complete app source universe without adding foreign files to its output.
EXTRA_SCOPE="$RUN_ROOT/extra-source-scope"
mkdir -p "$EXTRA_SCOPE/src" "$EXTRA_SCOPE/src-extra" \
    "$EXTRA_SCOPE/test-support" "$EXTRA_SCOPE/include" "$EXTRA_SCOPE/priv"
cat > "$EXTRA_SCOPE/src/z_provider.lfe" <<'EXTRA_PROVIDER'
(defmodule z_provider (export-macro literal))
(defmacro literal () 901)
EXTRA_PROVIDER
cat > "$EXTRA_SCOPE/src-extra/a_consumer.lfe" <<'EXTRA_CONSUMER'
(defmodule a_consumer (export (value 0)))
(defun value () (z_provider:literal))
EXTRA_CONSUMER
cat > "$EXTRA_SCOPE/test-support/extra_support.lfe" <<'EXTRA_SUPPORT'
(defmodule extra_support (export (value 0)))
(defun value () 77)
EXTRA_SUPPORT
cat > "$EXTRA_SCOPE/src-extra/bootstrap_extra_scope_e2e.app.src" <<'EXTRA_APP'
{application, bootstrap_extra_scope_e2e,
 [{vsn, "0.1.0"}, {applications, [kernel, stdlib, lfe]}]}.
EXTRA_APP
write_config "$EXTRA_SCOPE" "" \
    '{src_dirs, ["src", "src-extra"]}. {extra_src_dirs, ["test-support"]}.' \
    "" '{lfe_first_files, ["src/z_provider.lfe", "src-extra/a_consumer.lfe"]}.' ""
capture_snapshot "$RUN_ROOT/logs/extra-scope-sources.json" \
    "$EXTRA_SCOPE/src/z_provider.lfe" "$EXTRA_SCOPE/src-extra/a_consumer.lfe" \
    "$EXTRA_SCOPE/test-support/extra_support.lfe"
run_rebar "$EXTRA_SCOPE" extra-scope-no-hook-cold compile
EXTRA_SCOPE_LOG="$LOG"
assert_order "$EXTRA_SCOPE_LOG" z_provider.lfe src-extra/a_consumer.lfe
assert_population "$EXTRA_SCOPE_LOG" src/z_provider.lfe \
    src-extra/a_consumer.lfe test-support/extra_support.lfe
MAIN_EBIN="$EXTRA_SCOPE/_build/default/lib/bootstrap_extra_scope_e2e/ebin"
SUPPORT_EBIN="$EXTRA_SCOPE/_build/default/lib/bootstrap_extra_scope_e2e/test-support"
[ -f "$MAIN_EBIN/a_consumer.beam" ] || fail "main-scope consumer BEAM missing"
[ -f "$SUPPORT_EBIN/extra_support.beam" ] || fail "extra-scope support BEAM missing"
[ ! -e "$SUPPORT_EBIN/a_consumer.beam" ] || \
    fail "main-scope first consumer leaked into extra output"
write_extra_scope_reader
run_escript "$EXTRA_SCOPE" extra-scope-no-hook-products \
    "$RUN_ROOT/read_extra_scope.escript" "$MAIN_EBIN" "$SUPPORT_EBIN"
grep -Fq 'main_consumer=901 extra_support=77' "$LOG" || \
    fail "extra-source products were missing or compiled into the wrong output"
assert_snapshot "$RUN_ROOT/logs/extra-scope-sources.json"
assert_candidate_runtime "$EXTRA_SCOPE" extra-scope-no-hook-cold
assert_snapshot "$RUN_ROOT/logs/extra-scope-sources.json"

# Native no-hook validation must reject missing and cross-scope ambiguous
# identities before any compiler worker, including after outputs are warm.
NATIVE_MISSING_COLD="$RUN_ROOT/native-missing-first-cold"
write_project "$NATIVE_MISSING_COLD" bootstrap_native_missing_cold_e2e a_consumer.lfe
write_config "$NATIVE_MISSING_COLD" "" "" "" \
    '{lfe_first_files, ["src-extra/not-present.lfe"]}.' ""
run_reject "$NATIVE_MISSING_COLD" native-missing-first-cold \
    'first_file_not_found' compile
grep -Fq 'src-extra/not-present.lfe' "$LOG" || \
    fail "native missing-first diagnostic omitted the configured entry"

NATIVE_MISSING_WARM="$RUN_ROOT/native-missing-first-warm"
write_project "$NATIVE_MISSING_WARM" bootstrap_native_missing_warm_e2e a_consumer.lfe
write_config "$NATIVE_MISSING_WARM" "" "" "" \
    '{lfe_first_files, ["z_provider.lfe", "a_consumer.lfe"]}.' ""
run_rebar "$NATIVE_MISSING_WARM" native-missing-first-warm-valid compile
run_value "$NATIVE_MISSING_WARM" bootstrap_native_missing_warm_e2e \
    native-missing-first-warm-valid 901
write_config "$NATIVE_MISSING_WARM" "" "" "" \
    '{lfe_first_files, ["src-extra/not-present.lfe"]}.' ""
run_reject "$NATIVE_MISSING_WARM" native-missing-first-warm-invalid \
    'first_file_not_found' compile
grep -Fq 'src-extra/not-present.lfe' "$LOG" || \
    fail "warm native missing-first diagnostic omitted the configured entry"

NATIVE_AMBIGUOUS="$RUN_ROOT/native-ambiguous-main-extra"
mkdir -p "$NATIVE_AMBIGUOUS/src" "$NATIVE_AMBIGUOUS/src-extra" \
    "$NATIVE_AMBIGUOUS/include" "$NATIVE_AMBIGUOUS/priv"
cat > "$NATIVE_AMBIGUOUS/src/bootstrap_native_ambiguous_e2e.app.src" <<'NATIVE_AMBIG_APP'
{application, bootstrap_native_ambiguous_e2e,
 [{vsn, "0.1.0"}, {applications, [kernel, stdlib, lfe]}]}.
NATIVE_AMBIG_APP
cat > "$NATIVE_AMBIGUOUS/src/shared.lfe" <<'NATIVE_AMBIG_MAIN'
(defmodule shared (export (value 0)))
(defun value () 11)
NATIVE_AMBIG_MAIN
cat > "$NATIVE_AMBIGUOUS/src-extra/shared.lfe" <<'NATIVE_AMBIG_EXTRA'
(defmodule shared (export (value 0)))
(defun value () 22)
NATIVE_AMBIG_EXTRA
write_config "$NATIVE_AMBIGUOUS" "" \
    '{src_dirs, ["src"]}. {extra_src_dirs, ["src-extra"]}.' "" \
    '{lfe_first_files, ["shared.lfe"]}.' ""
run_reject "$NATIVE_AMBIGUOUS" native-ambiguous-main-extra \
    'ambiguous_first_file' compile
grep -Fq "$NATIVE_AMBIGUOUS/src/shared.lfe" "$LOG" || \
    fail "native cross-scope ambiguity omitted the main candidate"
grep -Fq "$NATIVE_AMBIGUOUS/src-extra/shared.lfe" "$LOG" || \
    fail "native cross-scope ambiguity omitted the extra candidate"

for mode in flat mixed; do
    dir="$RUN_ROOT/$mode"
    if [ "$mode" = flat ]; then app=bootstrap_flat_e2e; rel=a_consumer.lfe;
    else app=bootstrap_mixed_e2e; rel=nested/a_consumer.lfe; fi
    write_project "$dir" "$app" "$rel"
    run_case "$dir" "$app" "$mode-cold" "$rel" cold
    run_case "$dir" "$app" "$mode-noop" "$rel" noop
done

# Native evaluated profile bags, not a base-level stand-in: the first list is
# supplied only by two active profiles and must retain alpha then beta order.
PROFILE="$RUN_ROOT/profile-only"
write_project "$PROFILE" bootstrap_profile_e2e a_consumer.lfe
mkdir -p "$PROFILE/src-extra"
mv "$PROFILE/src/a_consumer.lfe" "$PROFILE/src-extra/a_consumer.lfe"
mv "$PROFILE/src/bootstrap_profile_e2e.app.src" "$PROFILE/src-extra/bootstrap_profile_e2e.app.src"
write_config "$PROFILE" "{provider_hooks, [{pre, [{compile, {lfe, compile}}]}]}." \
    '{src_dirs, ["src-extra"]}.' \
    '{profiles, [{alpha, [{lfe_first_files, ["src/z_provider.lfe"]}]}, {beta, [{lfe_first_files, ["src-extra/a_consumer.lfe"]}]}]}.' "" ""
run_escript "$PROFILE" profile-only-config-pin "$SCRIPT_DIR/template_config.escript" \
    assert-pin "$PROFILE/rebar.config" "$PLUGIN_URL" "$SOURCE_SHA"
run_rebar "$PROFILE" profile-only-cold as alpha,beta compile
PROFILE_LOG="$LOG"
assert_order "$PROFILE_LOG" z_provider.lfe src-extra/a_consumer.lfe
assert_population "$PROFILE_LOG" src/z_provider.lfe src-extra/a_consumer.lfe
PROFILE_EBIN="$(find_app_ebin "$PROFILE" bootstrap_profile_e2e)"
run_value_ebin "$PROFILE" profile-only-cold 901 "$PROFILE_EBIN"
capture_snapshot "$RUN_ROOT/logs/profile-only-before-noop.json" \
    "$PROFILE/src-extra/a_consumer.lfe" "$PROFILE_EBIN/a_consumer.beam"
assert_candidate_runtime "$PROFILE" profile-only-cold as alpha,beta
run_rebar "$PROFILE" profile-default-output compile
[ "$(worker_count "$LOG")" -gt 0 ] || fail "default profile output isolation selected no workers"
assert_population "$LOG" src/z_provider.lfe src-extra/a_consumer.lfe
DEFAULT_PROFILE_EBIN="$PROFILE/_build/default/lib/bootstrap_profile_e2e/ebin"
[ -f "$DEFAULT_PROFILE_EBIN/a_consumer.beam" ] || fail "default profile output was not emitted"
[ "$DEFAULT_PROFILE_EBIN" != "$PROFILE_EBIN" ] || fail "profile/default outputs aliased"
run_value_ebin "$PROFILE" profile-default-output 901 "$DEFAULT_PROFILE_EBIN"
capture_snapshot "$RUN_ROOT/logs/profile-default-output.json" \
    "$PROFILE/src-extra/a_consumer.lfe" "$DEFAULT_PROFILE_EBIN/a_consumer.beam"
assert_candidate_runtime "$PROFILE" profile-default-output
assert_snapshot "$RUN_ROOT/logs/profile-default-output.json"
assert_snapshot "$RUN_ROOT/logs/profile-only-before-noop.json"
run_rebar "$PROFILE" profile-only-noop as alpha,beta compile
[ "$(worker_count "$LOG")" -eq 0 ] || fail "profile-only noop selected app workers"
assert_snapshot "$RUN_ROOT/logs/profile-only-before-noop.json"
assert_snapshot "$RUN_ROOT/logs/profile-default-output.json"
run_value_ebin "$PROFILE" profile-only-noop 901 "$PROFILE_EBIN"

SINGLE_PROFILE="$RUN_ROOT/single-profile"
write_project "$SINGLE_PROFILE" bootstrap_single_profile_e2e a_consumer.lfe
write_config "$SINGLE_PROFILE" "{provider_hooks, [{pre, [{compile, {lfe, compile}}]}]}." "" \
    '{profiles, [{bootstrap, [{lfe_first_files, ["z_provider.lfe", "a_consumer.lfe"]}]}]}.' "" ""
run_rebar "$SINGLE_PROFILE" single-profile-cold as bootstrap compile
assert_order "$LOG" z_provider.lfe a_consumer.lfe
assert_population "$LOG" src/z_provider.lfe src/a_consumer.lfe
run_value "$SINGLE_PROFILE" bootstrap_single_profile_e2e single-profile-cold 901
assert_candidate_runtime "$SINGLE_PROFILE" single-profile-cold as bootstrap
run_rebar "$SINGLE_PROFILE" single-profile-noop as bootstrap compile
[ "$(worker_count "$LOG")" -eq 0 ] || fail "single custom profile no-op selected workers"
run_value "$SINGLE_PROFILE" bootstrap_single_profile_e2e single-profile-noop 901

DEFAULT_PROFILE="$RUN_ROOT/default-plus-profiles"
write_project "$DEFAULT_PROFILE" bootstrap_profiles_e2e a_consumer.lfe
write_config "$DEFAULT_PROFILE" "{provider_hooks, [{pre, [{compile, {lfe, compile}}]}]}." "" \
    '{profiles, [{alpha, [{lfe_first_files, ["a_consumer.lfe"]}]}, {beta, [{lfe_first_files, ["a_consumer.lfe"]}]}]}.' \
    '{lfe_first_files, ["z_provider.lfe"]}.' ""
run_rebar "$DEFAULT_PROFILE" default-multi-profile-cold as alpha,beta compile
assert_order "$LOG" z_provider.lfe a_consumer.lfe
assert_population "$LOG" src/z_provider.lfe src/a_consumer.lfe
run_value "$DEFAULT_PROFILE" bootstrap_profiles_e2e default-multi-profile-cold 901
assert_candidate_runtime "$DEFAULT_PROFILE" default-multi-profile-cold as alpha,beta
run_rebar "$DEFAULT_PROFILE" default-multi-profile-noop as alpha,beta compile
[ "$(worker_count "$LOG")" -eq 0 ] || fail "default and profile append no-op selected workers"
run_value "$DEFAULT_PROFILE" bootstrap_profiles_e2e default-multi-profile-noop 901

# Distinct same-basename nested sources keep their dotted package identities.
# Exact AppDir and absolute spellings take precedence; dotted logical aliases
# are deduplicated to one original source in the configured first phase.
IDENTITIES="$RUN_ROOT/mixed-identities"
write_project "$IDENTITIES" bootstrap_identities_e2e a_consumer.lfe
mkdir -p "$IDENTITIES/src/left" "$IDENTITIES/src/right"
cat > "$IDENTITIES/src/left/shared.lfe" <<'LEFT'
(defmodule left.shared (export (value 0)))
(defun value () 11)
LEFT
cat > "$IDENTITIES/src/right/shared.lfe" <<'RIGHT'
(defmodule right.shared (export (value 0)))
(defun value () 22)
RIGHT
write_config "$IDENTITIES" "{provider_hooks, [{pre, [{compile, {lfe, compile}}]}]}." "" "" \
    "{lfe_first_files, [\"$IDENTITIES/src/z_provider.lfe\", \"right.shared.lfe\", \"src/a_consumer.lfe\", \"left.shared.lfe\", \"z_provider.lfe\"]}." ""
run_escript "$IDENTITIES" identities-config-pin "$SCRIPT_DIR/template_config.escript" \
    assert-pin "$IDENTITIES/rebar.config" "$PLUGIN_URL" "$SOURCE_SHA"
run_rebar "$IDENTITIES" identities-cold compile
IDENTITIES_LOG="$LOG"
assert_order "$IDENTITIES_LOG" z_provider.lfe right/shared.lfe a_consumer.lfe left/shared.lfe
assert_population "$IDENTITIES_LOG" src/z_provider.lfe src/right/shared.lfe \
    src/a_consumer.lfe src/left/shared.lfe
run_value "$IDENTITIES" bootstrap_identities_e2e identities-cold 901
IDENTITIES_EBIN="$(find_app_ebin "$IDENTITIES" bootstrap_identities_e2e)"
write_values_reader
run_escript "$IDENTITIES" identities-values "$RUN_ROOT/read_values.escript" "$IDENTITIES_EBIN"
grep -Fq 'consumer=901 left=11 right=22' "$LOG" || fail "same-basename dotted identities returned wrong values"
assert_candidate_runtime "$IDENTITIES" identities-cold
run_rebar "$IDENTITIES" identities-noop compile
[ "$(worker_count "$LOG")" -eq 0 ] || fail "identity no-op selected app workers"

# Preserve the ordinary empty-list case and reject invalid entries before an
# app worker on both cold and already-warm output trees.
EMPTY="$RUN_ROOT/empty-first-files"
write_project "$EMPTY" bootstrap_empty_e2e a_consumer.lfe
cat > "$EMPTY/src/a_consumer.lfe" <<'EMPTY_LFE'
(defmodule a_consumer (export (value 0)))
(defun value () 42)
EMPTY_LFE
write_config "$EMPTY" "{provider_hooks, [{pre, [{compile, {lfe, compile}}]}]}." "" "" \
    '{lfe_first_files, []}.' ""
run_rebar "$EMPTY" empty-first-files-cold compile
run_value "$EMPTY" bootstrap_empty_e2e empty-first-files-cold 42
assert_candidate_runtime "$EMPTY" empty-first-files-cold
run_rebar "$EMPTY" empty-first-files-noop compile
[ "$(worker_count "$LOG")" -eq 0 ] || fail "empty first-files no-op selected app workers"

MISSING_COLD="$RUN_ROOT/missing-first-cold"
write_project "$MISSING_COLD" bootstrap_missing_cold_e2e a_consumer.lfe
write_config "$MISSING_COLD" "{provider_hooks, [{pre, [{compile, {lfe, compile}}]}]}." "" "" \
    '{lfe_first_files, ["missing.lfe"]}.' ""
run_reject "$MISSING_COLD" missing-first-cold 'first_file_not_found' compile
grep -Fq 'missing.lfe' "$LOG" || fail "cold missing-first diagnostic omitted configured entry"

MISSING_WARM="$RUN_ROOT/missing-first-warm"
write_project "$MISSING_WARM" bootstrap_missing_warm_e2e a_consumer.lfe
run_rebar "$MISSING_WARM" missing-first-warm-valid compile
run_value "$MISSING_WARM" bootstrap_missing_warm_e2e missing-first-warm-valid 901
assert_candidate_runtime "$MISSING_WARM" missing-first-warm-valid
write_config "$MISSING_WARM" "{provider_hooks, [{pre, [{compile, {lfe, compile}}]}]}." "" "" \
    '{lfe_first_files, ["missing.lfe"]}.' ""
run_reject "$MISSING_WARM" missing-first-warm-invalid 'first_file_not_found' compile
grep -Fq 'missing.lfe' "$LOG" || fail "warm missing-first diagnostic omitted configured entry"

AMBIGUOUS="$RUN_ROOT/ambiguous-first-files"
write_project "$AMBIGUOUS" bootstrap_ambiguous_e2e a_consumer.lfe
mkdir -p "$AMBIGUOUS/src/left" "$AMBIGUOUS/src/right"
cat > "$AMBIGUOUS/src/left/shared.lfe" <<'AMBIG_LEFT'
(defmodule left.shared (export (value 0)))
(defun value () 11)
AMBIG_LEFT
cat > "$AMBIGUOUS/src/right/shared.lfe" <<'AMBIG_RIGHT'
(defmodule right.shared (export (value 0)))
(defun value () 22)
AMBIG_RIGHT
write_config "$AMBIGUOUS" "{provider_hooks, [{pre, [{compile, {lfe, compile}}]}]}." \
    '{src_dirs, ["src", "src/left", "src/right"]}.' "" '{lfe_first_files, ["shared.lfe"]}.' ""
run_reject "$AMBIGUOUS" ambiguous-first-cold 'ambiguous_first_file' compile
grep -Fq "$AMBIGUOUS/src/left/shared.lfe" "$LOG" || fail "cold ambiguity diagnostic omitted left candidate"
grep -Fq "$AMBIGUOUS/src/right/shared.lfe" "$LOG" || fail "cold ambiguity diagnostic omitted right candidate"

AMBIGUOUS_WARM="$RUN_ROOT/ambiguous-first-warm"
write_project "$AMBIGUOUS_WARM" bootstrap_ambiguous_warm_e2e a_consumer.lfe
mkdir -p "$AMBIGUOUS_WARM/src/left" "$AMBIGUOUS_WARM/src/right"
cat > "$AMBIGUOUS_WARM/src/left/shared.lfe" <<'AMBIG_WARM_LEFT'
(defmodule left.shared (export (value 0)))
(defun value () 11)
AMBIG_WARM_LEFT
cat > "$AMBIGUOUS_WARM/src/right/shared.lfe" <<'AMBIG_WARM_RIGHT'
(defmodule right.shared (export (value 0)))
(defun value () 22)
AMBIG_WARM_RIGHT
write_config "$AMBIGUOUS_WARM" "{provider_hooks, [{pre, [{compile, {lfe, compile}}]}]}." "" "" \
    '{lfe_first_files, []}.' ""
run_rebar "$AMBIGUOUS_WARM" ambiguous-warm-valid compile
assert_candidate_runtime "$AMBIGUOUS_WARM" ambiguous-warm-valid
write_config "$AMBIGUOUS_WARM" "{provider_hooks, [{pre, [{compile, {lfe, compile}}]}]}." \
    '{src_dirs, ["src", "src/left", "src/right"]}.' "" '{lfe_first_files, ["shared.lfe"]}.' ""
run_reject "$AMBIGUOUS_WARM" ambiguous-first-warm 'ambiguous_first_file' compile
grep -Fq "$AMBIGUOUS_WARM/src/left/shared.lfe" "$LOG" || fail "warm ambiguity diagnostic omitted left candidate"
grep -Fq "$AMBIGUOUS_WARM/src/right/shared.lfe" "$LOG" || fail "warm ambiguity diagnostic omitted right candidate"

# A first source discovered through overlapping roots retains one original
# root tag in the actual manual sequential phase.
OVERLAPPING="$RUN_ROOT/overlapping-first-tags"
write_project "$OVERLAPPING" bootstrap_overlap_e2e nested/a_consumer.lfe
write_config "$OVERLAPPING" "{provider_hooks, [{pre, [{compile, {lfe, compile}}]}]}." \
    '{src_dirs, ["src", "src/nested"]}.' "" \
    '{lfe_first_files, ["z_provider.lfe", "nested.a_consumer.lfe"]}.' ""
run_rebar "$OVERLAPPING" overlap-cold compile
OVERLAP_LOG="$LOG"
assert_order "$OVERLAP_LOG" z_provider.lfe nested/a_consumer.lfe
PROVIDER_EVENTS="$(grep -F 'Compiling src/z_provider.lfe' "$OVERLAP_LOG" | wc -l | tr -d ' ')"
CONSUMER_EVENTS="$(grep -F 'Compiling src/nested/a_consumer.lfe' "$OVERLAP_LOG" | wc -l | tr -d ' ')"
[ "$PROVIDER_EVENTS" -eq "$CONSUMER_EVENTS" ] || fail "overlapping source tags duplicated the selected consumer in its ordered phase"
run_value "$OVERLAPPING" bootstrap_overlap_e2e overlap-cold 901
assert_candidate_runtime "$OVERLAPPING" overlap-cold

# Matched no-hook controls distinguish a genuinely available compile-time
# literal macro from a consumer-first compile, where the same macro call is
# illegal inside a guard before the provider can be compiled.
NO_HOOK_POSITIVE="$RUN_ROOT/no-hook-provider-first"
write_project "$NO_HOOK_POSITIVE" bootstrap_no_hook_positive_e2e a_consumer.lfe
cat > "$NO_HOOK_POSITIVE/src/a_consumer.lfe" <<'GUARD_CONSUMER'
(defmodule a_consumer (export (value 0) (proof 0)))
(defun value () (z_provider:literal))
(defun proof
  (() (when (=:= (z_provider:literal) 901)) 902))
GUARD_CONSUMER
write_config "$NO_HOOK_POSITIVE" "" "" "" \
    '{lfe_first_files, ["z_provider.lfe", "a_consumer.lfe"]}.' ""
NO_HOOK_NEGATIVE="$RUN_ROOT/no-hook-consumer-first"
write_project "$NO_HOOK_NEGATIVE" bootstrap_no_hook_negative_e2e a_consumer.lfe
cat > "$NO_HOOK_NEGATIVE/src/a_consumer.lfe" <<'GUARD_CONSUMER'
(defmodule a_consumer (export (value 0) (proof 0)))
(defun value () (z_provider:literal))
(defun proof
  (() (when (=:= (z_provider:literal) 901)) 902))
GUARD_CONSUMER
if ! cmp -s "$NO_HOOK_POSITIVE/src/a_consumer.lfe" "$NO_HOOK_NEGATIVE/src/a_consumer.lfe"; then
    fail "matched no-hook consumers differ in source bytes"
fi
write_config "$NO_HOOK_NEGATIVE" "" "" "" \
    '{lfe_first_files, ["a_consumer.lfe", "z_provider.lfe"]}.' ""

run_rebar "$NO_HOOK_POSITIVE" no-hook-provider-first-cold compile
NO_HOOK_POSITIVE_LOG="$LOG"
assert_order "$NO_HOOK_POSITIVE_LOG" z_provider.lfe a_consumer.lfe
NO_HOOK_POSITIVE_EBIN="$(find_app_ebin "$NO_HOOK_POSITIVE" bootstrap_no_hook_positive_e2e)"
write_guard_macro_reader
run_escript "$NO_HOOK_POSITIVE" no-hook-provider-first-product \
    "$RUN_ROOT/read_guard_macro.escript" "$NO_HOOK_POSITIVE_EBIN"
grep -Fq 'module=a_consumer value=901 proof=902' "$LOG" || \
    fail "provider-first guarded macro products were incorrect"
capture_snapshot "$RUN_ROOT/logs/no-hook-provider-first-products.json" \
    "$NO_HOOK_POSITIVE/src/a_consumer.lfe" "$NO_HOOK_POSITIVE/src/z_provider.lfe" \
    "$NO_HOOK_POSITIVE_EBIN/a_consumer.beam" "$NO_HOOK_POSITIVE_EBIN/z_provider.beam"
run_rebar "$NO_HOOK_POSITIVE" no-hook-provider-first-noop compile
NO_HOOK_POSITIVE_NOOP_LOG="$LOG"
[ "$(worker_count "$NO_HOOK_POSITIVE_NOOP_LOG")" -eq 0 ] || \
    fail "provider-first guarded macro repeat compile was not a no-op"
assert_snapshot "$RUN_ROOT/logs/no-hook-provider-first-products.json"
run_escript "$NO_HOOK_POSITIVE" no-hook-provider-first-noop-product \
    "$RUN_ROOT/read_guard_macro.escript" "$NO_HOOK_POSITIVE_EBIN"
grep -Fq 'module=a_consumer value=901 proof=902' "$LOG" || \
    fail "provider-first guarded macro products changed after no-op"
assert_candidate_runtime "$NO_HOOK_POSITIVE" no-hook-provider-first

run_expected_first_worker_reject "$NO_HOOK_NEGATIVE" no-hook-consumer-first \
    'illegal guard expression' "$NO_HOOK_NEGATIVE/src/a_consumer.lfe" \
    compile
assert_candidate_checkout_static "$NO_HOOK_NEGATIVE" no-hook-consumer-first

# One changed listed consumer does not force its unchanged listed provider.
# When both selected first files change, the configured order still wins.
SELECTED="$RUN_ROOT/selected-first-changes"
write_project "$SELECTED" bootstrap_selected_e2e a_consumer.lfe
run_rebar "$SELECTED" selected-cold compile
assert_order "$LOG" z_provider.lfe a_consumer.lfe
assert_population "$LOG" src/z_provider.lfe src/a_consumer.lfe
run_value "$SELECTED" bootstrap_selected_e2e selected-cold 901
assert_candidate_runtime "$SELECTED" selected-cold
SELECTED_EBIN="$(find_app_ebin "$SELECTED" bootstrap_selected_e2e)"
capture_snapshot "$RUN_ROOT/logs/selected-provider-before-one.json" \
    "$SELECTED/src/z_provider.lfe" "$SELECTED_EBIN/z_provider.beam"
cat > "$SELECTED/src/a_consumer.lfe" <<'CONSUMER_ONE'
(defmodule a_consumer (export (value 0)))
(defun value () (z_provider:literal))
;; one listed first source changed
CONSUMER_ONE
python3 - "$SELECTED/src/a_consumer.lfe" <<'PY'
import os, sys
stamp = 2_000_001_000 * 1_000_000_000
os.utime(sys.argv[1], ns=(stamp, stamp))
PY
capture_snapshot "$RUN_ROOT/logs/selected-one-source.json" "$SELECTED/src/a_consumer.lfe"
run_rebar "$SELECTED" selected-one-change compile
assert_population "$LOG" src/a_consumer.lfe
assert_snapshot "$RUN_ROOT/logs/selected-provider-before-one.json"
assert_snapshot "$RUN_ROOT/logs/selected-one-source.json"
run_value "$SELECTED" bootstrap_selected_e2e selected-one-change 901
run_rebar "$SELECTED" selected-one-noop compile
[ "$(worker_count "$LOG")" -eq 0 ] || fail "one-selected no-op ran app workers"
run_value "$SELECTED" bootstrap_selected_e2e selected-one-noop 901
cat > "$SELECTED/src/z_provider.lfe" <<'PROVIDER_BOTH'
(defmodule z_provider (export-macro literal))
(defmacro literal () 903)
PROVIDER_BOTH
cat > "$SELECTED/src/a_consumer.lfe" <<'CONSUMER_BOTH'
(defmodule a_consumer (export (value 0)))
(defun value () (z_provider:literal))
;; both listed first sources changed
CONSUMER_BOTH
python3 - "$SELECTED/src/z_provider.lfe" "$SELECTED/src/a_consumer.lfe" <<'PY'
import os, sys
for path, seconds in zip(sys.argv[1:], (2_000_001_001, 2_000_001_002)):
    stamp = seconds * 1_000_000_000
    os.utime(path, ns=(stamp, stamp))
PY
capture_snapshot "$RUN_ROOT/logs/selected-both-sources.json" \
    "$SELECTED/src/z_provider.lfe" "$SELECTED/src/a_consumer.lfe"
run_rebar "$SELECTED" selected-both-change compile
assert_order "$LOG" z_provider.lfe a_consumer.lfe
assert_population "$LOG" src/z_provider.lfe src/a_consumer.lfe
assert_snapshot "$RUN_ROOT/logs/selected-both-sources.json"
run_value "$SELECTED" bootstrap_selected_e2e selected-both-change 903
run_rebar "$SELECTED" selected-both-noop compile
[ "$(worker_count "$LOG")" -eq 0 ] || fail "both-selected no-op ran app workers"
run_value "$SELECTED" bootstrap_selected_e2e selected-both-noop 903

exercise_composition() {
    local mode="$1" app="$2" rel="$3"
    local dir="$RUN_ROOT/composition-$mode"
    local consumer_dir leaf root ebin entries source_snapshot beam_snapshot
    local root_rel leaf_rel provider_source_snapshot provider_beam_snapshot stable_inputs
    write_project "$dir" "$app" "$rel"
    consumer_dir="$(dirname "$dir/src/$rel")"
    case "$rel" in
        */*) root_rel="${rel%/*}/root.lfe"; leaf_rel="${rel%/*}/leaf.lfe" ;;
        *) root_rel=root.lfe; leaf_rel=leaf.lfe ;;
    esac
    leaf="$consumer_dir/leaf.lfe"; root="$consumer_dir/root.lfe"
    mkdir -p "$dir/include-a" "$dir/include-b"
    cat > "$dir/include-a/choice.lfe" <<'CHOICE_A'
(defmacro include-choice () 5)
CHOICE_A
    cat > "$dir/include-b/choice.lfe" <<'CHOICE_B'
(defmacro include-choice () 7)
CHOICE_B
    cat > "$leaf" <<'LEAF'
(defmacro header-answer () 40)
LEAF
    cat > "$root" <<'ROOT'
(include-file "leaf.lfe")
ROOT
    cat > "$dir/src/$rel" <<'CONSUMER'
(include-file "root.lfe")
(include-file "choice.lfe")
(defmodule a_consumer (export (value 0) (choice 0)))
(defun value () (+ (z_provider:literal) (header-answer)))
(defun choice () (include-choice))
CONSUMER
    if [[ "$rel" == */* ]]; then entries="{lfe_first_files, [\"z_provider.lfe\", \"src/$rel\"]}.";
    else entries="{lfe_first_files, [\"z_provider.lfe\", \"$rel\"]}."; fi
    write_config "$dir" "{provider_hooks, [{pre, [{compile, {lfe, compile}}]}]}." "" "" "$entries" \
        '{lfe_include_dirs, ["include-a", "include-b"]}.'
    run_escript "$dir" "$mode-composition-pin" "$SCRIPT_DIR/template_config.escript" \
        assert-pin "$dir/rebar.config" "$PLUGIN_URL" "$SOURCE_SHA"
    python3 - "$dir/src/$rel" "$root" "$leaf" <<'PY'
import os, sys
for path, seconds in zip(sys.argv[1:], (2_000_000_004, 2_000_000_003, 2_000_000_001)):
    stamp = seconds * 1_000_000_000
    os.utime(path, ns=(stamp, stamp))
PY
    run_rebar "$dir" "$mode-composition-cold" compile
    assert_order "$LOG" z_provider.lfe "$rel"
    assert_population "$LOG" src/z_provider.lfe "src/$rel" \
        "src/$root_rel" "src/$leaf_rel"
    run_value "$dir" "$app" "$mode-composition-cold" 941
    ebin="$(find_app_ebin "$dir" "$app")"
    write_choice_reader
    run_escript "$dir" "$mode-composition-cold-choice" "$RUN_ROOT/read_choice.escript" "$ebin" 5
    grep -Fq 'module=a_consumer choice=5' "$LOG" || fail "$mode cold include choice mismatch"
    source_snapshot="$RUN_ROOT/logs/$mode-composition-sources.json"
    beam_snapshot="$RUN_ROOT/logs/$mode-composition-beam.json"
    capture_snapshot "$source_snapshot" "$dir/src/$rel" "$root" "$leaf"
    capture_snapshot "$beam_snapshot" "$ebin/a_consumer.beam"
    stable_inputs="$RUN_ROOT/logs/$mode-composition-stable-inputs.json"
    provider_source_snapshot="$RUN_ROOT/logs/$mode-composition-provider-source.json"
    provider_beam_snapshot="$RUN_ROOT/logs/$mode-composition-provider-beam.json"
    capture_snapshot "$stable_inputs" "$dir/src/$rel" "$root" \
        "$dir/include-a/choice.lfe" "$dir/include-b/choice.lfe"
    capture_snapshot "$provider_source_snapshot" "$dir/src/z_provider.lfe"
    capture_snapshot "$provider_beam_snapshot" \
        "$ebin/z_provider.beam"
    assert_candidate_runtime "$dir" "$mode-composition-cold"
    run_rebar "$dir" "$mode-composition-noop" compile
    [ "$(worker_count "$LOG")" -eq 0 ] || fail "$mode composition no-op selected app workers"
    assert_snapshot "$source_snapshot"; assert_snapshot "$beam_snapshot"
    assert_snapshot "$stable_inputs"; assert_snapshot "$provider_source_snapshot"
    assert_snapshot "$provider_beam_snapshot"
    run_value "$dir" "$app" "$mode-composition-noop" 941

    cat > "$leaf" <<'LEAF_EDIT'
(defmacro header-answer () 50)
LEAF_EDIT
    python3 - "$leaf" <<'PY'
import os, sys
stamp = 2_000_000_002 * 1_000_000_000
os.utime(sys.argv[1], ns=(stamp, stamp))
PY
    run_rebar "$dir" "$mode-composition-leaf-edit" compile
    assert_population "$LOG" "src/$rel" "src/$root_rel" "src/$leaf_rel"
    run_value "$dir" "$app" "$mode-composition-leaf-edit" 951
    run_escript "$dir" "$mode-composition-leaf-choice" "$RUN_ROOT/read_choice.escript" \
        "$(find_app_ebin "$dir" "$app")" 5
    grep -Fq 'module=a_consumer choice=5' "$LOG" || fail "$mode leaf edit changed include choice"
    assert_snapshot "$provider_source_snapshot"
    assert_snapshot "$provider_beam_snapshot"
    assert_snapshot "$stable_inputs"
    ebin="$(find_app_ebin "$dir" "$app")"
    capture_snapshot "$beam_snapshot" "$ebin/a_consumer.beam"
    capture_snapshot "$source_snapshot" "$dir/src/$rel" "$root" "$leaf"
    capture_snapshot "$stable_inputs" "$dir/src/$rel" "$root" "$leaf" \
        "$dir/include-a/choice.lfe" "$dir/include-b/choice.lfe"
    run_rebar "$dir" "$mode-composition-leaf-noop" compile
    [ "$(worker_count "$LOG")" -eq 0 ] || fail "$mode leaf post-edit no-op selected workers"
    assert_snapshot "$beam_snapshot"; assert_snapshot "$source_snapshot"
    run_value "$dir" "$app" "$mode-composition-leaf-noop" 951

    write_debug_reader
    ebin="$(find_app_ebin "$dir" "$app")"
    run_escript "$dir" "$mode-debug-info-before" "$RUN_ROOT/check_debug_info.escript" \
        "$ebin/a_consumer.beam" a_consumer yes
    grep -Fq 'flag=debug_info' "$LOG" || fail "$mode initial BEAM lacks debug_info"
    NO_DEBUG_INCLUDE_PATHS=$'{lfe_opts, [no_debug_info]}.\n{lfe_include_dirs, ["include-a", "include-b"]}.'
    write_config "$dir" "{provider_hooks, [{pre, [{compile, {lfe, compile}}]}]}." "" "" \
        "$entries" "$NO_DEBUG_INCLUDE_PATHS"
    run_rebar "$dir" "$mode-composition-no-debug-info" compile
    assert_order "$LOG" z_provider.lfe "$rel"
    assert_population "$LOG" src/z_provider.lfe "src/$rel" \
        "src/$root_rel" "src/$leaf_rel"
    run_value "$dir" "$app" "$mode-composition-no-debug-info" 951
    ebin="$(find_app_ebin "$dir" "$app")"
    run_escript "$dir" "$mode-debug-info-after" "$RUN_ROOT/check_debug_info.escript" \
        "$ebin/a_consumer.beam" a_consumer no
    grep -Fq 'flag=no_debug_info' "$LOG" || fail "$mode no_debug_info BEAM still has debug info"
    run_escript "$dir" "$mode-no-debug-choice" "$RUN_ROOT/read_choice.escript" \
        "$ebin" 5
    grep -Fq 'module=a_consumer choice=5' "$LOG" || fail "$mode no-debug changed include choice"
    capture_snapshot "$beam_snapshot" "$ebin/a_consumer.beam"
    capture_snapshot "$source_snapshot" "$dir/src/$rel" "$root" "$leaf"
    assert_snapshot "$stable_inputs"; assert_snapshot "$provider_source_snapshot"
    capture_snapshot "$provider_beam_snapshot" "$ebin/z_provider.beam"
    run_rebar "$dir" "$mode-composition-final-noop" compile
    [ "$(worker_count "$LOG")" -eq 0 ] || fail "$mode no-debug final no-op selected workers"
    assert_snapshot "$beam_snapshot"; assert_snapshot "$source_snapshot"
    assert_snapshot "$stable_inputs"; assert_snapshot "$provider_source_snapshot"
    assert_snapshot "$provider_beam_snapshot"
    run_value "$dir" "$app" "$mode-composition-final-noop" 951

    # The same consumer observes a changed include-root winner without any
    # source/header edits; the effective option fingerprint selects its beam.
    NO_DEBUG_REVERSED_INCLUDES=$'{lfe_opts, [no_debug_info]}.\n{lfe_include_dirs, ["include-b", "include-a"]}.'
    write_config "$dir" "{provider_hooks, [{pre, [{compile, {lfe, compile}}]}]}." "" "" \
        "$entries" "$NO_DEBUG_REVERSED_INCLUDES"
    run_rebar "$dir" "$mode-composition-reverse-include" compile
    assert_order "$LOG" z_provider.lfe "$rel"
    assert_population "$LOG" src/z_provider.lfe "src/$rel" \
        "src/$root_rel" "src/$leaf_rel"
    run_value "$dir" "$app" "$mode-composition-reverse-include" 951
    ebin="$(find_app_ebin "$dir" "$app")"
    run_escript "$dir" "$mode-reverse-include-choice" "$RUN_ROOT/read_choice.escript" \
        "$ebin" 7
    grep -Fq 'module=a_consumer choice=7' "$LOG" || fail "$mode reversed include root did not select value7"
    run_escript "$dir" "$mode-reverse-debug-info" "$RUN_ROOT/check_debug_info.escript" \
        "$ebin/a_consumer.beam" a_consumer no
    grep -Fq 'flag=no_debug_info' "$LOG" || fail "$mode reversed include lost no_debug_info"
    assert_snapshot "$stable_inputs"; assert_snapshot "$provider_source_snapshot"
    capture_snapshot "$provider_beam_snapshot" "$ebin/z_provider.beam"
    capture_snapshot "$beam_snapshot" "$ebin/a_consumer.beam"
    capture_snapshot "$source_snapshot" "$dir/src/$rel" "$root" "$leaf"
    run_rebar "$dir" "$mode-reverse-include-noop" compile
    [ "$(worker_count "$LOG")" -eq 0 ] || fail "$mode reversed include no-op selected workers"
    assert_snapshot "$beam_snapshot"; assert_snapshot "$source_snapshot"
    assert_snapshot "$stable_inputs"; assert_snapshot "$provider_source_snapshot"
    assert_snapshot "$provider_beam_snapshot"
    run_value "$dir" "$app" "$mode-reverse-include-noop" 951
}
exercise_composition flat bootstrap_composition_flat_e2e a_consumer.lfe
exercise_composition mixed bootstrap_composition_mixed_e2e nested/a_consumer.lfe

# A profile-only ordered chain uses a provider in native src and the consumer
# in an extra source root, so the independent default output is also valid.
PROFILE_COMPOSITION="$RUN_ROOT/profile-composition"
mkdir -p "$PROFILE_COMPOSITION/src" "$PROFILE_COMPOSITION/src-extra" \
    "$PROFILE_COMPOSITION/include-a" "$PROFILE_COMPOSITION/include-b" \
    "$PROFILE_COMPOSITION/include" "$PROFILE_COMPOSITION/priv"
cat > "$PROFILE_COMPOSITION/src-extra/bootstrap_profile_composition_e2e.app.src" <<'APPSRC'
{application, bootstrap_profile_composition_e2e,
 [{vsn, "0.1.0"}, {applications, [kernel, stdlib, lfe]}]}.
APPSRC
cat > "$PROFILE_COMPOSITION/src/z_provider.lfe" <<'PROVIDER'
(defmodule z_provider (export-macro literal))
(defmacro literal () 901)
PROVIDER
cat > "$PROFILE_COMPOSITION/src-extra/a_consumer.lfe" <<'CONSUMER'
(include-file "root.lfe")
(include-file "choice.lfe")
(defmodule a_consumer (export (value 0) (choice 0)))
(defun value () (+ (z_provider:literal) (header-answer)))
(defun choice () (include-choice))
CONSUMER
cat > "$PROFILE_COMPOSITION/src-extra/root.lfe" <<'ROOT'
(include-file "leaf.lfe")
ROOT
cat > "$PROFILE_COMPOSITION/src-extra/leaf.lfe" <<'LEAF'
(defmacro header-answer () 50)
LEAF
cat > "$PROFILE_COMPOSITION/include-a/choice.lfe" <<'CHOICE_A'
(defmacro include-choice () 5)
CHOICE_A
cat > "$PROFILE_COMPOSITION/include-b/choice.lfe" <<'CHOICE_B'
(defmacro include-choice () 7)
CHOICE_B
PROFILE_COMPOSITION_PROFILES='{profiles, [{bootstrap, [{lfe_first_files, ["src/z_provider.lfe", "src-extra/a_consumer.lfe"]}, {erl_opts, [{i, "include-a"}, {i, "include-b"}]}]}]}.'
write_config "$PROFILE_COMPOSITION" "{provider_hooks, [{pre, [{compile, {lfe, compile}}]}]}." \
    '{src_dirs, ["src-extra"]}.' "$PROFILE_COMPOSITION_PROFILES" \
    '{lfe_include_dirs, ["include-a", "include-b"]}.' ""
run_escript "$PROFILE_COMPOSITION" profile-composition-config-pin \
    "$SCRIPT_DIR/template_config.escript" assert-pin \
    "$PROFILE_COMPOSITION/rebar.config" "$PLUGIN_URL" "$SOURCE_SHA"
python3 - "$PROFILE_COMPOSITION/src-extra/a_consumer.lfe" \
    "$PROFILE_COMPOSITION/src-extra/root.lfe" "$PROFILE_COMPOSITION/src-extra/leaf.lfe" <<'PY'
import os, sys
for path, seconds in zip(sys.argv[1:], (2_000_000_004, 2_000_000_003, 2_000_000_001)):
    stamp = seconds * 1_000_000_000
    os.utime(path, ns=(stamp, stamp))
PY
run_rebar "$PROFILE_COMPOSITION" profile-composition-default-cold compile
assert_order "$LOG" z_provider.lfe src-extra/a_consumer.lfe
assert_population "$LOG" src/z_provider.lfe src-extra/a_consumer.lfe \
    src-extra/root.lfe src-extra/leaf.lfe
run_value "$PROFILE_COMPOSITION" bootstrap_profile_composition_e2e \
    profile-composition-default-cold 951
PROFILE_COMPOSITION_DEFAULT_EBIN="$PROFILE_COMPOSITION/_build/default/lib/bootstrap_profile_composition_e2e/ebin"
[ -f "$PROFILE_COMPOSITION_DEFAULT_EBIN/a_consumer.beam" ] || fail "profile composition default output missing"
run_escript "$PROFILE_COMPOSITION" profile-composition-default-choice \
    "$RUN_ROOT/read_choice.escript" "$PROFILE_COMPOSITION_DEFAULT_EBIN" 5
grep -Fq 'module=a_consumer choice=5' "$LOG" || fail "profile composition default choice mismatch"
assert_candidate_runtime "$PROFILE_COMPOSITION" profile-composition-default-cold
capture_snapshot "$RUN_ROOT/logs/profile-composition-default.json" \
    "$PROFILE_COMPOSITION/src-extra/a_consumer.lfe" \
    "$PROFILE_COMPOSITION/src-extra/root.lfe" "$PROFILE_COMPOSITION/src-extra/leaf.lfe" \
    "$PROFILE_COMPOSITION/include-a/choice.lfe" "$PROFILE_COMPOSITION/include-b/choice.lfe" \
    "$PROFILE_COMPOSITION_DEFAULT_EBIN/a_consumer.beam" \
    "$PROFILE_COMPOSITION_DEFAULT_EBIN/z_provider.beam"

run_rebar "$PROFILE_COMPOSITION" profile-composition-cold as bootstrap compile
assert_order "$LOG" z_provider.lfe src-extra/a_consumer.lfe
assert_population "$LOG" src/z_provider.lfe src-extra/a_consumer.lfe \
    src-extra/root.lfe src-extra/leaf.lfe
PROFILE_COMPOSITION_EBIN="$PROFILE_COMPOSITION/_build/bootstrap/lib/bootstrap_profile_composition_e2e/ebin"
[ -f "$PROFILE_COMPOSITION_EBIN/a_consumer.beam" ] || fail "profile composition output missing"
[ "$PROFILE_COMPOSITION_EBIN" != "$PROFILE_COMPOSITION_DEFAULT_EBIN" ] || fail "profile composition output aliases default"
run_value_ebin "$PROFILE_COMPOSITION" profile-composition-cold 951 "$PROFILE_COMPOSITION_EBIN"
run_escript "$PROFILE_COMPOSITION" profile-composition-cold-choice \
    "$RUN_ROOT/read_choice.escript" "$PROFILE_COMPOSITION_EBIN" 5
grep -Fq 'module=a_consumer choice=5' "$LOG" || fail "profile composition cold choice mismatch"
assert_candidate_runtime "$PROFILE_COMPOSITION" profile-composition-cold as bootstrap

PROFILE_COMPOSITION_REVERSED='{profiles, [{bootstrap, [{lfe_first_files, ["src/z_provider.lfe", "src-extra/a_consumer.lfe"]}, {erl_opts, [{i, "include-b"}, {i, "include-a"}]}]}]}.'
write_config "$PROFILE_COMPOSITION" "{provider_hooks, [{pre, [{compile, {lfe, compile}}]}]}." \
    '{src_dirs, ["src-extra"]}.' "$PROFILE_COMPOSITION_REVERSED" \
    '{lfe_include_dirs, ["include-a", "include-b"]}.' ""
run_rebar "$PROFILE_COMPOSITION" profile-composition-reversed-includes as bootstrap compile
assert_order "$LOG" z_provider.lfe src-extra/a_consumer.lfe
assert_population "$LOG" src/z_provider.lfe src-extra/a_consumer.lfe \
    src-extra/root.lfe src-extra/leaf.lfe
run_value_ebin "$PROFILE_COMPOSITION" profile-composition-reversed-includes 951 "$PROFILE_COMPOSITION_EBIN"
run_escript "$PROFILE_COMPOSITION" profile-composition-reversed-choice \
    "$RUN_ROOT/read_choice.escript" "$PROFILE_COMPOSITION_EBIN" 7
grep -Fq 'module=a_consumer choice=7' "$LOG" || fail "profile composition reverse did not select choice7"
assert_candidate_runtime "$PROFILE_COMPOSITION" profile-composition-reversed as bootstrap
capture_snapshot "$RUN_ROOT/logs/profile-composition-profile.json" \
    "$PROFILE_COMPOSITION/src-extra/a_consumer.lfe" \
    "$PROFILE_COMPOSITION/src-extra/root.lfe" "$PROFILE_COMPOSITION/src-extra/leaf.lfe" \
    "$PROFILE_COMPOSITION/include-a/choice.lfe" "$PROFILE_COMPOSITION/include-b/choice.lfe" \
    "$PROFILE_COMPOSITION_EBIN/a_consumer.beam"
run_rebar "$PROFILE_COMPOSITION" profile-composition-reversed-noop as bootstrap compile
[ "$(worker_count "$LOG")" -eq 0 ] || fail "profile composition reverse no-op selected workers"
assert_snapshot "$RUN_ROOT/logs/profile-composition-profile.json"
run_value_ebin "$PROFILE_COMPOSITION" profile-composition-reversed-noop 951 "$PROFILE_COMPOSITION_EBIN"

run_rebar "$PROFILE_COMPOSITION" profile-composition-default-return compile
[ "$(worker_count "$LOG")" -eq 0 ] || fail "return to default output rebuilt unchanged namespace"
assert_snapshot "$RUN_ROOT/logs/profile-composition-default.json"
run_value_ebin "$PROFILE_COMPOSITION" profile-composition-default-return 951 \
    "$PROFILE_COMPOSITION_DEFAULT_EBIN"
run_escript "$PROFILE_COMPOSITION" profile-composition-default-return-choice \
    "$RUN_ROOT/read_choice.escript" "$PROFILE_COMPOSITION_DEFAULT_EBIN" 5
grep -Fq 'module=a_consumer choice=5' "$LOG" || fail "default output changed after profile build"

# Reversing include-root search order selects the other real macro file and
# changes the selected consumer's result without changing source identities.
INCLUDE_ORDER="$RUN_ROOT/include-root-order"
write_project "$INCLUDE_ORDER" bootstrap_include_order_e2e a_consumer.lfe
mkdir -p "$INCLUDE_ORDER/include-a" "$INCLUDE_ORDER/include-b"
cat > "$INCLUDE_ORDER/include-a/choice.lfe" <<'CHOICE_A'
(defmacro include-choice () 5)
CHOICE_A
cat > "$INCLUDE_ORDER/include-b/choice.lfe" <<'CHOICE_B'
(defmacro include-choice () 7)
CHOICE_B
cat > "$INCLUDE_ORDER/src/a_consumer.lfe" <<'INCLUDE_CONSUMER'
(include-file "choice.lfe")
(defmodule a_consumer (export (value 0)))
(defun value () (+ (z_provider:literal) (include-choice)))
INCLUDE_CONSUMER
run_escript "$INCLUDE_ORDER" include-order-config-pin "$SCRIPT_DIR/template_config.escript" \
    assert-pin "$INCLUDE_ORDER/rebar.config" "$PLUGIN_URL" "$SOURCE_SHA"
write_config "$INCLUDE_ORDER" "{provider_hooks, [{pre, [{compile, {lfe, compile}}]}]}." "" "" \
    '{lfe_first_files, ["z_provider.lfe", "a_consumer.lfe"]}.' \
    '{lfe_include_dirs, ["include-a", "include-b"]}.'
run_rebar "$INCLUDE_ORDER" include-root-a-first compile
assert_order "$LOG" z_provider.lfe a_consumer.lfe
run_value "$INCLUDE_ORDER" bootstrap_include_order_e2e include-root-a-first 906
assert_candidate_runtime "$INCLUDE_ORDER" include-root-a-first
write_config "$INCLUDE_ORDER" "{provider_hooks, [{pre, [{compile, {lfe, compile}}]}]}." "" "" \
    '{lfe_first_files, ["z_provider.lfe", "a_consumer.lfe"]}.' \
    '{lfe_include_dirs, ["include-b", "include-a"]}.'
run_rebar "$INCLUDE_ORDER" include-root-b-first compile
[ "$(worker_count "$LOG")" -gt 0 ] || fail "reversed include roots did not rebuild consumer"
grep -Fq 'Compiling src/a_consumer.lfe' "$LOG" || fail "reversed include roots omitted consumer"
run_value "$INCLUDE_ORDER" bootstrap_include_order_e2e include-root-b-first 908

printf 'PASS full S04 first-file order, identity, selection, and composition matrix\n'
printf 'PASS flat and mixed remote-macro bootstrap order/value/no-op\nPIN %s\nROOT %s\n' "$SOURCE_SHA" "$RUN_ROOT"
