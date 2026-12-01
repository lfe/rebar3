#!/usr/bin/env bash
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)"
SOURCE_DIR="$(cd "$SCRIPT_DIR/../.." && pwd -P)"
BRANCH="$(git -C "$SOURCE_DIR" branch --show-current)"
SHA="$(git -C "$SOURCE_DIR" rev-parse --verify HEAD^{commit})"
[ -z "$(git -C "$SOURCE_DIR" status --porcelain=v1 --untracked-files=all)" ]
resolve_executable() {
    local input="$1" found
    [[ "$input" = /* ]] && [ -x "$input" ] || { echo "expected executable absolute path: $input" >&2; exit 1; }
    found="$input"
    printf '%s/%s\n' "$(cd "$(dirname "$found")" && pwd -P)" "$(basename "$found")"
}
REBAR3="$(resolve_executable "${CI_PIN_REAL_REBAR3:?}")"
ESCRIPT="$(resolve_executable "${CI_PIN_REAL_ESCRIPT:?}")"
ERL="$(resolve_executable "${CI_PIN_REAL_ERL:?}")"
REAL_PATH="$(dirname "$REBAR3"):$(dirname "$ESCRIPT"):$(dirname "$ERL"):/usr/bin:/bin"
TMP_PARENT="$(cd "${TMPDIR:-/tmp}" && pwd -P)"
ROOT="$(mktemp -d "$TMP_PARENT/rebar3-lfe-options-e2e.XXXXXXXX")"
ROOT="$(cd "$ROOT" && pwd -P)"
OWNER=codex-cc
printf 'owner=%s\npurpose=ci-pin-launch-v1\n' "$OWNER" > "$ROOT/OWNER"
mkdir -p "$ROOT/home" "$ROOT/tmp" "$ROOT/global-config" "$ROOT/cache/crash" "$ROOT/logs"
MANIFEST="$ROOT/source-stage.tsv"; : > "$MANIFEST"
LAUNCH="$SCRIPT_DIR/ci_pin_launch.sh"
LAUNCH_SHA="$(shasum -a 256 "$LAUNCH" | awk '{print $1}')"
[ "$LAUNCH_SHA" = "067eef072fca4237d0d7bc422b545a21f53292e6496ca0a639752a1ad0a9021a" ]
export CI_PIN_LAUNCHER="$LAUNCH" CI_PIN_RUN_ROOT="$ROOT" CI_PIN_OWNER="$OWNER"
export CI_PIN_SOURCE="$SOURCE_DIR" CI_PIN_BRANCH="$BRANCH" CI_PIN_SHA="$SHA"
export CI_PIN_MANIFEST="$MANIFEST" CI_PIN_REAL_REBAR3="$REBAR3" CI_PIN_REAL_ESCRIPT="$ESCRIPT" CI_PIN_REAL_ERL="$ERL"
N=0
new_log() { N=$((N+1)); LOG="$(mktemp "$ROOT/logs/$(printf '%03d' "$N")-$1.XXXXXXXX")"; }
run_rebar() {
    local cwd="$1" label="$2" status=0; shift 2
    case "$cwd" in "$ROOT"|"$ROOT"/*) ;; *) return 1 ;; esac
    [ "$(cd "$cwd" && pwd -P)" = "$cwd" ]
    [ "$(git -C "$SOURCE_DIR" rev-parse --verify HEAD^{commit})" = "$SHA" ]
    [ -z "$(git -C "$SOURCE_DIR" status --porcelain=v1 --untracked-files=all)" ]
    new_log "$label"
    env PATH="$REAL_PATH" HOME="$ROOT/home" TMPDIR="$ROOT/tmp" \
        REBAR_GLOBAL_CONFIG_DIR="$ROOT/global-config" REBAR_CACHE_DIR="$ROOT/cache" \
        ERL_CRASH_DUMP="$ROOT/cache/crash/erl_crash.dump" \
        ERL_FLAGS= AFLAGS= ZFLAGS= LIBS= ESCRIPT_EMULATOR= REBAR_PROFILE= \
        CI_PIN_STREAM_OUTPUT=1 /bin/bash "$LAUNCH" "$ROOT" "$OWNER" "$SOURCE_DIR" "$BRANCH" "$SHA" "$MANIFEST" "$cwd" "$label" -- "$REBAR3" "$@" > "$LOG" 2>&1 || status=$?
    echo "exit=$status" >> "$LOG"
    [ "$status" -eq 0 ] || { cat "$LOG" >&2; return "$status"; }
    COMPILE_LOG="$LOG"; printf 'PASS %s %s\n' "$label" "$LOG"
}
run_escript() {
    local cwd="$1" label="$2" status=0; shift 2; new_log "$label"
    case "$cwd" in "$ROOT"|"$ROOT"/*) ;; *) echo "escript cwd outside owned root" >&2; return 1 ;; esac
    env PATH="$REAL_PATH" HOME="$ROOT/home" TMPDIR="$ROOT/tmp" \
        REBAR_GLOBAL_CONFIG_DIR="$ROOT/global-config" REBAR_CACHE_DIR="$ROOT/cache" \
        ERL_CRASH_DUMP="$ROOT/cache/crash/erl_crash.dump" \
        ERL_FLAGS= AFLAGS= ZFLAGS= LIBS= ESCRIPT_EMULATOR= REBAR_PROFILE= \
        CI_PIN_STREAM_OUTPUT=1 /bin/bash "$LAUNCH" "$ROOT" "$OWNER" "$SOURCE_DIR" "$BRANCH" "$SHA" "$MANIFEST" "$cwd" "$label" -- "$ESCRIPT" "$@" > "$LOG" 2>&1 || status=$?
    echo "exit=$status" >> "$LOG"
    [ "$status" -eq 0 ] || { cat "$LOG" >&2; return "$status"; }
}

mkdir -p "$ROOT/candidate"
git clone --bare --no-hardlinks "$SOURCE_DIR" "$ROOT/candidate/rebar3_lfe.git" > "$ROOT/logs/git.log" 2>&1
[ "$(git --git-dir="$ROOT/candidate/rebar3_lfe.git" rev-parse --verify HEAD^{commit})" = "$SHA" ]
git clone --no-hardlinks "$ROOT/candidate/rebar3_lfe.git" "$ROOT/candidate-build" >> "$ROOT/logs/git.log" 2>&1
git -C "$ROOT/candidate-build" checkout --detach "$SHA" >> "$ROOT/logs/git.log" 2>&1
PLUGIN="$ROOT/candidate-build"
[ "$(git -C "$PLUGIN" rev-parse --verify HEAD^{commit})" = "$SHA" ]
for d in include priv; do
    if [ ! -d "$PLUGIN/$d" ]; then [ ! -e "$PLUGIN/$d" ] && [ ! -L "$PLUGIN/$d" ]; mkdir "$PLUGIN/$d"; fi
done
[ -z "$(git -C "$PLUGIN" status --porcelain=v1 --untracked-files=all)" ]
: "${CI_PIN_HEX_CACHE_SEED:?ordinary third-party Hex cache seed is required}"
SEED="$(cd "$CI_PIN_HEX_CACHE_SEED" && pwd -P)"; [ -d "$SEED/hex" ] && SEED="$SEED/hex"
mkdir -p "$ROOT/cache/hex"; cp -RL "$SEED/." "$ROOT/cache/hex/"
find "$ROOT/cache/hex" -type f \( -name 'rebar3_lfe-*.tar' -o -name 'rebar3_lfe-*.etag' \) -delete
run_rebar "$PLUGIN" candidate-compile compile
PLUGIN_EBIN="$PLUGIN/_build/default/lib/rebar3_lfe/ebin"
[ -f "$PLUGIN_EBIN/r3lfe_incremental.beam" ]
run_escript "$ROOT" local-git-url "$SCRIPT_DIR/template_config.escript" file-url "$ROOT/candidate/rebar3_lfe.git"
URL="$(awk '/^file:/{u=$0} END{print u}' "$LOG")"; [ -n "$URL" ]

write_app() {
    local dir="$1" kind="$2" option="$3"
    mkdir -p "$dir/src/nested" "$dir/include" "$dir/priv"
    cat > "$dir/rebar.config" <<CONFIG
{plugins, [{rebar3_lfe, {git, "$URL", {ref, "$SHA"}}}]}.
{deps, [{lfe, "2.2.2"}]}.
{provider_hooks, [{pre, [{compile, {lfe, compile}}]}]}.
{lfe_opts, [$option]}.
CONFIG
    cat > "$dir/src/options_probe.app.src" <<'APP'
{application, options_probe, [{vsn, "0.1.0"}, {applications, [kernel, stdlib, lfe]}]}.
APP
    cat > "$dir/src/main.lfe" <<'LFE'
(defmodule main (export (value 0))
  (include-file "stable.lfe")
  (defun value () (stable-option-witness)))
LFE
    cat > "$dir/include/stable.lfe" <<'HEADER'
(defmacro stable-option-witness () 42)
(defmacro child-option-witness () 7)
HEADER
    cat > "$dir/src/local.lfe" <<'LFE'
(defmacro local-helper () 'ok)
LFE
    if [ "$kind" = mixed ]; then
        cat > "$dir/src/nested/child.lfe" <<'LFE'
(defmodule nested.child (export (value 0))
  (include-file "stable.lfe")
  (defun value () (child-option-witness)))
LFE
    fi
}
count_workers() { awk '/Compiling src\/.*\.lfe/ {n++} END {print n+0}' "$1"; }
input_snapshot() {
    python3 - "$1" "$2" <<'PY'
from pathlib import Path
import hashlib,json,sys
r=Path(sys.argv[1]); f=sorted((r/'src').rglob('*.lfe'))+sorted(p for p in (r/'include').rglob('*') if p.is_file())
Path(sys.argv[2]).write_text(json.dumps([(str(p.relative_to(r)),hashlib.sha256(p.read_bytes()).hexdigest(),p.stat().st_mtime_ns) for p in f]))
PY
}
assert_inputs() { input_snapshot "$1" "$ROOT/current.json"; cmp -s "$2" "$ROOT/current.json"; }
beam_path() { find "$1/_build" -type f -path "*/lib/options_probe/ebin/$2.beam" -print -quit; }
beam_state() { python3 - "$1" <<'PY'
from pathlib import Path
import hashlib,json,sys
p=Path(sys.argv[1]); print(json.dumps([hashlib.sha256(p.read_bytes()).hexdigest(),p.stat().st_mtime_ns]))
PY
}
debug_oracle() {
    cat > "$ROOT/debug.escript" <<'ESCRIPT'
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
    run_escript "$ROOT" "debug-$3" "$ROOT/debug.escript" "$1" "$2" "$3"
}
value_oracle() {
    cat > "$ROOT/value.escript" <<'ESCRIPT'
#!/usr/bin/env escript
main([Beam, ModuleText, ExpectedText]) ->
    Module = list_to_atom(ModuleText),
    {module, Module} = code:load_abs(filename:rootname(Beam)),
    Expected = list_to_integer(ExpectedText),
    Expected = apply(Module, value, []),
    io:format("module=~p value=~p~n", [Module, Expected]).
ESCRIPT
    run_escript "$ROOT" "value-$3" "$ROOT/value.escript" "$1" "$2" "$3"
}
runtime_oracle() {
    local dir="$1" label="$2" proof checkout found=0
    proof="$dir/$label-runtime-proof.term"
    local expression
    expression="$(cat <<'LFE'
(: file write_file (: os getenv "OPTIONS_E2E_PROOF")
   (: erlang term_to_binary
      (list
       (tuple 'rebar3_lfe (: code which 'rebar3_lfe) (: rebar3_lfe module_info 'md5))
       (tuple 'r3lfe_config (: code which 'r3lfe_config) (: r3lfe_config module_info 'md5))
       (tuple 'r3lfe_compile_opts (: code which 'r3lfe_compile_opts) (: r3lfe_compile_opts module_info 'md5))
       (tuple 'r3lfe_compiler_mod (: code which 'r3lfe_compiler_mod) (: r3lfe_compiler_mod module_info 'md5))
       (tuple 'r3lfe_prv_compile (: code which 'r3lfe_prv_compile) (: r3lfe_prv_compile module_info 'md5))
       (tuple 'r3lfe_compile_worker (: code which 'r3lfe_compile_worker) (: r3lfe_compile_worker module_info 'md5))
       (tuple 'r3lfe_dependency_scanner (: code which 'r3lfe_dependency_scanner) (: r3lfe_dependency_scanner module_info 'md5))
       (tuple 'r3lfe_incremental (: code which 'r3lfe_incremental) (: r3lfe_incremental module_info 'md5)))))
LFE
)"
    OPTIONS_E2E_PROOF="$proof" run_rebar "$dir" "$label-runtime-attribution" lfe eval "$expression"
    while IFS= read -r -d '' path; do
        if [ "$(basename "$(dirname "$path")")" = rebar3_lfe ]; then checkout="$(dirname "$path")"; found=$((found+1)); fi
    done < <(find "$dir/_build" -name .git -prune -print0 2>/dev/null)
    [ "$found" -eq 1 ] || { echo "$label expected one candidate checkout, got $found" >&2; return 1; }
    [ "$(git -C "$checkout" rev-parse --verify HEAD^{commit})" = "$SHA" ]
    [ -z "$(git -C "$checkout" status --porcelain=v1 --untracked-files=all)" ]
    cat > "$ROOT/runtime.escript" <<'ESCRIPT'
#!/usr/bin/env escript
main([Proof, Candidate, Checkout, Root]) ->
    {ok, Bytes} = file:read_file(Proof), Loaded = binary_to_term(Bytes, [safe]),
    [check(M, Loaded, Candidate, Checkout, Root) || M <- [rebar3_lfe,r3lfe_config,r3lfe_compile_opts,r3lfe_compiler_mod,r3lfe_prv_compile,r3lfe_compile_worker,r3lfe_dependency_scanner,r3lfe_incremental]],
    io:format("runtime modules match exact candidate checkout~n").
check(M, Loaded, Candidate, Checkout, Root) ->
    {M, Path, Md5} = lists:keyfind(M,1,Loaded),
    {ok,{M,Actual}} = beam_lib:md5(Path),
    {ok,{M,CandidateMd5}} = beam_lib:md5(filename:join(Candidate,atom_to_list(M)++".beam")),
    true = (Md5 =:= Actual), true = (Md5 =:= CandidateMd5),
    true = (filename:absname(Path) =:= filename:join([Checkout,"ebin",atom_to_list(M)++".beam"])),
    true = lists:prefix(filename:absname(Root)++"/",filename:absname(Path)).
ESCRIPT
    run_escript "$dir" "$label-runtime-check" "$ROOT/runtime.escript" "$proof" "$PLUGIN_EBIN" "$checkout" "$ROOT"
}
exercise() {
    local dir="$1" kind="$2" old="$3" new="$4" first="$5" second="$6" name="$7" snap beam child before child_before
    write_app "$dir" "$kind" "$old"; input_snapshot "$dir" "$dir/inputs.json"; snap="$dir/inputs.json"
    run_escript "$ROOT" "$name-semantic-pin" "$SCRIPT_DIR/template_config.escript" assert-pin "$dir/rebar.config" "$URL" "$SHA"
    run_rebar "$dir" "$name-cold" compile; grep -Fq 'Compiling src/main.lfe' "$COMPILE_LOG"
    [ "$(count_workers "$COMPILE_LOG")" -gt 0 ]
    grep -Fq 'Compiling src/local.lfe' "$COMPILE_LOG"
    if [ "$kind" = flat ]; then
        [ -z "$(find "$dir/src" -mindepth 2 -type f -name '*.lfe' -print -quit)" ]
        ! grep -Fq 'Compiling src/nested/' "$COMPILE_LOG"
    else grep -Fq 'Compiling src/nested/child.lfe' "$COMPILE_LOG"; fi
    beam="$(beam_path "$dir" main)"; [ -f "$beam" ]; debug_oracle "$beam" main "$first"
    value_oracle "$beam" main 42
    runtime_oracle "$dir" "$name"
    if [ "$kind" = mixed ]; then
        child="$(beam_path "$dir" nested.child)"; [ -f "$child" ]
        debug_oracle "$child" nested.child "$first"; value_oracle "$child" nested.child 7
    fi
    assert_inputs "$dir" "$snap"
    python3 - "$dir/rebar.config" "$old" "$new" <<'PY'
from pathlib import Path
import sys
p=Path(sys.argv[1]); s=p.read_text(); a='{lfe_opts, ['+sys.argv[2]+']}.\n'; b='{lfe_opts, ['+sys.argv[3]+']}.\n'
assert s.count(a)==1; p.write_text(s.replace(a,b,1))
PY
    run_rebar "$dir" "$name-change" compile; [ "$(count_workers "$COMPILE_LOG")" -gt 0 ]
    grep -Fq 'Compiling src/main.lfe' "$COMPILE_LOG"
    grep -Fq 'Compiling src/local.lfe' "$COMPILE_LOG"
    if [ "$kind" = mixed ]; then grep -Fq 'Compiling src/nested/child.lfe' "$COMPILE_LOG"; fi
    debug_oracle "$beam" main "$second"; before="$(beam_state "$beam")"
    if [ "$kind" = mixed ]; then debug_oracle "$child" nested.child "$second"; child_before="$(beam_state "$child")"; fi
    assert_inputs "$dir" "$snap"
    run_rebar "$dir" "$name-third-noop" compile
    [ "$(count_workers "$COMPILE_LOG")" -eq 0 ]
    [ "$before" = "$(beam_state "$beam")" ]
    if [ "$kind" = mixed ]; then [ "$child_before" = "$(beam_state "$child")" ]; fi
    assert_inputs "$dir" "$snap"
}

mkdir -p "$ROOT/consumers"
for kind in flat mixed; do
    exercise "$ROOT/consumers/$kind-forward" "$kind" debug_info no_debug_info yes no "$kind-forward"
    exercise "$ROOT/consumers/$kind-reverse" "$kind" no_debug_info debug_info no yes "$kind-reverse"
done
printf 'PASS option-only debug-info invalidation flat/mixed\nPIN %s\nROOT %s\n' "$SHA" "$ROOT"
