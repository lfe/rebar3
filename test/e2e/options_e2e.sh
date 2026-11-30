#!/usr/bin/env bash
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)"
SOURCE_DIR="$(cd "$SCRIPT_DIR/../.." && pwd -P)"
OUTER_RUN_ROOT="${CI_PIN_RUN_ROOT:?}"
BRANCH="$(git -C "$SOURCE_DIR" branch --show-current)"
SHA="$(git -C "$SOURCE_DIR" rev-parse --verify HEAD^{commit})"
[ -z "$(git -C "$SOURCE_DIR" status --porcelain=v1 --untracked-files=all)" ]
REBAR3="${CI_PIN_REAL_REBAR3:?}"
ESCRIPT="${CI_PIN_REAL_ESCRIPT:?}"
ERL="${CI_PIN_REAL_ERL:?}"
TMP_PARENT="$(cd "${TMPDIR:-/tmp}" && pwd -P)"
ROOT="$(mktemp -d "$TMP_PARENT/rebar3-lfe-options-e2e.XXXXXXXX")"
ROOT="$(cd "$ROOT" && pwd -P)"
OWNER=codex-cc
printf 'owner=%s\npurpose=ci-pin-launch-v1\n' "$OWNER" > "$ROOT/OWNER"
mkdir -p "$ROOT/home" "$ROOT/tmp" "$ROOT/global-config" "$ROOT/cache" "$ROOT/logs" "$ROOT/bin"
for tool in rebar3 escript erl; do cp "$OUTER_RUN_ROOT/bin/$tool" "$ROOT/bin/$tool"; chmod +x "$ROOT/bin/$tool"; done
for tool in rebar3 escript erl; do
    [ "$(shasum -a 256 "$ROOT/bin/$tool" | awk '{print $1}')" = "4cb8fa60a50496cebd9d8ad4688a12a05ac9ab861465f38ce60a9210f2d08d1e" ]
done
MANIFEST="$ROOT/source-stage.tsv"; : > "$MANIFEST"
LAUNCH="$SCRIPT_DIR/ci_pin_launch.sh"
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
    CI_PIN_STREAM_OUTPUT=1 bash "$LAUNCH" "$ROOT" "$OWNER" "$SOURCE_DIR" "$BRANCH" "$SHA" "$MANIFEST" "$cwd" "$label" -- "$REBAR3" "$@" > "$LOG" 2>&1 || status=$?
    echo "exit=$status" >> "$LOG"
    [ "$status" -eq 0 ] || { cat "$LOG" >&2; return "$status"; }
    COMPILE_LOG="$LOG"; printf 'PASS %s %s\n' "$label" "$LOG"
}
run_escript() {
    local cwd="$1" label="$2" status=0; shift 2; new_log "$label"
    CI_PIN_STREAM_OUTPUT=1 bash "$LAUNCH" "$ROOT" "$OWNER" "$SOURCE_DIR" "$BRANCH" "$SHA" "$MANIFEST" "$cwd" "$label" -- "$ESCRIPT" "$@" > "$LOG" 2>&1 || status=$?
    echo "exit=$status" >> "$LOG"
    [ "$status" -eq 0 ] || { cat "$LOG" >&2; return "$status"; }
}

mkdir -p "$ROOT/candidate"
git clone --bare --no-hardlinks "$SOURCE_DIR" "$ROOT/candidate/rebar3_lfe.git" > "$ROOT/logs/git.log" 2>&1
git clone --no-hardlinks "$ROOT/candidate/rebar3_lfe.git" "$ROOT/candidate-build" >> "$ROOT/logs/git.log" 2>&1
git -C "$ROOT/candidate-build" checkout --detach "$SHA" >> "$ROOT/logs/git.log" 2>&1
PLUGIN="$ROOT/candidate-build"
for d in include priv; do
    if [ ! -d "$PLUGIN/$d" ]; then [ ! -e "$PLUGIN/$d" ] && [ ! -L "$PLUGIN/$d" ]; mkdir "$PLUGIN/$d"; fi
done
[ -z "$(git -C "$PLUGIN" status --porcelain=v1 --untracked-files=all)" ]
if [ -n "${CI_PIN_HEX_CACHE_SEED:-}" ]; then
    SEED="$(cd "$CI_PIN_HEX_CACHE_SEED" && pwd -P)"; [ -d "$SEED/hex" ] && SEED="$SEED/hex"
    mkdir -p "$ROOT/cache/hex"; cp -RL "$SEED/." "$ROOT/cache/hex/"
    find "$ROOT/cache/hex" -type f \( -name 'rebar3_lfe-*.tar' -o -name 'rebar3_lfe-*.etag' \) -delete
fi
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
(defmodule main (export (value 0)))
(defun value () 42)
LFE
    cat > "$dir/src/local.lfe" <<'LFE'
(defmacro local-helper () 'ok)
LFE
    if [ "$kind" = mixed ]; then
        cat > "$dir/src/nested/child.lfe" <<'LFE'
(defmodule nested.child (export (value 0)))
(defun value () 7)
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
beam_path() { find "$1/_build" -type f -path '*/lib/options_probe/ebin/main.beam' -print -quit; }
beam_state() { python3 - "$1" <<'PY'
from pathlib import Path
import hashlib,json,sys
p=Path(sys.argv[1]); print(json.dumps([hashlib.sha256(p.read_bytes()).hexdigest(),p.stat().st_mtime_ns]))
PY
}
debug_oracle() {
    cat > "$ROOT/debug.escript" <<'ESCRIPT'
#!/usr/bin/env escript
main([Beam, Wanted]) ->
    Actual = case beam_lib:chunks(Beam,[debug_info]) of
        {ok,{_,[{debug_info,{debug_info_v1,_,_}}]}} -> yes;
        {error,beam_lib,{missing_chunk,_,_}} -> no
    end,
    true = (atom_to_list(Actual) =:= Wanted), io:format("debug_info=~p~n",[Actual]).
ESCRIPT
    run_escript "$ROOT" "debug-$2" "$ROOT/debug.escript" "$1" "$2"
}
runtime_oracle() {
    local dir="$1" label="$2" proof="$dir/$label-runtime-proof.term" checkout found=0
    local expression
    expression="$(cat <<'LFE'
(: file write_file (: os getenv "OPTIONS_E2E_PROOF")
   (: erlang term_to_binary
      (list
       (tuple 'rebar3_lfe (: code which 'rebar3_lfe) (: rebar3_lfe module_info 'md5))
       (tuple 'r3lfe_compiler_mod (: code which 'r3lfe_compiler_mod) (: r3lfe_compiler_mod module_info 'md5))
       (tuple 'r3lfe_prv_compile (: code which 'r3lfe_prv_compile) (: r3lfe_prv_compile module_info 'md5))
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
    [check(M, Loaded, Candidate, Checkout, Root) || M <- [rebar3_lfe,r3lfe_compiler_mod,r3lfe_prv_compile,r3lfe_incremental]],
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
    local dir="$1" kind="$2" old="$3" new="$4" first="$5" second="$6" name="$7" snap beam before
    write_app "$dir" "$kind" "$old"; input_snapshot "$dir" "$dir/inputs.json"; snap="$dir/inputs.json"
    run_rebar "$dir" "$name-cold" compile; grep -Fq 'Compiling src/main.lfe' "$COMPILE_LOG"
    [ "$(count_workers "$COMPILE_LOG")" -gt 0 ]
    if [ "$kind" = flat ]; then ! grep -Fq 'Compiling src/nested/' "$COMPILE_LOG"; else grep -Fq 'Compiling src/nested/child.lfe' "$COMPILE_LOG"; fi
    beam="$(beam_path "$dir")"; [ -f "$beam" ]; debug_oracle "$beam" "$first"; assert_inputs "$dir" "$snap"
    python3 - "$dir/rebar.config" "$old" "$new" <<'PY'
from pathlib import Path
import sys
p=Path(sys.argv[1]); s=p.read_text(); a='{lfe_opts, ['+sys.argv[2]+']}.\n'; b='{lfe_opts, ['+sys.argv[3]+']}.\n'
assert s.count(a)==1; p.write_text(s.replace(a,b,1))
PY
    run_rebar "$dir" "$name-change" compile; [ "$(count_workers "$COMPILE_LOG")" -gt 0 ]
    grep -Fq 'Compiling src/main.lfe' "$COMPILE_LOG"
    if [ "$kind" = mixed ]; then grep -Fq 'Compiling src/nested/child.lfe' "$COMPILE_LOG"; fi
    debug_oracle "$beam" "$second"; assert_inputs "$dir" "$snap"; before="$(beam_state "$beam")"
    run_rebar "$dir" "$name-third-noop" compile
    [ "$(count_workers "$COMPILE_LOG")" -eq 0 ]
    [ "$before" = "$(beam_state "$beam")" ]; assert_inputs "$dir" "$snap"
    runtime_oracle "$dir" "$name"
}

mkdir -p "$ROOT/consumers"
for kind in flat mixed; do
    exercise "$ROOT/consumers/$kind-forward" "$kind" debug_info no_debug_info yes no "$kind-forward"
    exercise "$ROOT/consumers/$kind-reverse" "$kind" no_debug_info debug_info no yes "$kind-reverse"
done
printf 'PASS option-only debug-info invalidation flat/mixed\nPIN %s\nROOT %s\n' "$SHA" "$ROOT"
