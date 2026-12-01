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
run_rebar_expected_failure() {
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
    [ "$status" -ne 0 ] || { echo "expected $label to fail" >&2; return 1; }
    COMPILE_LOG="$LOG"; printf 'EXPECTED-FAIL %s exit=%s %s\n' "$label" "$status" "$LOG"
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
(defmodule main (export (value 0)))
(include-file "stable.lfe")
(defun value () (stable-option-witness))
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
(defmodule nested.child (export (value 0)))
(include-file "stable.lfe")
(defun value () (child-option-witness))
LFE
    fi
}
count_workers() { awk '/Compiling src\/.*\.lfe/ {n++} END {print n+0}' "$1"; }
assert_umbrella_sources() {
    python3 - "$1" "$2" <<'PY'
from pathlib import Path
import re, sys
log = Path(sys.argv[1]).read_text(errors="replace")
mode = sys.argv[2]
events = re.findall(r"Compiling ([^\r\n]+\.lfe)", log)
found = {app: set() for app in ("app_a", "app_b")}
counts = {app: 0 for app in found}
for event in events:
    for app in found:
        match = re.search(r"(?:^|/)apps/" + app + r"/(.+\.lfe)$", event)
        if match:
            found[app].add(match.group(1))
            counts[app] += 1
expected = {
    "cold": {"app_a": {"src/main.lfe"}, "app_b": {"src/main.lfe"}},
    "app_a": {"app_a": {"src/main.lfe"}, "app_b": set()},
    "none": {"app_a": set(), "app_b": set()},
}[mode]
assert found == expected, (mode, found, counts, events)
print(f"umbrella workers={counts} unique={found}")
PY
}
umbrella_input_snapshot() {
    python3 - "$1" "$2" <<'PY'
from pathlib import Path
import hashlib, json, sys
root = Path(sys.argv[1])
files = sorted(p for p in (root / "apps").rglob("*") if p.is_file() and
               (p.suffix == ".lfe" or p.parent.name == "include"))
data = [(str(p.relative_to(root)), hashlib.sha256(p.read_bytes()).hexdigest(),
         p.stat().st_mtime_ns) for p in files]
Path(sys.argv[2]).write_text(json.dumps(data))
PY
}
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
    local dir="$1" label="$2" profile="${3:-default}" proof checkout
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
    if [ "$profile" = test ]; then
        OPTIONS_E2E_PROOF="$proof" run_rebar "$dir" "$label-runtime-attribution" as test lfe eval "$expression"
    else
        OPTIONS_E2E_PROOF="$proof" run_rebar "$dir" "$label-runtime-attribution" lfe eval "$expression"
    fi
    cat > "$ROOT/runtime.escript" <<'ESCRIPT'
#!/usr/bin/env escript
main([Proof, Candidate, Root]) ->
    {ok, Bytes} = file:read_file(Proof), Loaded = binary_to_term(Bytes, [safe]),
    {rebar3_lfe, RebarPath, _} = lists:keyfind(rebar3_lfe, 1, Loaded),
    Checkout = filename:dirname(filename:dirname(RebarPath)),
    [check(M, Loaded, Candidate, Checkout, Root) || M <- [rebar3_lfe,r3lfe_config,r3lfe_compile_opts,r3lfe_compiler_mod,r3lfe_prv_compile,r3lfe_compile_worker,r3lfe_dependency_scanner,r3lfe_incremental]],
    io:format("checkout=~ts~nruntime modules match exact candidate checkout~n", [Checkout]).
check(M, Loaded, Candidate, Checkout, Root) ->
    {M, Path, Md5} = lists:keyfind(M,1,Loaded),
    {ok,{M,Actual}} = beam_lib:md5(Path),
    {ok,{M,CandidateMd5}} = beam_lib:md5(filename:join(Candidate,atom_to_list(M)++".beam")),
    true = (Md5 =:= Actual), true = (Md5 =:= CandidateMd5),
    true = (filename:absname(Path) =:= filename:join([Checkout,"ebin",atom_to_list(M)++".beam"])),
    true = lists:prefix(filename:absname(Root)++"/",filename:absname(Path)).
ESCRIPT
    run_escript "$dir" "$label-runtime-check" "$ROOT/runtime.escript" "$proof" "$PLUGIN_EBIN" "$ROOT"
    checkout="$(awk -F= '/^checkout=/{print substr($0,10)}' "$LOG" | tail -n 1)"
    [ -n "$checkout" ]
    case "$checkout" in "$dir"/*) ;; *) echo "$label loaded candidate checkout escaped consumer root" >&2; return 1 ;; esac
    [ "$(git -C "$checkout" rev-parse --verify HEAD^{commit})" = "$SHA" ]
    [ -z "$(git -C "$checkout" status --porcelain=v1 --untracked-files=all)" ]
}
semantic_pin() {
    run_escript "$ROOT" "$2-semantic-pin" "$SCRIPT_DIR/template_config.escript" assert-pin "$1/rebar.config" "$URL" "$SHA"
}
exercise() {
    local dir="$1" kind="$2" old="$3" new="$4" first="$5" second="$6" name="$7" snap beam child before child_before
    write_app "$dir" "$kind" "$old"; input_snapshot "$dir" "$dir/inputs.json"; snap="$dir/inputs.json"
    semantic_pin "$dir" "$name"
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

write_option_app() {
    local dir="$1" options="$2" hooks="${3:-yes}"
    mkdir -p "$dir/src" "$dir/include" "$dir/priv"
    cat > "$dir/rebar.config" <<CONFIG
{plugins, [{rebar3_lfe, {git, "$URL", {ref, "$SHA"}}}]}.
{deps, [{lfe, "2.2.2"}]}.
CONFIG
    if [ "$hooks" = yes ]; then
        printf '%s\n' '{provider_hooks, [{pre, [{compile, {lfe, compile}}]}]}.' >> "$dir/rebar.config"
    fi
    printf '{lfe_opts, %s}.\n' "$options" >> "$dir/rebar.config"
    cat > "$dir/src/options_probe.app.src" <<'APP'
{application, options_probe, [{vsn, "0.1.0"}, {applications, [kernel, stdlib, lfe]}]}.
APP
    cat > "$dir/src/main.lfe" <<'LFE'
(defmodule main (export (value 0)))
(defun value () 42)
LFE
}
compile_info_has() {
    local beam="$1" option="$2" expected="$3"
    cat > "$ROOT/compile-info.escript" <<'ESCRIPT'
#!/usr/bin/env escript
main([Beam, Option, Expected]) ->
    {ok, {main, [{compile_info, Info}]}} = beam_lib:chunks(Beam, [compile_info]),
    Options = proplists:get_value(options, Info),
    case {Option, Expected} of
        {"debug_info", "present"} -> true = lists:member(debug_info, Options);
        {"debug_info", "absent"} -> false = lists:member(debug_info, Options);
        {"macro", "1"} -> true = lists:member({d, 'S03_OPTION_MARKER', 1}, Options);
        {"macro", "2"} -> true = lists:member({d, 'S03_OPTION_MARKER', 2}, Options)
    end,
    io:format("compile_info option ~s ~s~n", [Option, Expected]).
ESCRIPT
    run_escript "$ROOT" "compile-info-$2-$3" "$ROOT/compile-info.escript" "$beam" "$option" "$expected"
}

# Registered native compilation must observe effective options without the LFE hook.
NO_HOOK="$ROOT/consumers/native-no-hook"
write_option_app "$NO_HOOK" '[]' no
mkdir -p "$NO_HOOK/include/z" "$NO_HOOK/include/a"
printf '%s\n' "(defmacro selected-value () 901)" > "$NO_HOOK/include/z/selected.lfe"
printf '%s\n' "(defmacro selected-value () 102)" > "$NO_HOOK/include/a/selected.lfe"
cat > "$NO_HOOK/src/main.lfe" <<'LFE'
(defmodule main (export (value 0)))
(include-file "selected.lfe")
(defun value () (selected-value))
LFE
input_snapshot "$NO_HOOK" "$NO_HOOK/inputs.json"
python3 - "$NO_HOOK/rebar.config" "$NO_HOOK/include/z" "$NO_HOOK/include/a" <<'PY'
from pathlib import Path
import sys
p=Path(sys.argv[1]); s=p.read_text(); s=s.replace('{lfe_opts, []}.\n','',1); s += '{lfe_opts, [{i, "'+sys.argv[2]+'"}, {i, "'+sys.argv[3]+'"}, debug_info]}.\n'; p.write_text(s)
PY
run_rebar "$NO_HOOK" no-hook-cold compile
grep -Fq 'Compiling src/main.lfe' "$COMPILE_LOG"
NO_HOOK_BEAM="$(beam_path "$NO_HOOK" main)"; [ -f "$NO_HOOK_BEAM" ]
value_oracle "$NO_HOOK_BEAM" main 901
compile_info_has "$NO_HOOK_BEAM" debug_info present
semantic_pin "$NO_HOOK" no-hook
runtime_oracle "$NO_HOOK" no-hook
python3 - "$NO_HOOK/rebar.config" "$NO_HOOK/include/z" "$NO_HOOK/include/a" <<'PY'
from pathlib import Path
import sys
p=Path(sys.argv[1]); s=p.read_text(); old='{i, "'+sys.argv[2]+'"}, {i, "'+sys.argv[3]+'"}'; new='{i, "'+sys.argv[3]+'"}, {i, "'+sys.argv[2]+'"}'; assert s.count(old)==1; p.write_text(s.replace(old,new,1))
PY
run_rebar "$NO_HOOK" no-hook-ordered-include-change compile
grep -Fq 'Compiling src/main.lfe' "$COMPILE_LOG"
value_oracle "$NO_HOOK_BEAM" main 102
python3 - "$NO_HOOK/rebar.config" <<'PY'
from pathlib import Path
import sys
p=Path(sys.argv[1]); s=p.read_text(); old='debug_info]}.'; new="{d, 'S03_OPTION_MARKER', 1}, debug_info]}."; assert s.count(old)==1; p.write_text(s.replace(old,new,1))
PY
run_rebar "$NO_HOOK" no-hook-macro-one compile
grep -Fq 'Compiling src/main.lfe' "$COMPILE_LOG"
compile_info_has "$NO_HOOK_BEAM" macro 1
python3 - "$NO_HOOK/rebar.config" <<'PY'
from pathlib import Path
import sys
p=Path(sys.argv[1]); s=p.read_text(); old="{d, 'S03_OPTION_MARKER', 1}"; assert s.count(old)==1; p.write_text(s.replace(old,"{d, 'S03_OPTION_MARKER', 2}",1))
PY
run_rebar "$NO_HOOK" no-hook-macro-two compile
grep -Fq 'Compiling src/main.lfe' "$COMPILE_LOG"
compile_info_has "$NO_HOOK_BEAM" macro 2
before="$(beam_state "$NO_HOOK_BEAM")"
run_rebar "$NO_HOOK" no-hook-macro-noop compile
[ "$(count_workers "$COMPILE_LOG")" -eq 0 ] && [ "$before" = "$(beam_state "$NO_HOOK_BEAM")" ]
python3 - "$NO_HOOK/rebar.config" <<'PY'
from pathlib import Path
import sys
p=Path(sys.argv[1]); s=p.read_text(); old='debug_info]}.'; new='no_debug_info]}.'; assert s.count(old)==1; p.write_text(s.replace(old,new,1))
PY
run_rebar "$NO_HOOK" no-hook-debug-flag-only-change compile
grep -Fq 'Compiling src/main.lfe' "$COMPILE_LOG"
debug_oracle "$NO_HOOK_BEAM" main no
value_oracle "$NO_HOOK_BEAM" main 102
no_hook_flag_beam="$(beam_state "$NO_HOOK_BEAM")"
run_rebar "$NO_HOOK" no-hook-debug-third-noop compile
[ "$(count_workers "$COMPILE_LOG")" -eq 0 ] && [ "$no_hook_flag_beam" = "$(beam_state "$NO_HOOK_BEAM")" ]
assert_inputs "$NO_HOOK" "$NO_HOOK/inputs.json"
printf 'PASS native no-hook ordered include, d, and debug flag invalidation\n'

# Profile-selected options retain their distinct native output namespaces.
PROFILE="$ROOT/consumers/profile-default-test-default"
write_option_app "$PROFILE" '[no_debug_info]'
cat >> "$PROFILE/rebar.config" <<'CONFIG'
{base_dir, "build-alt"}.
{profiles, [{test, [{lfe_opts, [debug_info]}]}]}.
CONFIG
input_snapshot "$PROFILE" "$PROFILE/inputs.json"
run_rebar "$PROFILE" profile-default-cold compile
DEFAULT_BEAM="$PROFILE/build-alt/default/lib/options_probe/ebin/main.beam"; [ -f "$DEFAULT_BEAM" ]
debug_oracle "$DEFAULT_BEAM" main no
value_oracle "$DEFAULT_BEAM" main 42
grep -Fq 'Compiling src/main.lfe' "$COMPILE_LOG"
semantic_pin "$PROFILE" profile-default
runtime_oracle "$PROFILE" profile-default
NATIVE_META="$PROFILE/build-alt/default/lib/options_probe/.rebar3/r3lfe_compiler_mod/source.dag"
[ -f "$NATIVE_META" ]
rm -- "$NATIVE_META"
run_rebar "$PROFILE" missing-native-metadata-rebuild compile
grep -Fq 'Compiling src/main.lfe' "$COMPILE_LOG"
debug_oracle "$DEFAULT_BEAM" main no
value_oracle "$DEFAULT_BEAM" main 42
default_recovered="$(beam_state "$DEFAULT_BEAM")"
run_rebar "$PROFILE" missing-native-metadata-noop compile
[ "$(count_workers "$COMPILE_LOG")" -eq 0 ] && [ "$default_recovered" = "$(beam_state "$DEFAULT_BEAM")" ]
run_rebar "$PROFILE" profile-test-cold as test compile
TEST_BEAM="$PROFILE/build-alt/test/lib/options_probe/ebin/main.beam"; [ -f "$TEST_BEAM" ]
grep -Fq 'Compiling src/main.lfe' "$COMPILE_LOG"
debug_oracle "$TEST_BEAM" main yes
value_oracle "$TEST_BEAM" main 42
semantic_pin "$PROFILE" profile-test
runtime_oracle "$PROFILE" profile-test test
test_after="$(beam_state "$TEST_BEAM")"
run_rebar "$PROFILE" profile-default-return compile
[ "$(count_workers "$COMPILE_LOG")" -eq 0 ]
[ "$test_after" = "$(beam_state "$TEST_BEAM")" ] && [ "$default_recovered" = "$(beam_state "$DEFAULT_BEAM")" ]
assert_inputs "$PROFILE" "$PROFILE/inputs.json"
printf 'PASS default/test/default profiles, alternate base_dir, and missing native metadata recovery\n'

# Evaluated rebar.config.script changes are captured even when source bytes do not move.
SCRIPT_APP="$ROOT/consumers/evaluated-config-script"
write_option_app "$SCRIPT_APP" '[]'
python3 - "$SCRIPT_APP/rebar.config" <<'PY'
from pathlib import Path
import sys
p=Path(sys.argv[1]); s=p.read_text(); s=s.replace('{lfe_opts, []}.\n','',1); p.write_text(s)
PY
printf '%s\n' 'debug' > "$SCRIPT_APP/option.flag"
input_snapshot "$SCRIPT_APP" "$SCRIPT_APP/inputs.json"
cat > "$SCRIPT_APP/rebar.config.script" <<CONFIG_SCRIPT
{ok, FlagBytes} = file:read_file("$SCRIPT_APP/option.flag"),
Flag = case FlagBytes of
    <<"debug\n">> -> debug_info;
    <<"no-debug\n">> -> no_debug_info;
    _ -> erlang:error({unexpected_option_flag, FlagBytes})
end,
CONFIG1 = lists:keystore(lfe_opts, 1, CONFIG, {lfe_opts, [Flag]}).
CONFIG_SCRIPT
run_rebar "$SCRIPT_APP" evaluated-config-debug compile
SCRIPT_BEAM="$(beam_path "$SCRIPT_APP" main)"; [ -f "$SCRIPT_BEAM" ]
semantic_pin "$SCRIPT_APP" evaluated-config
runtime_oracle "$SCRIPT_APP" evaluated-config
debug_oracle "$SCRIPT_BEAM" main yes
printf '%s\n' 'no-debug' > "$SCRIPT_APP/option.flag"
run_rebar "$SCRIPT_APP" evaluated-config-no-debug compile
grep -Fq 'Compiling src/main.lfe' "$COMPILE_LOG"
debug_oracle "$SCRIPT_BEAM" main no
value_oracle "$SCRIPT_BEAM" main 42
assert_inputs "$SCRIPT_APP" "$SCRIPT_APP/inputs.json"
printf 'PASS evaluated config script option change invalidates actual beam\n'

# A failed transform reaches the actual worker twice, preserves the old beam, and publishes no success.
TRANSFORM="$ROOT/consumers/failed-transform"
write_option_app "$TRANSFORM" '[debug_info]'
input_snapshot "$TRANSFORM" "$TRANSFORM/inputs.json"
run_rebar "$TRANSFORM" transform-baseline compile
TRANSFORM_BEAM="$(beam_path "$TRANSFORM" main)"; [ -f "$TRANSFORM_BEAM" ]
semantic_pin "$TRANSFORM" transform
runtime_oracle "$TRANSFORM" transform
transform_before="$(beam_state "$TRANSFORM_BEAM")"
python3 - "$TRANSFORM/rebar.config" <<'PY'
from pathlib import Path
import sys
p=Path(sys.argv[1]); s=p.read_text(); old='{lfe_opts, [debug_info]}.'; new='{lfe_opts, [{parse_transform, s03_missing_transform}]}.'; assert s.count(old)==1; p.write_text(s.replace(old,new,1))
PY
for attempt in first second; do
    run_rebar_expected_failure "$TRANSFORM" "transform-missing-$attempt" compile
    grep -Fq 's03_missing_transform' "$COMPILE_LOG"
    grep -Fq 'Compiling src/main.lfe' "$COMPILE_LOG"
    python3 - "$COMPILE_LOG" <<'PY'
from pathlib import Path
import re, sys
text=Path(sys.argv[1]).read_text(errors="replace")
assert re.search(r"(?:undefined|undef).{0,80}(?:parse[_ ]?)?transform|(?:parse[_ ]?)?transform.{0,80}(?:undefined|undef)", text, re.I), text
PY
    [ "$(beam_state "$TRANSFORM_BEAM")" = "$transform_before" ]
done
python3 - "$TRANSFORM/rebar.config" <<'PY'
from pathlib import Path
import sys
p=Path(sys.argv[1]); s=p.read_text(); old='{lfe_opts, [{parse_transform, s03_missing_transform}]}.'; new='{lfe_opts, [no_debug_info]}.'; assert s.count(old)==1; p.write_text(s.replace(old,new,1))
PY
run_rebar "$TRANSFORM" transform-fixed compile
grep -Fq 'Compiling src/main.lfe' "$COMPILE_LOG"
debug_oracle "$TRANSFORM_BEAM" main no
value_oracle "$TRANSFORM_BEAM" main 42
transform_fixed="$(beam_state "$TRANSFORM_BEAM")"
run_rebar "$TRANSFORM" transform-fixed-noop compile
[ "$(count_workers "$COMPILE_LOG")" -eq 0 ] && [ "$transform_fixed" = "$(beam_state "$TRANSFORM_BEAM")" ]
assert_inputs "$TRANSFORM" "$TRANSFORM/inputs.json"
printf 'PASS repeated failed transforms preserve old beam and publish only successful fingerprint\n'

# Per-app effective options in one umbrella must not invalidate sibling products.
UMBRELLA="$ROOT/consumers/per-app-umbrella"
mkdir -p "$UMBRELLA/apps/app_a/src" "$UMBRELLA/apps/app_a/include" "$UMBRELLA/apps/app_a/priv" \
    "$UMBRELLA/apps/app_b/src" "$UMBRELLA/apps/app_b/include" "$UMBRELLA/apps/app_b/priv"
cat > "$UMBRELLA/rebar.config" <<CONFIG
{project_app_dirs, ["apps/*"]}.
{plugins, [{rebar3_lfe, {git, "$URL", {ref, "$SHA"}}}]}.
{deps, [{lfe, "2.2.2"}]}.
{provider_hooks, [{pre, [{compile, {lfe, compile}}]}]}.
CONFIG
for app in app_a app_b; do
    cat > "$UMBRELLA/apps/$app/src/$app.app.src" <<APP
{application, $app, [{vsn, "0.1.0"}, {applications, [kernel, stdlib, lfe]}]}.
APP
    cat > "$UMBRELLA/apps/$app/src/main.lfe" <<'LFE'
(defmodule main (export (value 0)))
(defun value () 42)
LFE
done
printf '%s\n' '{lfe_opts, [debug_info]}.' > "$UMBRELLA/apps/app_a/rebar.config"
printf '%s\n' '{lfe_opts, [debug_info]}.' > "$UMBRELLA/apps/app_b/rebar.config"
umbrella_input_snapshot "$UMBRELLA" "$UMBRELLA/inputs.json"
run_rebar "$UMBRELLA" umbrella-cold compile
APP_A_BEAM="$UMBRELLA/_build/default/lib/app_a/ebin/main.beam"
APP_B_BEAM="$UMBRELLA/_build/default/lib/app_b/ebin/main.beam"
[ -f "$APP_A_BEAM" ] && [ -f "$APP_B_BEAM" ]
assert_umbrella_sources "$COMPILE_LOG" cold
debug_oracle "$APP_A_BEAM" main yes; debug_oracle "$APP_B_BEAM" main yes
semantic_pin "$UMBRELLA" umbrella
runtime_oracle "$UMBRELLA" umbrella
app_b_before="$(beam_state "$APP_B_BEAM")"
printf '%s\n' '{lfe_opts, [no_debug_info]}.' > "$UMBRELLA/apps/app_a/rebar.config"
run_rebar "$UMBRELLA" umbrella-one-app-option-change compile
assert_umbrella_sources "$COMPILE_LOG" app_a
debug_oracle "$APP_A_BEAM" main no; debug_oracle "$APP_B_BEAM" main yes
[ "$app_b_before" = "$(beam_state "$APP_B_BEAM")" ]
app_a_after="$(beam_state "$APP_A_BEAM")"
run_rebar "$UMBRELLA" umbrella-third-noop compile
assert_umbrella_sources "$COMPILE_LOG" none
[ "$app_a_after" = "$(beam_state "$APP_A_BEAM")" ] && [ "$app_b_before" = "$(beam_state "$APP_B_BEAM")" ]
umbrella_input_snapshot "$UMBRELLA" "$UMBRELLA/inputs-current.json"
cmp -s "$UMBRELLA/inputs.json" "$UMBRELLA/inputs-current.json"
printf 'PASS umbrella per-app option change rebuilds only selected application, then no-ops both\n'

printf 'PASS option invalidation full maintained E2E matrix\nPIN %s\nROOT %s\n' "$SHA" "$ROOT"
