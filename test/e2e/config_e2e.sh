#!/usr/bin/env bash
# Exercise effective LFE compiler configuration in real candidate-pinned apps.
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)"
SOURCE_DIR="$(cd "$SCRIPT_DIR/../.." && pwd -P)"
SOURCE_BRANCH="$(git -C "$SOURCE_DIR" branch --show-current)"
SOURCE_SHA="$(git -C "$SOURCE_DIR" rev-parse --verify HEAD^{commit})"
[ -z "$(git -C "$SOURCE_DIR" status --porcelain=v1 --untracked-files=all)" ] || {
    echo "candidate source is not clean" >&2; exit 1;
}
REBAR3_INPUT="${REBAR3:-rebar3}"
if [[ "$REBAR3_INPUT" = */* ]]; then
    REBAR3="$(cd "$(dirname "$REBAR3_INPUT")" && pwd -P)/$(basename "$REBAR3_INPUT")"
else
    REBAR3_PATH="$(command -v "$REBAR3_INPUT")"
    REBAR3="$(cd "$(dirname "$REBAR3_PATH")" && pwd -P)/$(basename "$REBAR3_PATH")"
fi

TMP_PARENT="${TMPDIR:-/tmp}"
mkdir -p "$TMP_PARENT"
TMP_PARENT="$(cd "$TMP_PARENT" && pwd -P)"
RUN_ROOT="$(mktemp -d "$TMP_PARENT/rebar3-lfe-config-e2e.XXXXXXXX")"
RUN_ROOT="$(cd "$RUN_ROOT" && pwd -P)"
OWNER=codex-cc
printf 'owner=%s\npurpose=ci-pin-launch-v1\n' "$OWNER" > "$RUN_ROOT/OWNER"
mkdir -p "$RUN_ROOT/home" "$RUN_ROOT/tmp" "$RUN_ROOT/global-config" \
    "$RUN_ROOT/cache" "$RUN_ROOT/logs"
LAUNCHER="$SCRIPT_DIR/ci_pin_launch.sh"
CONFIG_HELPER="$SCRIPT_DIR/template_config.escript"
SOURCE_STAGE="$RUN_ROOT/source-stage.tsv"
: > "$SOURCE_STAGE"
ATTEMPT=0

new_log() {
    ATTEMPT=$((ATTEMPT + 1))
    LOG="$(mktemp "$RUN_ROOT/logs/$(printf '%03d' "$ATTEMPT")-$1.XXXXXXXX")"
}

run_rebar() {
    local cwd="$1" label="$2"
    shift 2
    case "$cwd" in "$RUN_ROOT"|"$RUN_ROOT"/*) ;; *) echo "cwd outside owned root" >&2; return 1 ;; esac
    [ -d "$cwd" ] && [ "$(cd "$cwd" && pwd -P)" = "$cwd" ] || return 1
    [ "$(git -C "$SOURCE_DIR" branch --show-current)" = "$SOURCE_BRANCH" ] || return 1
    [ "$(git -C "$SOURCE_DIR" rev-parse --verify HEAD^{commit})" = "$SOURCE_SHA" ] || return 1
    [ -z "$(git -C "$SOURCE_DIR" status --porcelain=v1 --untracked-files=all)" ] || return 1
    new_log "$label"
    local status=0
    CI_PIN_STREAM_OUTPUT=1 bash "$LAUNCHER" "$RUN_ROOT" "$OWNER" "$SOURCE_DIR" \
        "$SOURCE_BRANCH" "$SOURCE_SHA" "$SOURCE_STAGE" "$cwd" "$label" -- "$REBAR3" "$@" \
        > "$LOG" 2>&1 || status=$?
    echo "exit=$status" >> "$LOG"
    [ "$status" -eq 0 ] || { cat "$LOG" >&2; echo "failed $label: $LOG" >&2; return "$status"; }
    echo "PASS $label ($LOG)"
}

run_escript() {
    local cwd="$1" label="$2"
    shift 2
    case "$cwd" in "$RUN_ROOT"|"$RUN_ROOT"/*) ;; *) return 1 ;; esac
    new_log "$label"
    local status=0
    CI_PIN_STREAM_OUTPUT=1 bash "$LAUNCHER" "$RUN_ROOT" "$OWNER" "$SOURCE_DIR" \
        "$SOURCE_BRANCH" "$SOURCE_SHA" "$SOURCE_STAGE" "$cwd" "$label" -- \
        "$(command -v escript)" "$@" > "$LOG" 2>&1 || status=$?
    echo "exit=$status" >> "$LOG"
    [ "$status" -eq 0 ] || { cat "$LOG" >&2; echo "failed $label: $LOG" >&2; return "$status"; }
}

# Create an immutable local Git candidate and build only that candidate.
mkdir -p "$RUN_ROOT/candidate"
git clone --bare --no-hardlinks "$SOURCE_DIR" "$RUN_ROOT/candidate/rebar3-lfe.git" \
    > "$RUN_ROOT/logs/local-git-copy.log" 2>&1
[ "$(git --git-dir="$RUN_ROOT/candidate/rebar3-lfe.git" rev-parse HEAD^{commit})" = "$SOURCE_SHA" ]
git clone --no-hardlinks "$RUN_ROOT/candidate/rebar3-lfe.git" "$RUN_ROOT/candidate-build" \
    >> "$RUN_ROOT/logs/local-git-copy.log" 2>&1
git -C "$RUN_ROOT/candidate-build" checkout --detach "$SOURCE_SHA" \
    >> "$RUN_ROOT/logs/local-git-copy.log" 2>&1
PLUGIN_SOURCE="$RUN_ROOT/candidate-build"
for native_dir in include priv; do
    if [ ! -d "$PLUGIN_SOURCE/$native_dir" ]; then
        [ ! -e "$PLUGIN_SOURCE/$native_dir" ] && [ ! -L "$PLUGIN_SOURCE/$native_dir" ] || exit 1
        mkdir "$PLUGIN_SOURCE/$native_dir"
    fi
done
[ -z "$(git -C "$PLUGIN_SOURCE" status --porcelain=v1 --untracked-files=all)" ]

if [ -z "${CI_PIN_HEX_CACHE_SEED:-}" ]; then
    for seed in /private/tmp/rebar3-lfe-template.NoBR5EBP/cache \
                /private/tmp/rebar3-lfe-template.oj339683/cache; do
        if [ -d "$seed" ]; then CI_PIN_HEX_CACHE_SEED="$seed"; break; fi
    done
fi
if [ -n "${CI_PIN_HEX_CACHE_SEED:-}" ]; then
    CACHE_SEED="$(cd "$CI_PIN_HEX_CACHE_SEED" && pwd -P)"
    [ -d "$CACHE_SEED/hex" ] && CACHE_SEED="$CACHE_SEED/hex"
    mkdir -p "$RUN_ROOT/cache/hex"
    cp -RL "$CACHE_SEED/." "$RUN_ROOT/cache/hex/"
    find "$RUN_ROOT/cache/hex" -type f \( -name 'rebar3_lfe-*.tar' -o -name 'rebar3_lfe-*.etag' \) -delete
fi
run_rebar "$PLUGIN_SOURCE" candidate-compile compile
PLUGIN_EBIN="$PLUGIN_SOURCE/_build/default/lib/rebar3_lfe/ebin"
[ -f "$PLUGIN_EBIN/r3lfe_config.beam" ] || { echo "candidate config beam missing" >&2; exit 1; }
run_escript "$RUN_ROOT" local-git-url "$CONFIG_HELPER" file-url "$RUN_ROOT/candidate/rebar3-lfe.git"
LOCAL_GIT_URL="$(sed -n '/^file:/p' "$LOG" | tail -n 1)"
[ -n "$LOCAL_GIT_URL" ] || { echo "local Git URL helper returned no URL" >&2; cat "$LOG" >&2; exit 1; }

write_project() {
    local dir="$1" order="$2" mode="$3" include_style="$4"
    mkdir -p "$dir/src" "$dir/z" "$dir/a" "$dir/include"
    local first second
    if [ "$order" = za ]; then first=z; second=a; else first=a; second=z; fi
    if [ "$include_style" = direct ]; then
        cat > "$dir/rebar.config" <<REBAR
{lfe_opts, [{i, "$first"}, {i, "$second"}, {d, 'MODE', base}, debug_info]}.
{lfe_include_dirs, []}.
REBAR
    else
        cat > "$dir/rebar.config" <<REBAR
{lfe_opts, [{d, 'MODE', base}, debug_info]}.
{lfe_include_dirs, ["$first", "$second"]}.
REBAR
    fi
    cat >> "$dir/rebar.config" <<REBAR
{plugins, [{rebar3_lfe, {git, "$LOCAL_GIT_URL", {ref, "$SOURCE_SHA"}}}]}.
{deps, [{lfe, "2.2.2"}]}.
{provider_hooks, [{pre, [{compile, {lfe, compile}}]}]}.
{erl_opts, [{d, 'FIRST', one}, {d, 'SECOND', two}]}.
{profiles, [
    {test, [{lfe_opts, [{d, 'MODE', test}, no_debug_info]}]},
    {custom, [{lfe_opts, [{d, 'MODE', custom}, no_debug_info]}]}
]}.
REBAR
    cat > "$dir/src/config_e2e.app.src" <<'APPSRC'
{application, config_e2e, [{vsn, "0.1.0"}, {applications, [kernel, stdlib, lfe]}]}.
APPSRC
    cat > "$dir/z/select.lfe" <<'HEADER'
(defmacro selected () 901)
HEADER
    cat > "$dir/a/select.lfe" <<'HEADER'
(defmacro selected () 102)
HEADER
    cat > "$dir/src/probe.lfe" <<'LFE'
(defmodule probe (export (value 0)))
(include-file "select.lfe")
(defun value () (selected))
LFE
}

write_metadata_reader() {
    cat > "$RUN_ROOT/metadata.escript" <<'ESCRIPT'
#!/usr/bin/env escript
main([Beam, ModuleText, ExpectedFlag, ExpectedMode]) ->
    Module = list_to_atom(ModuleText),
    Flag = list_to_atom(ExpectedFlag),
    Mode = list_to_atom(ExpectedMode),
    {ok, {Module, Chunks}} = beam_lib:chunks(Beam, [debug_info, compile_info]),
    {debug_info_v1, Backend, Opaque} = proplists:get_value(debug_info, Chunks),
    Result = Backend:debug_info(erlang_v1, Module, Opaque, []),
    {ok, {Module, [{compile_info, Info}]}} = beam_lib:chunks(Beam, [compile_info]),
    Options = proplists:get_value(options, Info),
    [Flag] = [Opt || Opt <- Options, Opt =:= debug_info orelse Opt =:= no_debug_info],
    [{d, 'FIRST', one}] = [Opt || Opt = {d, 'FIRST', _} <- Options],
    [{d, 'SECOND', two}] = [Opt || Opt = {d, 'SECOND', _} <- Options],
    [{d, 'MODE', Mode}] = [Opt || Opt = {d, 'MODE', _} <- Options],
    case Flag of
        debug_info -> {ok, Forms} = Result, true = Forms =/= [];
        no_debug_info -> {error, missing} = Result
    end,
    io:format("module=~p flag=~p mode=~p backend=~p abstract=~p options=~tp~n",
        [Module, Flag, Mode, Backend, element(1, Result), Options]).
ESCRIPT
    chmod +x "$RUN_ROOT/metadata.escript"
}

write_runtime_reader() {
    cat > "$RUN_ROOT/runtime.escript" <<'ESCRIPT'
#!/usr/bin/env escript
main([ProofPath, CandidateEbin, Checkout]) ->
    {ok, Binary} = file:read_file(ProofPath),
    [{r3lfe_config, LoadedPath, LoadedMd5}] = binary_to_term(Binary, [safe]),
    Expected = filename:join(Checkout, "ebin/r3lfe_config.beam"),
    {ok, {r3lfe_config, ExpectedMd5}} = beam_lib:md5(Expected),
    {ok, {r3lfe_config, CandidateMd5}} = beam_lib:md5(
        filename:join(CandidateEbin, "r3lfe_config.beam")),
    true = filename:absname(LoadedPath) =:= filename:absname(Expected),
    true = LoadedMd5 =:= ExpectedMd5,
    true = CandidateMd5 =:= ExpectedMd5,
    io:format("module=r3lfe_config loaded=~ts checkout=~ts candidate_md5=matched~n",
        [LoadedPath, Checkout]).
ESCRIPT
    chmod +x "$RUN_ROOT/runtime.escript"
}

assert_candidate_runtime() {
    local dir="$1" label="$2" profile="$3"
    local proof="$dir/$label-runtime-proof.term" profile_args=() gitdir checkout matches=()
    [ "$profile" = default ] || profile_args=(as "$profile")
    CONFIG_E2E_PROOF="$proof" run_rebar "$dir" "$label-runtime-attribution" \
        "${profile_args[@]}" lfe eval \
        '(: file write_file (: os getenv "CONFIG_E2E_PROOF") (: erlang term_to_binary (list (tuple '\''r3lfe_config (: code which '\''r3lfe_config) (: r3lfe_config module_info '\''md5)))))'
    [ -f "$proof" ] || { echo "missing consumer runtime proof: $proof" >&2; return 1; }
    while IFS= read -r -d '' gitdir; do
        [ "$(basename "$(dirname "$gitdir")")" = rebar3_lfe ] && \
            matches+=("$(dirname "$gitdir")")
    done < <(find "$dir/_build" -name .git -prune -print0 2>/dev/null)
    [ "${#matches[@]}" -eq 1 ] || {
        echo "$label expected one rebar3_lfe checkout, found ${#matches[@]}" >&2; return 1;
    }
    checkout="${matches[0]}"
    [ "$(git -C "$checkout" rev-parse --verify HEAD^{commit})" = "$SOURCE_SHA" ] || {
        echo "$label plugin checkout has wrong source revision: $checkout" >&2; return 1;
    }
    [ -z "$(git -C "$checkout" status --porcelain=v1 --untracked-files=all)" ] || {
        echo "$label plugin checkout has dirty source: $checkout" >&2; return 1;
    }
    write_runtime_reader
    run_escript "$dir" "$label-runtime-proof-check" "$RUN_ROOT/runtime.escript" \
        "$proof" "$PLUGIN_EBIN" "$checkout"
}

compile_and_check() {
    local dir="$1" profile="$2" value="$3" flag="$4" mode="$5" label="$6"
    local app_profile=default beam_profile=default
    if [ "$profile" != default ]; then app_profile="$profile"; beam_profile="$profile"; fi
    if [ "$app_profile" = default ]; then
        run_rebar "$dir" "$label-compile" compile
        run_rebar "$dir" "$label-eval" lfe eval '(probe:value)'
    else
        run_rebar "$dir" "$label-compile" as "$app_profile" compile
        run_rebar "$dir" "$label-eval" as "$app_profile" lfe eval '(probe:value)'
    fi
    grep -Fq "$value" "$LOG" || { cat "$LOG" >&2; echo "$label returned wrong include value" >&2; return 1; }
    local beam="$dir/_build/$beam_profile/lib/config_e2e/ebin/probe.beam"
    [ -f "$beam" ] || { echo "$label missing $beam" >&2; return 1; }
    write_metadata_reader
    run_escript "$RUN_ROOT" "$label-metadata" "$RUN_ROOT/metadata.escript" \
        "$beam" probe "$flag" "$mode"
    assert_candidate_runtime "$dir" "$label" "$profile"
}

mkdir -p "$RUN_ROOT/consumers"
DEFAULT="$RUN_ROOT/consumers/default"
write_project "$DEFAULT" za default direct
compile_and_check "$DEFAULT" default 901 debug_info base default-direct

REVERSE="$RUN_ROOT/consumers/reverse"
write_project "$REVERSE" az reverse direct
compile_and_check "$REVERSE" default 102 debug_info base reverse-direct

TEST_PROFILE="$RUN_ROOT/consumers/test-profile"
write_project "$TEST_PROFILE" za test-profile direct
compile_and_check "$TEST_PROFILE" test 901 no_debug_info test test-profile

CUSTOM_PROFILE="$RUN_ROOT/consumers/custom-profile"
write_project "$CUSTOM_PROFILE" za custom-profile include
compile_and_check "$CUSTOM_PROFILE" custom 901 no_debug_info custom custom-profile

MIXED="$RUN_ROOT/consumers/mixed"
write_project "$MIXED" za mixed include
mkdir -p "$MIXED/src/nested"
cat > "$MIXED/src/nested/probe.lfe" <<'LFE'
(defmodule nested.probe (export (value 0)))
(include-file "select.lfe")
(defun value () (selected))
LFE
# The nested package forces the real manual mixed flat/nested compilation path.
run_rebar "$MIXED" mixed-compile compile
run_rebar "$MIXED" mixed-eval lfe eval '(nested.probe:value)'
grep -Fq 901 "$LOG" || { cat "$LOG" >&2; echo "mixed include order selected the wrong header" >&2; exit 1; }
[ -f "$MIXED/_build/default/lib/config_e2e/ebin/probe.beam" ]
[ -f "$MIXED/_build/default/lib/config_e2e/ebin/nested.probe.beam" ]
write_metadata_reader
run_escript "$RUN_ROOT" mixed-flat-metadata "$RUN_ROOT/metadata.escript" \
    "$MIXED/_build/default/lib/config_e2e/ebin/probe.beam" probe debug_info base
run_escript "$RUN_ROOT" mixed-nested-metadata "$RUN_ROOT/metadata.escript" \
    "$MIXED/_build/default/lib/config_e2e/ebin/nested.probe.beam" 'nested.probe' debug_info base
assert_candidate_runtime "$MIXED" mixed default

# A native config script changes the evaluated compiler options; no config
# file is re-read by the plugin to recreate this value.
SCRIPT="$RUN_ROOT/consumers/script"
write_project "$SCRIPT" za script direct
cat > "$SCRIPT/rebar.config.script" <<'SCRIPT_TERM'
Lfe = proplists:get_value(lfe_opts, CONFIG, []),
Rest = lists:keydelete(lfe_opts, 1, CONFIG),
[{lfe_opts, Lfe ++ [{d, 'SCRIPT', from_script}]} | Rest].
SCRIPT_TERM
run_rebar "$SCRIPT" script-compile compile
[ -f "$SCRIPT/_build/default/lib/config_e2e/ebin/probe.beam" ]
write_metadata_reader
run_escript "$RUN_ROOT" script-metadata "$RUN_ROOT/metadata.escript" \
    "$SCRIPT/_build/default/lib/config_e2e/ebin/probe.beam" probe debug_info base
grep -Fq "{d,'SCRIPT',from_script}" "$LOG" || {
    cat "$LOG" >&2; echo "native config script option missing from emitted beam" >&2; exit 1;
}
assert_candidate_runtime "$SCRIPT" script default

# A native per-app override must survive into the emitted compiler metadata.
OVERRIDE="$RUN_ROOT/consumers/override"
write_project "$OVERRIDE" za override direct
cat >> "$OVERRIDE/rebar.config" <<'OVERRIDE_TERM'
{overrides, [{override, config_e2e,
    [{lfe_opts, [{i, "z"}, {i, "a"}, {d, 'MODE', override}, debug_info}]}]}.
OVERRIDE_TERM
run_rebar "$OVERRIDE" override-compile compile
[ -f "$OVERRIDE/_build/default/lib/config_e2e/ebin/probe.beam" ]
write_metadata_reader
run_escript "$RUN_ROOT" override-metadata "$RUN_ROOT/metadata.escript" \
    "$OVERRIDE/_build/default/lib/config_e2e/ebin/probe.beam" probe debug_info override
assert_candidate_runtime "$OVERRIDE" override default

# A real path dependency carries its own native app configuration and relative
# include root. The root and dependency deliberately contain same-named
# headers with different values.
DEPENDENCY="$RUN_ROOT/consumers/dependency"
write_project "$DEPENDENCY" za dependency direct
mkdir -p "$DEPENDENCY/deps/config_dep/src" "$DEPENDENCY/deps/config_dep/include"
cat > "$DEPENDENCY/deps/config_dep/rebar.config" <<'DEP_CONFIG'
{lfe_opts, [{i, "include"}, {d, 'MODE', dependency}, debug_info]}.
{erl_opts, [{d, 'FIRST', one}, {d, 'SECOND', two}]}.
DEP_CONFIG
cat > "$DEPENDENCY/deps/config_dep/src/config_dep.app.src" <<'DEP_APP'
{application, config_dep, [{vsn, "0.1.0"}, {applications, [kernel, stdlib, lfe]}]}.
DEP_APP
cat > "$DEPENDENCY/deps/config_dep/include/select.lfe" <<'DEP_HEADER'
(defmacro selected () 202)
DEP_HEADER
cat > "$DEPENDENCY/deps/config_dep/src/dep_probe.lfe" <<'DEP_LFE'
(defmodule dep_probe (export (value 0)))
(include-file "select.lfe")
(defun value () (selected))
DEP_LFE
cat > "$DEPENDENCY/include/select.lfe" <<'ROOT_HEADER'
(defmacro selected () 901)
ROOT_HEADER
cat >> "$DEPENDENCY/rebar.config" <<'ROOT_CONFIG'
{deps, [{lfe, "2.2.2"}, {config_dep, {path, "deps/config_dep"}}]}.
ROOT_CONFIG
run_rebar "$DEPENDENCY" dependency-local-compile compile
run_rebar "$DEPENDENCY" dependency-local-eval lfe eval '(dep_probe:value)'
grep -Fq 202 "$LOG" || { cat "$LOG" >&2; echo "dependency selected the root-relative header" >&2; exit 1; }
DEP_BEAM="$DEPENDENCY/_build/default/lib/config_dep/ebin/dep_probe.beam"
[ -f "$DEP_BEAM" ] || { echo "local dependency beam missing: $DEP_BEAM" >&2; exit 1; }
write_metadata_reader
run_escript "$RUN_ROOT" dependency-local-metadata "$RUN_ROOT/metadata.escript" \
    "$DEP_BEAM" dep_probe debug_info dependency
assert_candidate_runtime "$DEPENDENCY" dependency-local default

while IFS= read -r -d '' link; do
    resolved="$(realpath "$link")"
    case "$resolved" in "$RUN_ROOT"/*) ;; *) echo "link escapes run root: $link -> $resolved" >&2; exit 1 ;; esac
done < <(find "$RUN_ROOT" -type l -print0)
[ "$(git -C "$SOURCE_DIR" rev-parse --verify HEAD^{commit})" = "$SOURCE_SHA" ]
[ "$(git -C "$SOURCE_DIR" branch --show-current)" = "$SOURCE_BRANCH" ]
[ -z "$(git -C "$SOURCE_DIR" status --porcelain=v1 --untracked-files=all)" ]
echo "all candidate-pinned compiler configuration consumers passed at $SOURCE_SHA"
echo "evidence=$RUN_ROOT"
