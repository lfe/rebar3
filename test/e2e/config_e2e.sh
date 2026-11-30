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
resolve_executable() {
    local input="$1" found
    if [[ "$input" = */* ]]; then
        [ -x "$input" ] || { echo "executable is missing or not executable: $input" >&2; return 1; }
        found="$input"
    else
        found="$(command -v "$input")" || { echo "executable not found on PATH: $input" >&2; return 1; }
        [ -x "$found" ] || { echo "resolved executable is not executable: $found" >&2; return 1; }
    fi
    printf '%s/%s\n' "$(cd "$(dirname "$found")" && pwd -P)" "$(basename "$found")"
}

REBAR3="$(resolve_executable "${REBAR3:-rebar3}")"
REAL_ESCRIPT="$(resolve_executable "${CI_PIN_REAL_ESCRIPT:-escript}")"
REAL_ERL="$(resolve_executable "${CI_PIN_REAL_ERL:-erl}")"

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
export CI_PIN_LAUNCHER="$LAUNCHER" CI_PIN_RUN_ROOT="$RUN_ROOT" CI_PIN_OWNER="$OWNER"
export CI_PIN_SOURCE="$SOURCE_DIR" CI_PIN_BRANCH="$SOURCE_BRANCH" CI_PIN_SHA="$SOURCE_SHA"
export CI_PIN_MANIFEST="$SOURCE_STAGE" CI_PIN_REAL_REBAR3="$REBAR3"
export CI_PIN_REAL_ERL="$REAL_ERL" CI_PIN_REAL_ESCRIPT="$REAL_ESCRIPT"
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
        "$REAL_ESCRIPT" "$@" > "$LOG" 2>&1 || status=$?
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

write_dependency_term() {
    local config="$1" dep_url="$2" dep_sha="$3"
    python3 - "$config" "$dep_url" "$dep_sha" <<'PY'
from pathlib import Path
import sys
path = Path(sys.argv[1])
source = path.read_text()
old = '{deps, [{lfe, "2.2.2"}]}.\n'
new = ('{deps, [{lfe, "2.2.2"}, {config_dep, {git, "' + sys.argv[2] +
       '", {ref, "' + sys.argv[3] + '"}}}]}.\n')
assert source.count(old) == 1
path.write_text(source.replace(old, new, 1))
PY
}

write_project() {
    local dir="$1" order="$2" include_style="$3" cross_style="$4"
    local lfe_cross erl_cross
    mkdir -p "$dir/src" "$dir/z" "$dir/a" "$dir/include" "$dir/priv"
    if [ "$cross_style" = two-to-three ]; then
        lfe_cross="{d, 'CROSS'}"
        erl_cross=""
    else
        lfe_cross="{d, 'CROSS', lfe_base}"
        erl_cross=", {d, 'CROSS'}"
    fi
    local first second
    if [ "$order" = za ]; then first=z; second=a; else first=a; second=z; fi
    if [ "$include_style" = direct ]; then
        cat > "$dir/rebar.config" <<REBAR
{lfe_opts, [{i, "$first"}, {i, "$second"}, {i, "include"},
    {d, 'MODE', base}, $lfe_cross, debug_info]}.
{lfe_include_dirs, []}.
REBAR
    else
        cat > "$dir/rebar.config" <<REBAR
{lfe_opts, [{d, 'MODE', base}, $lfe_cross, debug_info]}.
{lfe_include_dirs, ["$first", "$second", "include"]}.
REBAR
    fi
    cat >> "$dir/rebar.config" <<REBAR
{plugins, [{rebar3_lfe, {git, "$LOCAL_GIT_URL", {ref, "$SOURCE_SHA"}}}]}.
{deps, [{lfe, "2.2.2"}]}.
{provider_hooks, [{pre, [{compile, {lfe, compile}}]}]}.
{erl_opts, [{d, 'FIRST', one}, {d, 'SECOND', two}, {i, "include"}$erl_cross]}.
{profiles, [
    {test, [{lfe_opts, [{d, 'MODE', test}, {d, 'CROSS', test_cross}, no_debug_info]}]},
    {custom, [{lfe_opts, [{d, 'MODE', custom}, {d, 'CROSS', custom_cross}, no_debug_info]}]},
    {alpha, [{lfe_opts, [{d, 'MODE', alpha}, {d, 'CROSS', alpha_cross}, debug_info]}]},
    {beta, [{lfe_opts, [{d, 'MODE', beta}, {d, 'CROSS', beta_cross}, no_debug_info]}]}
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
    cat > "$dir/z/unique-z.lfe" <<'HEADER'
(defmacro unique_z () 11)
HEADER
    cat > "$dir/a/unique-a.lfe" <<'HEADER'
(defmacro unique_a () 22)
HEADER
    cat > "$dir/src/probe.lfe" <<'LFE'
(defmodule probe (export (value 0) (unique_z_value 0) (unique_a_value 0)))
(include-file "select.lfe")
(include-file "unique-z.lfe")
(include-file "unique-a.lfe")
(defun value () (selected))
(defun unique_z_value () (unique_z))
(defun unique_a_value () (unique_a))
LFE
}
write_metadata_reader() {
    cat > "$RUN_ROOT/metadata.escript" <<'ESCRIPT'
#!/usr/bin/env escript
main([Beam, ModuleText, ExpectedFlag, ExpectedMode, CrossShape, ExpectedCrossValue, Extra]) ->
    Module = list_to_atom(ModuleText),
    Flag = list_to_atom(ExpectedFlag),
    Mode = list_to_atom(ExpectedMode),
    CrossValue = list_to_atom(ExpectedCrossValue),
    {ok, {Module, Chunks}} = beam_lib:chunks(Beam, [debug_info, compile_info]),
    {debug_info_v1, Backend, Opaque} = proplists:get_value(debug_info, Chunks),
    Result = Backend:debug_info(erlang_v1, Module, Opaque, []),
    {ok, {Module, [{compile_info, Info}]}} = beam_lib:chunks(Beam, [compile_info]),
    Options = proplists:get_value(options, Info),
    [Flag] = [Opt || Opt <- Options, Opt =:= debug_info orelse Opt =:= no_debug_info],
    [{d, 'FIRST', one}] = [Opt || Opt = {d, 'FIRST', _} <- Options],
    [{d, 'SECOND', two}] = [Opt || Opt = {d, 'SECOND', _} <- Options],
    [{d, 'MODE', Mode}] = [Opt || Opt = {d, 'MODE', _} <- Options],
    CrossOpts = [Opt || Opt <- Options, is_cross(Opt)],
    case CrossShape of
        "bare" -> [{d, 'CROSS'}] = CrossOpts;
        "valued" -> [{d, 'CROSS', CrossValue}] = CrossOpts
    end,
    case Extra of
        "none" -> ok;
        "script" -> [{d, 'SCRIPT', from_script}] = [Opt || Opt = {d, 'SCRIPT', _} <- Options]
    end,
    case Flag of
        debug_info -> {ok, Forms} = Result, true = Forms =/= [];
        no_debug_info -> {error, missing} = Result
    end,
    io:format("module=~p flag=~p mode=~p cross_shape=~s cross_value=~p backend=~p abstract=~p options=~tp~n",
        [Module, Flag, Mode, CrossShape, CrossValue, Backend, element(1, Result), Options]).
is_cross({d, 'CROSS'}) -> true;
is_cross({d, 'CROSS', _}) -> true;
is_cross(_) -> false.
ESCRIPT
    chmod +x "$RUN_ROOT/metadata.escript"
}
write_runtime_reader() {
    cat > "$RUN_ROOT/runtime.escript" <<'ESCRIPT'
#!/usr/bin/env escript
main([ProofPath, CandidateEbin, Checkout, RunRoot, SourceSha]) ->
    {ok, Binary} = file:read_file(ProofPath),
    Loaded = binary_to_term(Binary, [safe]),
    verify(rebar3_lfe, Loaded, CandidateEbin, Checkout, RunRoot),
    verify(r3lfe_prv_compile, Loaded, CandidateEbin, Checkout, RunRoot),
    verify(r3lfe_config, Loaded, CandidateEbin, Checkout, RunRoot),
    io:format("source=~ts all_three_modules=matched~n", [SourceSha]).
verify(Module, Loaded, CandidateEbin, Checkout, RunRoot) ->
    {Module, LoadedPath, LoadedMd5} = lists:keyfind(Module, 1, Loaded),
    {ok, {Module, LoadedFileMd5}} = beam_lib:md5(LoadedPath),
    {ok, {Module, CandidateMd5}} = beam_lib:md5(
        filename:join(CandidateEbin, atom_to_list(Module) ++ ".beam")),
    true = (LoadedMd5 =:= LoadedFileMd5),
    true = (LoadedMd5 =:= CandidateMd5),
    CheckoutBeam = filename:join([Checkout, "ebin", atom_to_list(Module) ++ ".beam"]),
    true = (filename:absname(LoadedPath) =:= filename:absname(CheckoutBeam)),
    true = within(LoadedPath, RunRoot),
    io:format("module=~p loaded=~ts checkout_source_and_candidate_md5=matched~n",
              [Module, LoadedPath]).
within(Path, Parent) ->
    AbsPath = filename:absname(Path),
    AbsParent = filename:absname(Parent),
    lists:prefix(AbsParent ++ "/", AbsPath).
ESCRIPT
    chmod +x "$RUN_ROOT/runtime.escript"
}

write_value_reader() {
    cat > "$RUN_ROOT/value.escript" <<'ESCRIPT'
#!/usr/bin/env escript
main([Path, ExpectedText]) ->
    {ok, Binary} = file:read_file(Path),
    Expected = list_to_integer(ExpectedText),
    Expected = binary_to_term(Binary, [safe]),
    io:format("value_exact=~p~n", [Expected]).
ESCRIPT
    chmod +x "$RUN_ROOT/value.escript"
}

assert_value() {
    local dir="$1" profile="$2" label="$3" expression="$4" expected="$5"
    local proof="$dir/$label-value.term" profile_args=() profile_names=() profile_csv
    if [ "$profile" != default ]; then
        read -r -a profile_names <<< "$profile"
        profile_csv="${profile// /,}"
        profile_args=(as "$profile_csv")
    fi
    if [ "$profile" = default ]; then
        CONFIG_E2E_VALUE="$proof" run_rebar "$dir" "$label-eval" lfe eval \
            "(: file write_file (: os getenv \"CONFIG_E2E_VALUE\") (: erlang term_to_binary $expression))"
    else
        CONFIG_E2E_VALUE="$proof" run_rebar "$dir" "$label-eval" \
            "${profile_args[@]}" lfe eval \
            "(: file write_file (: os getenv \"CONFIG_E2E_VALUE\") (: erlang term_to_binary $expression))"
    fi
    [ -f "$proof" ] || { echo "$label missing exact runtime value proof" >&2; return 1; }
    write_value_reader
    run_escript "$RUN_ROOT" "$label-value-proof" "$RUN_ROOT/value.escript" "$proof" "$expected"
}
assert_candidate_runtime() {
    local dir="$1" label="$2" profile="$3"
    local proof="$dir/$label-runtime-proof.term" profile_args=() gitdir checkout match_count=0
    if [ "$profile" != default ]; then
        local profile_names=() profile_csv
        read -r -a profile_names <<< "$profile"
        profile_csv="${profile// /,}"
        profile_args=(as "$profile_csv")
    fi
    if [ "$profile" = default ]; then
        CONFIG_E2E_PROOF="$proof" run_rebar "$dir" "$label-runtime-attribution" lfe eval \
            '(: file write_file (: os getenv "CONFIG_E2E_PROOF") (: erlang term_to_binary (list (tuple '\''rebar3_lfe (: code which '\''rebar3_lfe) (: rebar3_lfe module_info '\''md5)) (tuple '\''r3lfe_prv_compile (: code which '\''r3lfe_prv_compile) (: r3lfe_prv_compile module_info '\''md5)) (tuple '\''r3lfe_config (: code which '\''r3lfe_config) (: r3lfe_config module_info '\''md5)))))'
    else
        CONFIG_E2E_PROOF="$proof" run_rebar "$dir" "$label-runtime-attribution" \
            "${profile_args[@]}" lfe eval \
            '(: file write_file (: os getenv "CONFIG_E2E_PROOF") (: erlang term_to_binary (list (tuple '\''rebar3_lfe (: code which '\''rebar3_lfe) (: rebar3_lfe module_info '\''md5)) (tuple '\''r3lfe_prv_compile (: code which '\''r3lfe_prv_compile) (: r3lfe_prv_compile module_info '\''md5)) (tuple '\''r3lfe_config (: code which '\''r3lfe_config) (: r3lfe_config module_info '\''md5)))))'
    fi
    [ -f "$proof" ] || { echo "missing consumer runtime proof: $proof" >&2; return 1; }
    while IFS= read -r -d '' gitdir; do
        if [ "$(basename "$(dirname "$gitdir")")" = rebar3_lfe ]; then
            checkout="$(dirname "$gitdir")"
            match_count=$((match_count + 1))
        fi
    done < <(find "$dir/_build" -name .git -prune -print0 2>/dev/null)
    [ "$match_count" -eq 1 ] || {
        echo "$label expected one rebar3_lfe checkout, found $match_count" >&2; return 1;
    }
    [ "$(git -C "$checkout" rev-parse --verify HEAD^{commit})" = "$SOURCE_SHA" ] || {
        echo "$label plugin checkout has wrong source revision: $checkout" >&2; return 1;
    }
    [ -z "$(git -C "$checkout" status --porcelain=v1 --untracked-files=all)" ] || {
        echo "$label plugin checkout has dirty source: $checkout" >&2; return 1;
    }
    write_runtime_reader
    run_escript "$dir" "$label-runtime-proof-check" "$RUN_ROOT/runtime.escript" \
        "$proof" "$PLUGIN_EBIN" "$checkout" "$RUN_ROOT" "$SOURCE_SHA"
}

find_beam() {
    local dir="$1" module="$2" match_count=0 beam_path=""
    while IFS= read -r -d '' beam; do match_count=$((match_count + 1)); beam_path="$beam"; done < <(
        find "$dir/_build" -type f -path "*/lib/config_e2e/ebin/$module.beam" -print0
    )
    [ "$match_count" -eq 1 ] || {
        echo "expected one $module beam under $dir, found $match_count" >&2; return 1;
    }
    printf '%s\n' "$beam_path"
}

compile_and_check() {
    local dir="$1" profile="$2" value="$3" flag="$4" mode="$5"
    local cross_shape="$6" cross_value="$7" extra="$8" label="$9"
    local beam profile_names=() profile_args=() profile_csv native_profile_dir
    if [ "$profile" != default ]; then
        read -r -a profile_names <<< "$profile"
        profile_csv="${profile// /,}"
        profile_args=(as "$profile_csv")
    fi
    if [ "$profile" = default ]; then
        run_rebar "$dir" "$label-compile" compile
    else
        run_rebar "$dir" "$label-compile" "${profile_args[@]}" compile
    fi
    assert_value "$dir" "$profile" "$label-selected" '(probe:value)' "$value"
    assert_value "$dir" "$profile" "$label-first-root" '(probe:unique_z_value)' 11
    assert_value "$dir" "$profile" "$label-second-root" '(probe:unique_a_value)' 22
    beam="$(find_beam "$dir" probe)"
    if [ "$profile" != default ]; then
        local IFS=+
        native_profile_dir="${profile_names[*]}"
        case "$beam" in "$dir/_build/$native_profile_dir/"*) ;; *)
            echo "$label expected native output subtree _build/$native_profile_dir, got $beam" >&2; return 1;;
        esac
    fi
    write_metadata_reader
    run_escript "$RUN_ROOT" "$label-metadata" "$RUN_ROOT/metadata.escript" \
        "$beam" probe "$flag" "$mode" "$cross_shape" "$cross_value" "$extra"
    assert_candidate_runtime "$dir" "$label" "$profile"
}
mkdir -p "$RUN_ROOT/consumers"

DEFAULT="$RUN_ROOT/consumers/default"
write_project "$DEFAULT" za direct three-to-two
compile_and_check "$DEFAULT" default 901 debug_info base bare none none default-direct

REVERSE="$RUN_ROOT/consumers/reverse"
write_project "$REVERSE" az direct three-to-two
compile_and_check "$REVERSE" default 102 debug_info base bare none none reverse-direct

TEST_PROFILE="$RUN_ROOT/consumers/test-profile"
write_project "$TEST_PROFILE" za direct three-to-two
compile_and_check "$TEST_PROFILE" test 901 no_debug_info test bare none none test-profile

CUSTOM_PROFILE="$RUN_ROOT/consumers/custom-profile"
write_project "$CUSTOM_PROFILE" za include three-to-two
compile_and_check "$CUSTOM_PROFILE" custom 901 no_debug_info custom bare none none custom-profile

CROSS_TWO_TO_THREE="$RUN_ROOT/consumers/cross-two-to-three"
write_project "$CROSS_TWO_TO_THREE" za direct two-to-three
compile_and_check "$CROSS_TWO_TO_THREE" custom 901 no_debug_info custom valued custom_cross none cross-two-to-three

MULTI_AB="$RUN_ROOT/consumers/multi-alpha-beta"
write_project "$MULTI_AB" za direct three-to-two
compile_and_check "$MULTI_AB" 'alpha beta' 901 no_debug_info beta bare none none multi-alpha-beta

MULTI_BA="$RUN_ROOT/consumers/multi-beta-alpha"
write_project "$MULTI_BA" za direct three-to-two
compile_and_check "$MULTI_BA" 'beta alpha' 901 debug_info alpha bare none none multi-beta-alpha

# Script changes an evaluated profile bag, including colliding MODE/CROSS and
# the debug selector, before the host applies the named custom profile.
SCRIPT="$RUN_ROOT/consumers/script"
write_project "$SCRIPT" za direct three-to-two
cat > "$SCRIPT/rebar.config.script" <<'SCRIPT_TERM'
Profiles = proplists:get_value(profiles, CONFIG, []),
Scripted = [{lfe_opts, [{d, 'MODE', script_profile},
                        {d, 'CROSS', script_cross},
                        {d, 'SCRIPT', from_script}, debug_info]}],
NewProfiles = lists:keystore(custom, 1, Profiles, {custom, Scripted}),
Rest = lists:keydelete(profiles, 1, CONFIG),
lists:keystore(profiles, 1, Rest, {profiles, NewProfiles}).
SCRIPT_TERM
compile_and_check "$SCRIPT" custom 901 debug_info script_profile bare none script script-profile

# A real native per-app override supplies the effective option values.
OVERRIDE="$RUN_ROOT/consumers/override"
write_project "$OVERRIDE" za direct three-to-two
cat >> "$OVERRIDE/rebar.config" <<'OVERRIDE_TERM'
{overrides, [{override, config_e2e,
    [{lfe_opts, [{i, "z"}, {i, "a"}, {i, "include"},
                {d, 'MODE', override}, {d, 'CROSS', override_cross}, debug_info]}]}]}.
OVERRIDE_TERM
compile_and_check "$OVERRIDE" default 901 debug_info override bare none none native-override

# The mixed nested flow must preserve direct {i,...} and ordered lfe_include_dirs
# roots. Every root has a private macro that makes both roots necessary.
MIXED="$RUN_ROOT/consumers/mixed-include"
write_project "$MIXED" za include three-to-two
mkdir -p "$MIXED/src/nested"
cat > "$MIXED/src/nested/probe.lfe" <<'LFE'
(defmodule nested.probe (export (value 0) (unique_z_value 0) (unique_a_value 0)))
(include-file "select.lfe")
(include-file "unique-z.lfe")
(include-file "unique-a.lfe")
(defun value () (selected))
(defun unique_z_value () (unique_z))
(defun unique_a_value () (unique_a))
LFE
run_rebar "$MIXED" mixed-include-compile compile
assert_value "$MIXED" default mixed-nested-selected '(nested.probe:value)' 901
assert_value "$MIXED" default mixed-nested-first '(nested.probe:unique_z_value)' 11
assert_value "$MIXED" default mixed-nested-second '(nested.probe:unique_a_value)' 22
NESTED_BEAM="$MIXED/_build/default/lib/config_e2e/ebin/nested.probe.beam"
[ -f "$NESTED_BEAM" ] || { echo "mixed nested beam missing: $NESTED_BEAM" >&2; exit 1; }
write_metadata_reader
run_escript "$RUN_ROOT" mixed-nested-metadata "$RUN_ROOT/metadata.escript" \
    "$NESTED_BEAM" nested.probe debug_info base bare none none
assert_candidate_runtime "$MIXED" mixed-include default

# A second nested consumer proves the direct i path through the manual mixed
# flow independently of the lfe_include_dirs variant above.
MIXED_DIRECT="$RUN_ROOT/consumers/mixed-direct"
write_project "$MIXED_DIRECT" za direct three-to-two
mkdir -p "$MIXED_DIRECT/src/nested"
cp "$MIXED/src/nested/probe.lfe" "$MIXED_DIRECT/src/nested/probe.lfe"
run_rebar "$MIXED_DIRECT" mixed-direct-compile compile
assert_value "$MIXED_DIRECT" default mixed-direct-selected '(nested.probe:value)' 901
assert_value "$MIXED_DIRECT" default mixed-direct-first '(nested.probe:unique_z_value)' 11
assert_value "$MIXED_DIRECT" default mixed-direct-second '(nested.probe:unique_a_value)' 22
assert_candidate_runtime "$MIXED_DIRECT" mixed-direct default

# Construct an immutable, local Git application dependency with its own native
# rebar.config and relative include directory. All Git metadata stays in RUN_ROOT.
DEP_SOURCE="$RUN_ROOT/local-dependencies/config_dep-source"
DEP_BARE="$RUN_ROOT/local-dependencies/config_dep.git"
mkdir -p "$DEP_SOURCE/src" "$DEP_SOURCE/include" "$DEP_SOURCE/priv"
cat > "$DEP_SOURCE/rebar.config" <<'DEP_CONFIG'
{lfe_opts, [{i, "include"}, {d, 'MODE', dependency},
    {d, 'CROSS', dependency_lfe}, debug_info]}.
{erl_opts, [{d, 'FIRST', one}, {d, 'SECOND', two}, {i, "include"}, {d, 'CROSS'}]}.
{provider_hooks, [{pre, [{compile, {lfe, compile}}]}]}.
DEP_CONFIG
cat > "$DEP_SOURCE/src/config_dep.app.src" <<'DEP_APP'
{application, config_dep, [{vsn, "0.1.0"},
    {applications, [kernel, stdlib, lfe]}, {modules, [dep_probe]}]}.
DEP_APP
printf 'owned native dependency fixture\n' > "$DEP_SOURCE/priv/.keep"
cat > "$DEP_SOURCE/include/select.lfe" <<'DEP_HEADER'
(defmacro selected () 202)
DEP_HEADER
cat > "$DEP_SOURCE/src/dep_probe.lfe" <<'DEP_LFE'
(defmodule dep_probe (export (value 0)))
(include-file "select.lfe")
(defun value () (selected))
DEP_LFE
git -C "$DEP_SOURCE" init > "$RUN_ROOT/logs/dependency-git-init.log" 2>&1
git -C "$DEP_SOURCE" config user.name "Codex S01 Candidate"
git -C "$DEP_SOURCE" config user.email "codex-s01@example.invalid"
git -C "$DEP_SOURCE" add rebar.config src/config_dep.app.src src/dep_probe.lfe include/select.lfe priv/.keep
cat > "$RUN_ROOT/logs/dependency-commit.body" <<'COMMIT_BODY'
Add immutable S01 local dependency fixture

This native application has its own effective LFE options and relative include root.

Co-authored-by: Codex <noreply@openai.com>
Co-authored-by: Billo AI <ai-engineering@billo.systems>
COMMIT_BODY
git -C "$DEP_SOURCE" -c user.name="Codex S01 Candidate" -c user.email="codex-s01@example.invalid" \
    commit -F "$RUN_ROOT/logs/dependency-commit.body" \
    > "$RUN_ROOT/logs/dependency-git-commit.log" 2>&1
EXPECTED_TRAILERS="$(printf 'Co-authored-by: Codex <noreply@openai.com>\nCo-authored-by: Billo AI <ai-engineering@billo.systems>')"
ACTUAL_TRAILERS="$(git -C "$DEP_SOURCE" interpret-trailers --parse < <(git -C "$DEP_SOURCE" log -1 --format=%B))"
[ "$ACTUAL_TRAILERS" = "$EXPECTED_TRAILERS" ]
DEP_SHA="$(git -C "$DEP_SOURCE" rev-parse --verify HEAD^{commit})"
git clone --bare --no-hardlinks "$DEP_SOURCE" "$DEP_BARE" \
    > "$RUN_ROOT/logs/dependency-git-bare.log" 2>&1
run_escript "$RUN_ROOT" dependency-file-url "$CONFIG_HELPER" file-url "$DEP_BARE"
DEP_URL="$(sed -n '/^file:/p' "$LOG" | tail -n 1)"
[ -n "$DEP_URL" ] || { cat "$LOG" >&2; echo "dependency URL helper returned no URL" >&2; exit 1; }
[ "$(git --git-dir="$DEP_BARE" rev-parse --verify HEAD^{commit})" = "$DEP_SHA" ]

DEPENDENCY="$RUN_ROOT/consumers/dependency"
write_project "$DEPENDENCY" za direct three-to-two
cat > "$DEPENDENCY/include/select.lfe" <<'ROOT_HEADER'
(defmacro selected () 901)
ROOT_HEADER
write_dependency_term "$DEPENDENCY/rebar.config" "$DEP_URL" "$DEP_SHA"
run_rebar "$DEPENDENCY" dependency-native-compile compile
DEP_BEAM="$DEPENDENCY/_build/default/lib/config_dep/ebin/dep_probe.beam"
[ -f "$DEP_BEAM" ] || { echo "native Git dependency beam missing: $DEP_BEAM" >&2; exit 1; }
assert_value "$DEPENDENCY" default dependency-root-selected '(probe:value)' 901
write_metadata_reader
ROOT_DEP_BEAM="$(find_beam "$DEPENDENCY" probe)"
run_escript "$RUN_ROOT" dependency-root-metadata "$RUN_ROOT/metadata.escript" \
    "$ROOT_DEP_BEAM" probe debug_info base bare none none
CONFIG_E2E_VALUE="$DEPENDENCY/dep-value.term" run_rebar "$DEPENDENCY" dependency-eval \
    lfe eval '(: file write_file (: os getenv "CONFIG_E2E_VALUE") (: erlang term_to_binary (dep_probe:value)))'
write_value_reader
run_escript "$RUN_ROOT" dependency-value-proof "$RUN_ROOT/value.escript" \
    "$DEPENDENCY/dep-value.term" 202
write_metadata_reader
run_escript "$RUN_ROOT" dependency-metadata "$RUN_ROOT/metadata.escript" \
    "$DEP_BEAM" dep_probe debug_info dependency bare none none
assert_candidate_runtime "$DEPENDENCY" dependency-native default

# Rebuild from a cold root so the native override is independently observed.
DEPENDENCY_OVERRIDE="$RUN_ROOT/consumers/dependency-override"
write_project "$DEPENDENCY_OVERRIDE" za direct three-to-two
cat > "$DEPENDENCY_OVERRIDE/include/select.lfe" <<'ROOT_HEADER'
(defmacro selected () 901)
ROOT_HEADER
write_dependency_term "$DEPENDENCY_OVERRIDE/rebar.config" "$DEP_URL" "$DEP_SHA"
cat >> "$DEPENDENCY_OVERRIDE/rebar.config" <<'ROOT_CONFIG'
{overrides, [{override, config_dep,
    [{lfe_opts, [{i, "include"}, {d, 'MODE', dep_override},
                 {d, 'CROSS', dep_override_cross}, debug_info]}]}]}.
ROOT_CONFIG
run_rebar "$DEPENDENCY_OVERRIDE" dependency-override-native-compile compile
OVERRIDE_DEP_BEAM="$DEPENDENCY_OVERRIDE/_build/default/lib/config_dep/ebin/dep_probe.beam"
[ -f "$OVERRIDE_DEP_BEAM" ] || { echo "overridden dependency beam missing: $OVERRIDE_DEP_BEAM" >&2; exit 1; }
assert_value "$DEPENDENCY_OVERRIDE" default dependency-override-root '(probe:value)' 901
CONFIG_E2E_VALUE="$DEPENDENCY_OVERRIDE/dep-value.term" run_rebar "$DEPENDENCY_OVERRIDE" dependency-override-eval \
    lfe eval '(: file write_file (: os getenv "CONFIG_E2E_VALUE") (: erlang term_to_binary (dep_probe:value)))'
write_value_reader
run_escript "$RUN_ROOT" dependency-override-value-proof "$RUN_ROOT/value.escript" \
    "$DEPENDENCY_OVERRIDE/dep-value.term" 202
run_escript "$RUN_ROOT" dependency-override-metadata "$RUN_ROOT/metadata.escript" \
    "$OVERRIDE_DEP_BEAM" dep_probe debug_info dep_override bare none none
assert_candidate_runtime "$DEPENDENCY_OVERRIDE" dependency-override default

# Prove the local dependency ref and commit identity from its owned source copy.
[ "$(git -C "$DEP_SOURCE" rev-parse --verify HEAD^{commit})" = "$DEP_SHA" ]
[ -z "$(git -C "$DEP_SOURCE" status --porcelain=v1 --untracked-files=all)" ]
[ "$(git --git-dir="$DEP_BARE" rev-parse --verify HEAD^{commit})" = "$DEP_SHA" ]

while IFS= read -r -d '' link; do
    resolved="$(realpath "$link")"
    case "$resolved" in "$RUN_ROOT"/*) ;; *) echo "link escapes run root: $link -> $resolved" >&2; exit 1 ;; esac
done < <(find "$RUN_ROOT" -type l -print0)
[ "$(git -C "$SOURCE_DIR" rev-parse --verify HEAD^{commit})" = "$SOURCE_SHA" ]
[ "$(git -C "$SOURCE_DIR" branch --show-current)" = "$SOURCE_BRANCH" ]
[ -z "$(git -C "$SOURCE_DIR" status --porcelain=v1 --untracked-files=all)" ]
echo "all candidate-pinned compiler configuration consumers passed at $SOURCE_SHA"
echo "evidence=$RUN_ROOT"
