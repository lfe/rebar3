#!/usr/bin/env bash
# Build and exercise generated LFE projects from this exact local Git candidate.
set -euo pipefail

usage() {
    cat <<'USAGE'
usage: template_e2e.sh [all|list|lib|main|app|escript|release|versions|clean|format] [--keep-tmp]
USAGE
}

MODE="${1:-all}"
KEEP_TMP=0
if [ "${2:-}" = "--keep-tmp" ]; then KEEP_TMP=1; fi
if [ "$MODE" = "--keep-tmp" ]; then MODE=all; KEEP_TMP=1; fi
case "$MODE" in
    all|list|lib|main|app|escript|release|versions|clean|format) ;;
    -h|--help) usage; exit 0 ;;
    *) usage >&2; exit 2 ;;
esac

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)"
SOURCE_DIR="$(cd "$SCRIPT_DIR/../.." && pwd -P)"
REBAR3_INPUT="${REBAR3:-rebar3}"
if [[ "$REBAR3_INPUT" = */* ]]; then
    [ -x "$REBAR3_INPUT" ] || { echo "REBAR3 is not executable: $REBAR3_INPUT" >&2; exit 2; }
    REBAR3="$(cd "$(dirname "$REBAR3_INPUT")" && pwd -P)/$(basename "$REBAR3_INPUT")"
else
    REBAR3_PATH="$(command -v "$REBAR3_INPUT" || true)"
    [ -n "$REBAR3_PATH" ] || { echo "REBAR3 not found: $REBAR3_INPUT" >&2; exit 2; }
    REBAR3="$(cd "$(dirname "$REBAR3_PATH")" && pwd -P)/$(basename "$REBAR3_PATH")"
fi

SOURCE_BRANCH="$(git -C "$SOURCE_DIR" branch --show-current)"
SOURCE_HEAD="$(git -C "$SOURCE_DIR" rev-parse --verify HEAD^{commit})"
EXPECTED_REF="${CI_PIN_EXPECTED_REF:-$SOURCE_HEAD}"
[[ "$EXPECTED_REF" =~ ^[0-9a-f]{40}$ ]] || { echo "candidate ref must be a full 40-character SHA" >&2; exit 2; }
[ "$SOURCE_HEAD" = "$EXPECTED_REF" ] || {
    echo "candidate ref mismatch: source=$SOURCE_HEAD expected=$EXPECTED_REF" >&2
    exit 1
}
[ -z "$(git -C "$SOURCE_DIR" status --porcelain=v1 --untracked-files=all)" ] || {
    echo "candidate source checkout is not completely clean" >&2
    exit 1
}

TMP_PARENT="${TMPDIR:-/tmp}"
mkdir -p "$TMP_PARENT"
TMP_PARENT="$(cd "$TMP_PARENT" && pwd -P)"
RUN_ROOT="$(mktemp -d "$TMP_PARENT/rebar3-lfe-template.XXXXXXXX")"
RUN_ROOT="$(cd "$RUN_ROOT" && pwd -P)"
RUN_OWNER="codex-cc"
RUN_MARKER="owner=$RUN_OWNER"
printf '%s\npurpose=ci-pin-launch-v1\n' "$RUN_MARKER" > "$RUN_ROOT/OWNER"
mkdir -p "$RUN_ROOT/home" "$RUN_ROOT/tmp" "$RUN_ROOT/global-config" \
    "$RUN_ROOT/cache" "$RUN_ROOT/logs"
LOG_DIR="$RUN_ROOT/logs"
ATTEMPT=0
HELPER="$SCRIPT_DIR/template_config.escript"
LAUNCHER="$SCRIPT_DIR/ci_pin_launch.sh"
PLUGIN_SOURCE="$SOURCE_DIR"
SOURCE_HEAD_BEFORE="$SOURCE_HEAD"
SUCCESS=0
SOURCE_STAGE="$(mktemp "$RUN_ROOT/source-stage.XXXXXXXX")"

export CI_PIN_REAL_REBAR3="$REBAR3"
cat > "$RUN_ROOT/rebar3-fail-compile" <<'FAILWRAPPER'
#!/usr/bin/env bash
if [ "${CI_PIN_FAIL_COMPILE:-0}" = 1 ] && [ "$#" -eq 1 ] && [ "$1" = compile ]; then
    echo "injected child failure: compile returns 91" >&2
    exit 91
fi
exec "$CI_PIN_REAL_REBAR3" "$@"
FAILWRAPPER
chmod +x "$RUN_ROOT/rebar3-fail-compile"

cleanup() {
    local status=$?
    if [ "$SUCCESS" -eq 1 ] && [ "$status" -eq 0 ] && [ "$KEEP_TMP" -eq 0 ]; then
        [ ! -L "$RUN_ROOT" ] && [ "$(cd "$RUN_ROOT" && pwd -P)" = "$RUN_ROOT" ] && \
            [ "$(sed -n '1p' "$RUN_ROOT/OWNER")" = "$RUN_MARKER" ] && \
            [ "$(sed -n '2p' "$RUN_ROOT/OWNER")" = 'purpose=ci-pin-launch-v1' ] && \
            [ "$(wc -l < "$RUN_ROOT/OWNER" | tr -d ' ')" = 2 ] || {
            echo "refusing cleanup: scratch ownership marker changed at $RUN_ROOT" >&2
            exit 1
        }
        rm -rf "$RUN_ROOT"
    else
        echo "(template harness scratch retained at $RUN_ROOT)" >&2
    fi
}
trap cleanup EXIT

guard() {
    local cwd="$1"
    [ -d "$RUN_ROOT" ] && [ "$(cd "$RUN_ROOT" && pwd -P)" = "$RUN_ROOT" ] || {
        echo "scratch root is not a real owned directory" >&2; return 1;
    }
    [ -f "$RUN_ROOT/OWNER" ] && grep -qx "$RUN_MARKER" "$RUN_ROOT/OWNER" && \
        grep -qx 'purpose=ci-pin-launch-v1' "$RUN_ROOT/OWNER" || {
        echo "scratch ownership marker mismatch" >&2; return 1;
    }
    case "$cwd" in "$RUN_ROOT"|"$RUN_ROOT"/*) ;; *) echo "consumer cwd escapes owned scratch: $cwd" >&2; return 1 ;; esac
    [ -d "$cwd" ] && [ "$(cd "$cwd" && pwd -P)" = "$cwd" ] || {
        echo "consumer cwd is absent or resolves outside its declared path: $cwd" >&2; return 1;
    }
    [ "$(git -C "$SOURCE_DIR" rev-parse --verify HEAD^{commit})" = "$EXPECTED_REF" ] || {
        echo "candidate source revision changed before child launch" >&2; return 1;
    }
    [ -z "$(git -C "$SOURCE_DIR" status --porcelain=v1 --untracked-files=all)" ] || {
        echo "candidate source checkout changed before child launch" >&2; return 1;
    }
}

refresh_stage_manifest() {
    : > "$SOURCE_STAGE"
    {
        git -C "$SOURCE_DIR" diff --name-only HEAD
        git -C "$SOURCE_DIR" ls-files --others --exclude-standard
    } | LC_ALL=C sort -u | while IFS= read -r path; do
        [ -n "$path" ] || continue
        hash="$(shasum -a 256 "$SOURCE_DIR/$path" | awk '{print $1}')"
        printf '%s\t%s\n' "$hash" "$path" >> "$SOURCE_STAGE"
    done
}

new_log() {
    ATTEMPT=$((ATTEMPT + 1))
    LOG="$(mktemp "$LOG_DIR/$(printf '%03d' "$ATTEMPT")-$1.XXXXXXXX")"
}

run_rebar() {
    local cwd="$1" label="$2"
    shift 2
    guard "$cwd"
    refresh_stage_manifest
    new_log "$label"
    {
        printf 'cwd=%s\ncommand=%q' "$cwd" "$REBAR3"
        printf ' %q' "$@"
        printf '\n'
    } >> "$LOG"
    local status=0 source_branch
    source_branch="$(git -C "$SOURCE_DIR" branch --show-current)"
    CI_PIN_STREAM_OUTPUT=1 CI_PIN_PROOF_FILE="${PROOF_FILE:-}" bash "$LAUNCHER" "$RUN_ROOT" "$RUN_OWNER" "$SOURCE_DIR" \
        "$source_branch" "$SOURCE_HEAD" "$SOURCE_STAGE" "$cwd" "$label" -- "$REBAR3" "$@" \
        >> "$LOG" 2>&1 || status=$?
    echo "exit=$status" >> "$LOG"
    if [ "$status" -ne 0 ]; then echo "FAIL $label (exit $status; see $LOG)" >&2; cat "$LOG" >&2; return "$status"; fi
    echo "PASS $label (see $LOG)"
}

run_escript() {
    local cwd="$1" label="$2"
    shift 2
    guard "$cwd"
    refresh_stage_manifest
    new_log "$label"
    {
        printf 'cwd=%s\ncommand=escript' "$cwd"
        printf ' %q' "$@"
        printf '\n'
    } >> "$LOG"
    local status=0 source_branch escript_path
    source_branch="$(git -C "$SOURCE_DIR" branch --show-current)"
    escript_path="$(command -v escript)"
    CI_PIN_STREAM_OUTPUT=1 CI_PIN_PROOF_FILE="${PROOF_FILE:-}" bash "$LAUNCHER" "$RUN_ROOT" "$RUN_OWNER" "$SOURCE_DIR" \
        "$source_branch" "$SOURCE_HEAD" "$SOURCE_STAGE" "$cwd" "$label" -- "$escript_path" "$@" \
        >> "$LOG" 2>&1 || status=$?
    echo "exit=$status" >> "$LOG"
    if [ "$status" -ne 0 ]; then echo "FAIL $label (exit $status; see $LOG)" >&2; cat "$LOG" >&2; return "$status"; fi
    echo "PASS $label (see $LOG)"
}

assert_has() {
    local label="$1" file="$2" value="$3"
    grep -Fq "$value" "$file" || { echo "FAIL $label: missing '$value' in $file" >&2; cat "$file" >&2; return 1; }
    echo "PASS $label"
}

assert_regex() {
    local label="$1" file="$2" pattern="$3"
    grep -Eq "$pattern" "$file" || {
        echo "FAIL $label: expected output matching $pattern in $file" >&2
        cat "$file" >&2
        return 1
    }
    echo "PASS $label"
}

assert_file() {
    local label="$1" path="$2"
    [ -f "$path" ] || { echo "FAIL $label: missing $path" >&2; return 1; }
    echo "PASS $label"
}

check_tree_links() {
    local item resolved
    while IFS= read -r -d '' item; do
        resolved="$(realpath "$item")"
        case "$resolved" in
            "$RUN_ROOT"/*) ;;
            *) echo "FAIL symlink escapes owned run root: $item -> $resolved" >&2; return 1 ;;
        esac
    done < <(find "$RUN_ROOT" -type l -print0)
}

mkdir -p "$RUN_ROOT/candidate"
git clone --bare --no-hardlinks "$SOURCE_DIR" "$RUN_ROOT/candidate/rebar3 lfe.git" \
    > "$LOG_DIR/local-git-copy.log" 2>&1
git --git-dir="$RUN_ROOT/candidate/rebar3 lfe.git" rev-parse --verify HEAD^{commit} \
    >> "$LOG_DIR/local-git-copy.log" 2>&1
BARE_HEAD="$(git --git-dir="$RUN_ROOT/candidate/rebar3 lfe.git" rev-parse --verify HEAD^{commit})"
[ "$BARE_HEAD" = "$EXPECTED_REF" ] || { echo "local Git candidate copy has wrong HEAD" >&2; exit 1; }
git clone --no-hardlinks "$RUN_ROOT/candidate/rebar3 lfe.git" "$RUN_ROOT/candidate-build" \
    >> "$LOG_DIR/local-git-copy.log" 2>&1
git -C "$RUN_ROOT/candidate-build" checkout --detach "$EXPECTED_REF" \
    >> "$LOG_DIR/local-git-copy.log" 2>&1
BUILD_HEAD="$(git -C "$RUN_ROOT/candidate-build" rev-parse --verify HEAD^{commit})"
[ "$BUILD_HEAD" = "$EXPECTED_REF" ] || { echo "detached build copy has wrong HEAD" >&2; exit 1; }
PLUGIN_SOURCE="$RUN_ROOT/candidate-build"
for native_dir in include priv; do
    if [ ! -d "$PLUGIN_SOURCE/$native_dir" ]; then
        [ ! -e "$PLUGIN_SOURCE/$native_dir" ] && [ ! -L "$PLUGIN_SOURCE/$native_dir" ] || {
            echo "unexpected detached candidate $native_dir target: $PLUGIN_SOURCE/$native_dir" >&2; exit 1;
        }
        mkdir "$PLUGIN_SOURCE/$native_dir"
    fi
done
[ -z "$(git -C "$PLUGIN_SOURCE" status --porcelain=v1 --untracked-files=all)" ] || {
    echo "empty native include directory changed detached candidate source bytes" >&2; exit 1;
}
run_escript "$RUN_ROOT" local-git-url "$HELPER" file-url "$RUN_ROOT/candidate/rebar3 lfe.git"
LOCAL_GIT_URL="$(grep '^file://' "$LOG" | tail -n 1)"
[[ "$LOCAL_GIT_URL" = "file://$RUN_ROOT/candidate/rebar3%20lfe.git" ]] || {
    echo "file URL helper did not preserve path separators and escape the owned space path: $LOCAL_GIT_URL" >&2
    exit 1
}
git --git-dir="$RUN_ROOT/candidate/rebar3 lfe.git" rev-parse --verify "$EXPECTED_REF^{commit}" \
    > "$LOG_DIR/file-url-target.log" 2>&1
grep -qx "$EXPECTED_REF" "$LOG_DIR/file-url-target.log" || {
    echo "file URL path does not select the exact owned local Git candidate" >&2; exit 1;
}

PARSER_FIXTURE="$RUN_ROOT/parser fixture"
mkdir -p "$PARSER_FIXTURE"
cat > "$PARSER_FIXTURE/rebar.config" <<'CONFIG'
{plugins, [{unrelated_plugin, "~> 1.0"}]}.
{project_plugins, [{first_plugin, "~> 2.0"}, {rebar3_lfe, "~> 0.5"}, {last_plugin, "~> 3.0"}]}.
{provider_hooks, [{pre, [{compile, {lfe, compile}}]}]}.
CONFIG
run_escript "$PARSER_FIXTURE" parsed-rewrite-fixture "$HELPER" rewrite \
    "$PARSER_FIXTURE/rebar.config" "$LOCAL_GIT_URL" "$EXPECTED_REF"
run_escript "$PARSER_FIXTURE" parsed-fixture-terms "$HELPER" assert-fixture \
    "$PARSER_FIXTURE/rebar.config" "$LOCAL_GIT_URL" "$EXPECTED_REF"

if [ -n "${CI_PIN_HEX_CACHE_SEED:-}" ]; then
    CACHE_SEED="$(cd "$CI_PIN_HEX_CACHE_SEED" && pwd -P)"
    if [ -d "$CACHE_SEED/hex" ]; then CACHE_SEED="$CACHE_SEED/hex"; fi
    [ -d "$CACHE_SEED" ] || { echo "cache seed directory not found: $CI_PIN_HEX_CACHE_SEED" >&2; exit 2; }
    mkdir -p "$RUN_ROOT/cache/hex"
    cp -RL "$CACHE_SEED/." "$RUN_ROOT/cache/hex/"
    find "$RUN_ROOT/cache/hex" -type f \( -name 'rebar3_lfe-*.tar' -o -name 'rebar3_lfe-*.etag' \) -delete
fi

BUILD_CWD="$PLUGIN_SOURCE"
PROOF_FILE="$RUN_ROOT/plugin-proof.term"
EXPECTED_EBIN="$PLUGIN_SOURCE/_build/default/lib/rebar3_lfe/ebin"
EXPECTED_BOOTSTRAP_BEAM="$EXPECTED_EBIN/rebar3_lfe.beam"
EXPECTED_PROVIDER_BEAM="$EXPECTED_EBIN/r3lfe_prv_compile.beam"
run_rebar "$BUILD_CWD" candidate-compile compile
assert_file "candidate bootstrap beam built from detached candidate" "$EXPECTED_BOOTSTRAP_BEAM"
assert_file "candidate compile provider beam built from detached candidate" "$EXPECTED_PROVIDER_BEAM"

assert_plugin_checkout() {
    local consumer="$1" log_label="$2"
    local matches=() checkout
    while IFS= read -r -d '' checkout; do
        [ "$(basename "$(dirname "$checkout")")" = rebar3_lfe ] && matches+=("$(dirname "$checkout")")
    done < <(find "$consumer/_build" "$RUN_ROOT/global-config" "$RUN_ROOT/home" \
        -name .git -prune -print0 2>/dev/null || true)
    [ "${#matches[@]}" -eq 1 ] || {
        echo "FAIL $log_label: expected one plugin checkout, found ${#matches[@]}" >&2
        printf '%s\n' "${matches[@]}" >&2
        return 1
    }
    checkout="${matches[0]}"
    [ "$(git -C "$checkout" rev-parse --verify HEAD^{commit})" = "$EXPECTED_REF" ] || {
        echo "FAIL $log_label: fetched plugin HEAD mismatch at $checkout" >&2; return 1;
    }
    [ -z "$(git -C "$checkout" status --porcelain=v1 --untracked-files=all)" ] || {
        echo "FAIL $log_label: tracked plugin source differs from its candidate commit" >&2; return 1;
    }
    echo "$checkout"
}

verify_runtime_proof() {
    local consumer="$1" proof="$2" log_label="$3" checkout
    checkout="$(assert_plugin_checkout "$consumer" "$log_label")"
    run_escript "$consumer" "$log_label-runtime-proof" "$HELPER" verify-runtime \
        "$proof" "$EXPECTED_BOOTSTRAP_BEAM" "$EXPECTED_PROVIDER_BEAM" \
        "$EXPECTED_REF" "$RUN_ROOT" "$checkout"
    echo "PASS $log_label loaded bootstrap and compile provider from $checkout at $EXPECTED_REF; both MD5s matched detached candidate"
}

prepare_generated() {
    local project="$1" label="$2"
    run_escript "$project" "$label-rewrite-config" "$HELPER" rewrite \
        "$project/rebar.config" "$LOCAL_GIT_URL" "$EXPECTED_REF"
    run_escript "$project" "$label-assert-pin" "$HELPER" assert-pin \
        "$project/rebar.config" "$LOCAL_GIT_URL" "$EXPECTED_REF"
    prepare_owned_app_alias_dirs "$project"
}

prepare_owned_app_alias_dirs() {
    local project="$1" app_src app_root resolved directory
    while IFS= read -r -d '' app_src; do
        app_root="$(dirname "$(dirname "$app_src")")"
        case "$app_root" in
            "$RUN_ROOT"/*) ;;
            *) echo "generated application root escapes owned scratch: $app_root" >&2; return 1 ;;
        esac
        for directory in include priv; do
            if [ -L "$app_root/$directory" ]; then
                resolved="$(realpath "$app_root/$directory")" || {
                    echo "generated $directory link is broken: $app_root/$directory" >&2; return 1;
                }
                case "$resolved" in
                    "$RUN_ROOT"/*) continue ;;
                    *) echo "generated $directory link escapes owned scratch: $resolved" >&2; return 1 ;;
                esac
            fi
            if [ ! -d "$app_root/$directory" ]; then
                [ ! -e "$app_root/$directory" ] || {
                    echo "unexpected generated $directory target: $app_root/$directory" >&2; return 1;
                }
                mkdir "$app_root/$directory"
            fi
            [ ! -L "$app_root/$directory" ] || { echo "generated $directory directory is a symlink: $app_root/$directory" >&2; return 1; }
            resolved="$(cd "$app_root/$directory" && pwd -P)"
            case "$resolved" in
                "$RUN_ROOT"/*) ;;
                *) echo "generated $directory directory escapes owned scratch: $resolved" >&2; return 1 ;;
            esac
        done
    done < <(find "$project" -type f -name '*.app.src' -print0)
}

prepare_outer() {
    local project="$1" label="$2"
    run_escript "$project" "$label-rewrite-config" "$HELPER" rewrite \
        "$project/rebar.config" "$LOCAL_GIT_URL" "$EXPECTED_REF"
    run_escript "$project" "$label-assert-pin" "$HELPER" assert-pin \
        "$project/rebar.config" "$LOCAL_GIT_URL" "$EXPECTED_REF"
}

assert_candidate_runtime() {
    local consumer="$1" label="$2" proof
    shift 2
    proof="$RUN_ROOT/$label-proof.term"
    PROOF_FILE="$proof" run_rebar "$consumer" "$label-runtime-attribution" "$@" lfe eval \
        '(: file write_file (: os getenv "CI_PIN_PROOF_FILE") (: erlang term_to_binary (list (tuple '\''rebar3_lfe (: code which '\''rebar3_lfe) (: rebar3_lfe module_info '\''md5)) (tuple '\''r3lfe_prv_compile (: code which '\''r3lfe_prv_compile) (: r3lfe_prv_compile module_info '\''md5)))))'
    [ -f "$proof" ] || { echo "FAIL $label VM did not write attribution proof" >&2; return 1; }
    verify_runtime_proof "$consumer" "$proof" "$label-runtime-attribution" >/dev/null
}

capture_ref_state() {
    git -C "$SOURCE_DIR" rev-parse --verify HEAD^{commit} > "$RUN_ROOT/source-head-after.txt"
    [ "$(cat "$RUN_ROOT/source-head-after.txt")" = "$SOURCE_HEAD_BEFORE" ] || {
        echo "FAIL source HEAD changed during harness" >&2; return 1;
    }
    [ "$(git -C "$SOURCE_DIR" branch --show-current)" = "$SOURCE_BRANCH" ] || {
        echo "FAIL source branch changed during harness" >&2; return 1;
    }
    [ -z "$(git -C "$SOURCE_DIR" status --porcelain=v1 --untracked-files=all)" ] || {
        echo "FAIL source checkout changed during harness" >&2; return 1;
    }
    echo "PASS owned source branch, full SHA and clean bytes unchanged"
}

printf 'source=%s\nbranch=%s\nhead=%s\nexpected=%s\nrebar3=%s\n' \
    "$SOURCE_DIR" "$SOURCE_BRANCH" "$SOURCE_HEAD" "$EXPECTED_REF" "$REBAR3" \
    > "$RUN_ROOT/run-identity.txt"

run_list() {
    local project="$RUN_ROOT/consumers/list"
    mkdir -p "$project"
    cp "$SOURCE_DIR/priv/testing/rebar.config" "$project/rebar.config"
    prepare_outer "$project" list
    run_rebar "$project" template-list new
    for template in lfe-lib lfe-main lfe-app lfe-escript lfe-release; do
        assert_has "supported template listed: $template" "$LOG" "$template"
    done
    assert_candidate_runtime "$project" list
}

run_lib() {
    local parent="$RUN_ROOT/consumers/lib"
    local project="$parent/candidate_lib"
    mkdir -p "$parent"
    cp "$SOURCE_DIR/priv/testing/rebar.config" "$parent/rebar.config"
    prepare_outer "$parent" lib-outer
    run_rebar "$parent" lib-new new lfe-lib candidate_lib
    assert_candidate_runtime "$parent" lib-outer
    [ -f "$project/src/candidate_lib.lfe" ] && [ -f "$project/src/candidate_lib.app.src" ] || {
        echo "FAIL generated library is missing expected source/config" >&2; return 1;
    }
    prepare_generated "$project" lib
    run_rebar "$project" lib-compile compile
    [ -f "$project/_build/default/lib/candidate_lib/ebin/candidate_lib.beam" ] || {
        echo "FAIL generated library beam missing" >&2; return 1;
    }
    run_rebar "$project" lib-value lfe eval '(candidate_lib:my-fun)'
    assert_has "library API returns hello-world in fresh VM" "$LOG" "hello-world"
    assert_candidate_runtime "$project" lib
    if [ "${CI_PIN_SKIP_CONTROLS:-0}" != 1 ]; then run_negative_controls; fi
}

run_negative_controls() {
    local pin_log="$LOG_DIR/negative-pin.XXXXXXXX" ref_log="$LOG_DIR/negative-ref.XXXXXXXX"
    local child_log="$LOG_DIR/child91.XXXXXXXX" status=0 wrong_fixture="$RUN_ROOT/wrong-pin fixture"
    pin_log="$(mktemp "$pin_log")"
    ref_log="$(mktemp "$ref_log")"
    child_log="$(mktemp "$child_log")"
    mkdir -p "$wrong_fixture"
    cp "$PARSER_FIXTURE/rebar.config" "$wrong_fixture/rebar.config"
    run_escript "$wrong_fixture" wrong-pin-rewrite "$HELPER" rewrite \
        "$wrong_fixture/rebar.config" "$LOCAL_GIT_URL" 0000000000000000000000000000000000000000
    if run_escript "$wrong_fixture" wrong-pin-assert "$HELPER" assert-pin \
        "$wrong_fixture/rebar.config" "$LOCAL_GIT_URL" "$EXPECTED_REF" > "$pin_log" 2>&1; then
        echo "FAIL semantic mismatched-pin control unexpectedly succeeded" >&2
        cat "$pin_log" >&2
        return 1
    fi
    grep -q 'candidate plugin entries differ from expected local URL/ref' "$pin_log" || {
        echo "FAIL semantic mismatched-pin control lacked expected rejection" >&2
        cat "$pin_log" >&2
        return 1
    }
    echo "PASS parsed mismatched-pin control rejected by the exact config predicate"
    if CI_PIN_EXPECTED_REF=0000000000000000000000000000000000000000 \
        bash "$SCRIPT_DIR/$(basename "$0")" lib > "$ref_log" 2>&1; then
        echo "FAIL mismatched-ref control unexpectedly succeeded" >&2
        cat "$ref_log" >&2
        return 1
    fi
    grep -q 'candidate ref mismatch' "$ref_log" || {
        echo "FAIL mismatched-ref control lacked expected rejection" >&2
        cat "$ref_log" >&2
        return 1
    }
    echo "PASS mismatched-ref control rejected before consumer creation"
    if CI_PIN_SKIP_CONTROLS=1 CI_PIN_FAIL_COMPILE=1 \
        REBAR3="$RUN_ROOT/rebar3-fail-compile" \
        bash "$SCRIPT_DIR/$(basename "$0")" lib > "$child_log" 2>&1; then
        echo "FAIL injected child-failure control unexpectedly succeeded" >&2
        cat "$child_log" >&2
        return 1
    else
        status=$?
    fi
    [ "$status" -ne 0 ] && grep -q 'FAIL candidate-compile' "$child_log" && \
        ! grep -q 'all requested candidate-pinned template checks passed' "$child_log" || {
        echo "FAIL child-failure control did not fail closed" >&2
        cat "$child_log" >&2
        return 1
    }
    echo "PASS delegated compile exit 91 fails same lib mode without a success result"
}

run_main() {
    local parent="$RUN_ROOT/consumers/main"
    local project="$parent/candidate_main"
    mkdir -p "$parent"
    cp "$SOURCE_DIR/priv/testing/rebar.config" "$parent/rebar.config"
    prepare_outer "$parent" main-outer
    run_rebar "$parent" main-new new lfe-main candidate_main
    assert_candidate_runtime "$parent" main-outer
    assert_file "generated main script exists" "$project/scripts/main.lfe"
    prepare_generated "$project" main
    run_rebar "$project" main-run compile
    run_rebar "$project" main-execute lfe run -- 42
    assert_has "main template reports the actual executable and exact string argv" "$LOG" \
        "Running script '$REBAR3' with args [\"42\"] ..."
    assert_regex "main template emits generated hello-world result" "$LOG" "^'hello-world'$"
    assert_candidate_runtime "$project" main
}

run_app() {
    local parent="$RUN_ROOT/consumers/app"
    local project="$parent/candidate_app"
    mkdir -p "$parent"
    cp "$SOURCE_DIR/priv/testing/rebar.config" "$parent/rebar.config"
    prepare_outer "$parent" app-outer
    run_rebar "$parent" app-new new lfe-app candidate_app
    assert_candidate_runtime "$parent" app-outer
    assert_file "generated app server source exists" "$project/src/candidate_app.lfe"
    assert_file "generated app behavior source exists" "$project/src/candidate_app-app.lfe"
    assert_file "generated app supervisor source exists" "$project/src/candidate_app-sup.lfe"
    prepare_generated "$project" app
    run_rebar "$project" app-compile compile
    local ebin="$project/_build/default/lib/candidate_app/ebin"
    for module in candidate_app candidate_app-app candidate_app-sup; do
        assert_file "generated app beam $module" "$ebin/$module.beam"
    done
    run_escript "$project" app-resource-check "$HELPER" assert-app \
        "$ebin/candidate_app.app" "$ebin" candidate_app candidate_app-app candidate_app-sup
    assert_candidate_runtime "$project" app
}

run_escript_mode() {
    local parent="$RUN_ROOT/consumers/escript"
    local project="$parent/candidate_escript"
    mkdir -p "$parent"
    cp "$SOURCE_DIR/priv/testing/rebar.config" "$parent/rebar.config"
    prepare_outer "$parent" escript-outer
    run_rebar "$parent" escript-new new lfe-escript candidate_escript
    assert_candidate_runtime "$parent" escript-outer
    assert_file "generated escript source exists" "$project/src/candidate_escript.lfe"
    prepare_generated "$project" escript
    run_rebar "$project" escript-compile compile
    run_rebar "$project" escript-escriptize lfe escriptize
    run_rebar "$project" escript-run lfe run-escript -- 1 2 5
    assert_has "escript reports exact argument list" "$LOG" 'Got args: ("1" "2" "5")'
    assert_has "escript reports Answer 42" "$LOG" "Answer: 42"
    assert_candidate_runtime "$project" escript
}

run_release() {
    local parent="$RUN_ROOT/consumers/release"
    local project="$parent/candidate_release"
    mkdir -p "$parent"
    cp "$SOURCE_DIR/priv/testing/rebar.config" "$parent/rebar.config"
    prepare_outer "$parent" release-outer
    run_rebar "$parent" release-new new lfe-release candidate_release
    assert_candidate_runtime "$parent" release-outer
    assert_file "generated release source exists" "$project/apps/candidate_release/src/candidate_release.lfe"
    prepare_generated "$project" release
    run_rebar "$project" release-compile as prod compile
    run_rebar "$project" release-build as prod lfe release
    local release_launcher release_boot
    release_launcher="$(find "$project/_build/prod/rel" -type f -path '*/bin/candidate_release' -print -quit)"
    release_boot="$(find "$project/_build/prod/rel" -type f -name start.boot -print -quit)"
    [ -n "$release_launcher" ] && [ -x "$release_launcher" ] || {
        echo "FAIL release has no executable candidate_release launcher in effective output" >&2; return 1;
    }
    [ -n "$release_boot" ] || { echo "FAIL release has no start.boot artifact in effective output" >&2; return 1; }
    echo "PASS release artifacts: launcher=$release_launcher boot=$release_boot"
    assert_candidate_runtime "$project" release as prod
}

run_versions() {
    local parent="$RUN_ROOT/consumers/versions"
    local project
    project="$parent/candidate_versions"
    mkdir -p "$parent"
    cp "$SOURCE_DIR/priv/testing/rebar.config" "$parent/rebar.config"
    prepare_outer "$parent" versions-outer
    run_rebar "$parent" versions-new new lfe-lib candidate_versions
    assert_candidate_runtime "$parent" versions-outer
    prepare_generated "$project" versions
    run_rebar "$project" versions-provider lfe versions
    assert_regex "versions provider reports LFE row with version" "$LOG" '^  lfe +[0-9][^[:space:]]*$'
    assert_regex "versions provider reports OTP row with version" "$LOG" '^  erlang +[0-9][^[:space:]]*$'
    assert_regex "versions provider reports rebar3 row with version" "$LOG" '^  rebar3 +[0-9][^[:space:]]*$'
    assert_regex "versions provider reports candidate plugin row with version" "$LOG" '^  rebar3_lfe +[0-9][^[:space:]]*$'
    assert_candidate_runtime "$project" versions
}

run_clean() {
    local parent="$RUN_ROOT/consumers/clean"
    local project
    project="$parent/candidate_clean"
    mkdir -p "$parent"
    cp "$SOURCE_DIR/priv/testing/rebar.config" "$parent/rebar.config"
    prepare_outer "$parent" clean-outer
    run_rebar "$parent" clean-new new lfe-lib candidate_clean
    assert_candidate_runtime "$parent" clean-outer
    prepare_generated "$project" clean
    local source="$project/src/candidate_clean.lfe"
    local source_hash_before source_hash_after ebin="$project/_build/default/lib/candidate_clean/ebin"
    source_hash_before="$(shasum -a 256 "$source" | awk '{print $1}')"
    run_rebar "$project" clean-prerequisite compile
    [ -f "$ebin/candidate_clean.beam" ] || { echo "FAIL clean prerequisite produced no beam" >&2; return 1; }
    run_rebar "$project" clean-provider lfe clean
    [ ! -f "$ebin/candidate_clean.beam" ] || { echo "FAIL lfe clean left expected beam" >&2; return 1; }
    source_hash_after="$(shasum -a 256 "$source" | awk '{print $1}')"
    [ "$source_hash_before" = "$source_hash_after" ] || { echo "FAIL lfe clean changed source bytes" >&2; return 1; }
    echo "PASS clean removes generated beam and preserves source bytes"
    assert_candidate_runtime "$project" clean
}

run_format() {
    local formatter="$SCRIPT_DIR/format_e2e.sh"
    local formatter_copy="$RUN_ROOT/format-e2e.sh"
    cp "$formatter" "$formatter_copy"
    chmod +x "$formatter_copy"
    cat > "$RUN_ROOT/rebar3-guarded" <<'WRAPPER'
#!/usr/bin/env bash
set -euo pipefail
cwd="$(pwd -P)"
source_branch="$(git -C "$CI_PIN_SOURCE" branch --show-current)"
CI_PIN_STREAM_OUTPUT=1 exec bash "$CI_PIN_LAUNCHER" "$CI_PIN_RUN_ROOT" "$CI_PIN_OWNER" "$CI_PIN_SOURCE" \
    "$source_branch" "$CI_PIN_SHA" "$CI_PIN_MANIFEST" "$cwd" formatter-rebar3 -- "$CI_PIN_REAL_REBAR3" "$@"
WRAPPER
    cat > "$RUN_ROOT/escript-guarded" <<'WRAPPER'
#!/usr/bin/env bash
set -euo pipefail
cwd="$(pwd -P)"
source_branch="$(git -C "$CI_PIN_SOURCE" branch --show-current)"
exec bash "$CI_PIN_LAUNCHER" "$CI_PIN_RUN_ROOT" "$CI_PIN_OWNER" "$CI_PIN_SOURCE" \
    "$source_branch" "$CI_PIN_SHA" "$CI_PIN_MANIFEST" "$cwd" formatter-escript -- "$(command -v escript)" "$@"
WRAPPER
    chmod +x "$RUN_ROOT/rebar3-guarded" "$RUN_ROOT/escript-guarded"
    FORMAT_LOG="$LOG_DIR/formatter-assertions.log"
    guard "$RUN_ROOT"
    refresh_stage_manifest
    : > "$FORMAT_LOG"
    local status=0
    (cd "$RUN_ROOT" && env \
        CI_PIN_RUN_ROOT="$RUN_ROOT" CI_PIN_OWNER="$RUN_OWNER" CI_PIN_SOURCE="$SOURCE_DIR" \
        CI_PIN_SHA="$SOURCE_HEAD" CI_PIN_MANIFEST="$SOURCE_STAGE" CI_PIN_LAUNCHER="$LAUNCHER" \
        CI_PIN_REAL_REBAR3="$REBAR3" REBAR3="$RUN_ROOT/rebar3-guarded" \
        CI_PIN_ESCRIPT_WRAPPER="$RUN_ROOT/escript-guarded" CI_PIN_CONFIG_HELPER="$HELPER" \
        CI_PIN_LOCAL_GIT_URL="$LOCAL_GIT_URL" CI_PIN_LOCAL_REF="$EXPECTED_REF" \
        CI_PIN_E2E_ROOT="$RUN_ROOT/format-fixture" \
        bash "$formatter_copy" --keep-tmp) > "$FORMAT_LOG" 2>&1 || status=$?
    echo "exit=$status" >> "$FORMAT_LOG"
    [ "$status" -eq 0 ] || { echo "FAIL existing formatter e2e (exit $status; see $FORMAT_LOG)" >&2; cat "$FORMAT_LOG" >&2; return "$status"; }
    local assertion_count
    assertion_count="$(grep -c '  PASS  ' "$FORMAT_LOG" || true)"
    [ "$assertion_count" -eq 23 ] || {
        echo "FAIL formatter assertion population: expected 23, observed $assertion_count" >&2; cat "$FORMAT_LOG" >&2; return 1;
    }
    assert_candidate_runtime "$RUN_ROOT/format-fixture" format
    echo "PASS existing formatter e2e retained all 23 assertions"
}

run_mode() {
    case "$1" in
        list) run_list ;;
        lib) run_lib ;;
        main) run_main ;;
        app) run_app ;;
        escript) run_escript_mode ;;
        release) run_release ;;
        versions) run_versions ;;
        clean) run_clean ;;
        format) run_format ;;
    esac
}

if [ "$MODE" = all ]; then
    for selected in list lib main app escript release versions clean format; do run_mode "$selected"; done
else
    run_mode "$MODE"
fi

check_tree_links
capture_ref_state
SUCCESS=1
echo "all requested candidate-pinned template checks passed for $EXPECTED_REF"
echo "evidence=$RUN_ROOT"
