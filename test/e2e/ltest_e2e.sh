#!/usr/bin/env bash
# Candidate-pinned consumer checks for ltest status, selection, and populations.
# Required inputs are prepared library app roots; this script never builds in a
# source checkout and never changes a donor tree.
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_ROOT="$(cd "$SCRIPT_DIR/../.." && pwd)"
REBAR3="${REBAR3:-/opt/homebrew/bin/rebar3}"
ERL="${ERL:-/opt/homebrew/bin/erl}"
PLUGIN_EBIN="${PLUGIN_EBIN:?set to the committed plugin ebin copied into owned scratch}"
EXPECTED_SOURCE_BRANCH="${EXPECTED_SOURCE_BRANCH:?set to the checked-out implementation branch}"
EXPECTED_SOURCE_REVISION="${EXPECTED_SOURCE_REVISION:?set to the committed implementation revision}"
LTEST_014_ROOT="${LTEST_014_ROOT:?set to the prepared published 0.14.0 app root}"
LTEST_SELECTOR_ROOT="${LTEST_SELECTOR_ROOT:?set to the prepared selector-capable ltest app root}"
LTEST_013_ROOT="${LTEST_013_ROOT:?set to the prepared published 0.13.11 app root}"
LFE_APP_ROOT="${LFE_APP_ROOT:?set to the prepared LFE 2.2.2 app root}"
COLOR_014_ROOT="${COLOR_014_ROOT:?set to the prepared color 2.0.0 app root}"
COLOR_SELECTOR_ROOT="${COLOR_SELECTOR_ROOT:?set to the prepared candidate color app root}"
COLOR_013_ROOT="${COLOR_013_ROOT:?set to the prepared color 1.0.0 app root}"
LTEST_014_BEAM_SHA256="${LTEST_014_BEAM_SHA256:?set the published 0.14.0 ltest.beam SHA-256}"
LTEST_SELECTOR_BEAM_SHA256="${LTEST_SELECTOR_BEAM_SHA256:?set the selector candidate ltest.beam SHA-256}"
LTEST_013_BEAM_SHA256="${LTEST_013_BEAM_SHA256:?set the published 0.13.11 ltest.beam SHA-256}"

E2E_TMP="$(mktemp -d "${TMPDIR:-/private/tmp}/rebar3-lfe-ltest-e2e.XXXXXX")"
mkdir -p "$E2E_TMP/home" "$E2E_TMP/tmp" "$E2E_TMP/global" "$E2E_TMP/cache"
cleanup() { rm -rf "$E2E_TMP"; }
trap cleanup EXIT

OUT="$E2E_TMP/output.log"

fail() {
    printf '  FAIL  %s\n' "$*" >&2
    if [ -s "$OUT" ]; then cat "$OUT" >&2; fi
    exit 1
}
pass() { printf '  PASS  %s\n' "$*"; }

assert_source_identity() {
    local branch revision status
    branch="$(git -C "$REPO_ROOT" branch --show-current)"
    revision="$(git -C "$REPO_ROOT" rev-parse HEAD)"
    [ "$branch" = "$EXPECTED_SOURCE_BRANCH" ] || fail "source branch mismatch: $branch"
    [ "$revision" = "$EXPECTED_SOURCE_REVISION" ] || fail "source revision mismatch: $revision"
    status="$(git -C "$REPO_ROOT" status --porcelain)"
    [ -z "$status" ] || fail "source tree must be clean for final candidate-pinned checks"
}

assert_absolute_dir() {
    case "$1" in /*) ;; *) fail "input path must be absolute: $1" ;; esac
    [ -d "$1" ] || fail "input directory does not exist: $1"
}

assert_library_pin() {
    local name="$1" root="$2" expected="$3" actual
    assert_absolute_dir "$root"
    [ -f "$root/ebin/ltest.beam" ] || fail "$name has no ebin/ltest.beam"
    [ -f "$root/ebin/ltest.app" ] || fail "$name has no ebin/ltest.app"
    [ -f "$root/include/ltest-macros.lfe" ] || fail "$name has no ltest macro include"
    actual="$(shasum -a 256 "$root/ebin/ltest.beam" | awk '{print $1}')"
    [ "$actual" = "$expected" ] || fail "$name beam SHA-256 mismatch: $actual"
    printf '%s ltest.beam SHA-256 %s\n' "$name" "$actual"
}

assert_source_identity
assert_library_pin "ltest-0.14.0" "$LTEST_014_ROOT" "$LTEST_014_BEAM_SHA256"
assert_library_pin "ltest-selector-candidate" "$LTEST_SELECTOR_ROOT" "$LTEST_SELECTOR_BEAM_SHA256"
assert_library_pin "ltest-0.13.11" "$LTEST_013_ROOT" "$LTEST_013_BEAM_SHA256"
assert_absolute_dir "$LFE_APP_ROOT"
[ -f "$LFE_APP_ROOT/ebin/lfe.app" ] || fail "LFE input is not an app root"
assert_absolute_dir "$PLUGIN_EBIN"
case "$PLUGIN_EBIN" in "$REPO_ROOT"/*) fail "plugin beams must come from an owned scratch build, not the source checkout" ;; esac
[ -f "$PLUGIN_EBIN/r3lfe_prv_ltest.beam" ] || fail "scratch plugin input lacks r3lfe_prv_ltest.beam"

strip_ansi() { sed $'s/\033\\[[0-9;]*[[:alpha:]]//g' "$OUT"; }
assert_has() {
    local needle="$1"
    strip_ansi | grep -Fq -- "$needle" || fail "output does not contain: $needle"
}
assert_lacks() {
    local needle="$1"
    if [[ "$needle" == LTEST_E2E:* ]]; then
        if grep -Fq -- "$needle" "$MARKERS"; then fail "marker unexpectedly appeared: $needle"; fi
        return
    fi
    if strip_ansi | grep -Fq -- "$needle"; then fail "output unexpectedly contains: $needle"; fi
}
assert_count() {
    local expected="$1" needle="$2" actual
    actual="$(grep -F -c -- "$needle" "$MARKERS" || true)"
    [ "$actual" -eq "$expected" ] || fail "marker '$needle' appeared $actual times; expected $expected"
}
setup_consumer() {
    local name="$1" ltest_root="$2" color_root="$3" version="$4" dir
    dir="$E2E_TMP/$name"
    mkdir -p "$dir/src" "$dir/test" "$dir/_checkouts/rebar3_lfe/ebin" \
        "$dir/_checkouts/lfe" "$dir/_checkouts/ltest" "$dir/_checkouts/color"
    cp -R "$PLUGIN_EBIN/." "$dir/_checkouts/rebar3_lfe/ebin/"
    cp -R "$LFE_APP_ROOT/." "$dir/_checkouts/lfe/"
    cp -R "$ltest_root/." "$dir/_checkouts/ltest/"
    cp -R "$color_root/." "$dir/_checkouts/color/"
    cmp "$ltest_root/ebin/ltest.beam" "$dir/_checkouts/ltest/ebin/ltest.beam" ||
        fail "$name copied ltest beam differs from its pinned input"
    cmp "$PLUGIN_EBIN/r3lfe_prv_ltest.beam" \
        "$dir/_checkouts/rebar3_lfe/ebin/r3lfe_prv_ltest.beam" ||
        fail "$name consumer provider beam differs from the committed candidate"
    (
        cd "$dir"
        [ "$(pwd)" = "$dir" ] || fail "$name library-probe cwd guard failed"
        assert_source_identity
        export HOME="$E2E_TMP/home" TMPDIR="$E2E_TMP/tmp"
        export ERL_CRASH_DUMP="$E2E_TMP/erl_crash.dump"
        export ERL_LIBS="$dir/_checkouts"
        export E2E_EXPECTED_LTEST_BEAM="$dir/_checkouts/ltest/ebin/ltest.beam"
        unset ERL_AFLAGS ERL_ZFLAGS
        "$ERL" -noshell -pa "$dir/_checkouts/ltest/ebin" \
            -eval '
                {module, ltest} = code:ensure_loaded(ltest),
                Beam = code:which(ltest),
                Expected = os:getenv("E2E_EXPECTED_LTEST_BEAM"),
                Expected = Beam,
                {ok, {ltest, [{exports, Exports}]}} = beam_lib:chunks(Beam, [exports]),
                io:format("loaded_ltest_beam=~s~nexports=~p~n", [Beam, Exports]),
                halt(0).
            ' > "$OUT" 2>&1 || fail "$name ltest code:which probe failed"
    )
    assert_has "loaded_ltest_beam=$dir/_checkouts/ltest/ebin/ltest.beam"
    cat > "$dir/rebar.config" <<EOF
{plugins, [rebar3_lfe]}.
{deps, [{lfe, "2.2.2"}, {ltest, "$version"}]}.
{erl_opts, [{src_dirs, ["src", "test"]}]}.
EOF
    cat > "$dir/src/ltest_e2e.app.src" <<'EOF'
{application, ltest_e2e, [{vsn, "0.1.0"}, {modules, []}]}.
EOF
    cat > "$dir/test/e2e_unit_pass.lfe" <<'EOF'
(defmodule e2e_unit_pass (behaviour ltest-unit))
(include-lib "ltest/include/ltest-macros.lfe")
(deftest marker
  (ok (file:write_file (os:getenv "LTEST_E2E_MARKERS") "LTEST_E2E: unit-pass\n" '(append)))
  (is-equal 2 (+ 1 1)))
EOF
    cat > "$dir/test/e2e_unit_fail.lfe" <<'EOF'
(defmodule e2e_unit_fail (behaviour ltest-unit))
(include-lib "ltest/include/ltest-macros.lfe")
(deftest marker
  (ok (file:write_file (os:getenv "LTEST_E2E_MARKERS") "LTEST_E2E: unit-fail\n" '(append)))
  (is-equal 1 2))
EOF
    cat > "$dir/test/e2e_unit_skip.lfe" <<'EOF'
(defmodule e2e_unit_skip (behaviour ltest-unit) (export all))
(include-lib "ltest/include/ltest-macros.lfe")
(deftestskip marker
  (ok (file:write_file (os:getenv "LTEST_E2E_MARKERS") "LTEST_E2E: unit-skip-body-must-not-run\n" '(append)))
  (is 'true))
EOF
    cat > "$dir/test/e2e_system.lfe" <<'EOF'
(defmodule e2e_system (behaviour ltest-system))
(include-lib "ltest/include/ltest-macros.lfe")
(deftest marker
  (ok (file:write_file (os:getenv "LTEST_E2E_MARKERS") "LTEST_E2E: system\n" '(append)))
  (is 'true))
EOF
    cat > "$dir/test/e2e_integration.lfe" <<'EOF'
(defmodule e2e_integration (behaviour ltest-integration))
(include-lib "ltest/include/ltest-macros.lfe")
(deftest marker
  (ok (file:write_file (os:getenv "LTEST_E2E_MARKERS") "LTEST_E2E: integration\n" '(append)))
  (is 'true))
EOF
    printf '%s' "$dir"
}

run_in_consumer() {
    local dir="$1"; shift
    MARKERS="$dir/markers.log"
    : > "$MARKERS"
    (
        cd "$dir"
        [ "$(pwd)" = "$dir" ] || fail "consumer cwd guard failed"
        assert_source_identity
        export HOME="$E2E_TMP/home" TMPDIR="$E2E_TMP/tmp"
        export REBAR_GLOBAL_CONFIG_DIR="$E2E_TMP/global" REBAR_CACHE_DIR="$E2E_TMP/cache"
        export ERL_LIBS="$dir/_checkouts"
        export ERL_CRASH_DUMP="$E2E_TMP/erl_crash.dump"
        export LTEST_E2E_MARKERS="$MARKERS"
        unset ERL_AFLAGS ERL_ZFLAGS
        "$REBAR3" as test lfe ltest "$@" > "$OUT" 2>&1
    )
}

run_expect_failure() {
    local label="$1" dir="$2"; shift 2
    local status=0
    run_in_consumer "$dir" "$@" || status=$?
    [ "$status" -ne 0 ] || fail "$label unexpectedly returned success"
    pass "$label (exit $status)"
}

run_expect_success() {
    local label="$1" dir="$2"; shift 2
    run_in_consumer "$dir" "$@" || fail "$label failed"
    pass "$label"
}

check_ordinary_results() {
    local name="$1" root="$2" color="$3" version="$4" dir
    dir="$(setup_consumer "$name-unit-pass" "$root" "$color" "$version")"
    rm "$dir/test/e2e_unit_fail.lfe" "$dir/test/e2e_unit_skip.lfe" \
        "$dir/test/e2e_system.lfe" "$dir/test/e2e_integration.lfe"
    run_expect_success "$name isolated passing unit population" "$dir"
    assert_count 1 'LTEST_E2E: unit-pass'
    assert_lacks 'LTEST_E2E: unit-fail'
    assert_has 'Passed: 1'
    assert_has 'Tests: 1'

    dir="$(setup_consumer "$name-unit-skip" "$root" "$color" "$version")"
    rm "$dir/test/e2e_unit_pass.lfe" "$dir/test/e2e_unit_fail.lfe" \
        "$dir/test/e2e_system.lfe" "$dir/test/e2e_integration.lfe"
    run_expect_success "$name isolated skipped unit population" "$dir"
    assert_lacks 'LTEST_E2E: unit-skip-body-must-not-run'
    assert_has 'Skipped: 1'
    assert_has 'Tests: 1'

    dir="$(setup_consumer "$name-unit-fail" "$root" "$color" "$version")"
    rm "$dir/test/e2e_unit_pass.lfe" "$dir/test/e2e_unit_skip.lfe" \
        "$dir/test/e2e_system.lfe" "$dir/test/e2e_integration.lfe"
    run_expect_failure "$name isolated failing unit population" "$dir"
    assert_count 1 'LTEST_E2E: unit-fail'
    assert_has 'Failed: 1'
    assert_has 'Tests: 1'

    dir="$(setup_consumer "$name" "$root" "$color" "$version")"
    run_expect_failure "$name default unit population includes pass/fail/skip" "$dir"
    assert_count 1 'LTEST_E2E: unit-pass'
    assert_count 1 'LTEST_E2E: unit-fail'
    assert_lacks 'LTEST_E2E: unit-skip-body-must-not-run'
    assert_has 'Passed: 1'
    assert_has 'Skipped: 1'
    assert_has 'Failed: 1'
    assert_has 'Tests: 3'

    run_expect_failure "$name all groups execute exact unit/system/integration identities" "$dir" --test-type=all
    assert_count 1 'LTEST_E2E: unit-pass'
    assert_count 1 'LTEST_E2E: unit-fail'
    assert_count 1 'LTEST_E2E: system'
    assert_count 1 'LTEST_E2E: integration'
    assert_lacks 'LTEST_E2E: unit-skip-body-must-not-run'
    assert_has 'Failed: 1'
    assert_has 'Tests: 3'
    assert_has 'Tests: 1'
}

check_selector_candidate() {
    local dir
    dir="$(setup_consumer selector-candidate "$LTEST_SELECTOR_ROOT" "$COLOR_SELECTOR_ROOT" "0.14.0")"
    run_expect_success "candidate --module selects only its passing module" "$dir" --module=e2e_unit_pass
    assert_count 1 'LTEST_E2E: unit-pass'
    assert_lacks 'LTEST_E2E: unit-fail'
    assert_lacks 'LTEST_E2E: system'

    run_expect_success "candidate --suite is a module alias" "$dir" --suite=e2e_unit_pass
    assert_count 1 'LTEST_E2E: unit-pass'
    assert_lacks 'LTEST_E2E: unit-fail'

    run_expect_failure "candidate selected failing module preserves nonzero status" "$dir" --module=e2e_unit_fail
    assert_count 1 'LTEST_E2E: unit-fail'
    assert_lacks 'LTEST_E2E: unit-pass'

    for spec in \
        'unknown module|--module=missing_module' \
        'empty module|--module=' \
        'empty suite|--suite=' \
        'conflicting aliases|--module=e2e_unit_pass --suite=e2e_unit_fail' \
        'known unsupported function selector|--test=marker' \
        'missing unsupported function selector|--test=missing_function' \
        'empty unsupported function selector|--test='; do
        local label args status
        label="${spec%%|*}"
        args="${spec#*|}"
        status=0
        # Intentionally word-split only these fixed test vectors.
        run_in_consumer "$dir" $args || status=$?
        [ "$status" -ne 0 ] || fail "candidate $label unexpectedly succeeded"
        assert_lacks 'LTEST_E2E:'
        pass "candidate rejects $label before tests (exit $status)"
    done

    run_expect_failure "candidate all-groups preserves unit failure and exact markers" "$dir" --test-type=all
    assert_count 1 'LTEST_E2E: unit-pass'
    assert_count 1 'LTEST_E2E: unit-fail'
    assert_count 1 'LTEST_E2E: system'
    assert_count 1 'LTEST_E2E: integration'
    assert_lacks 'LTEST_E2E: unit-skip-body-must-not-run'
    assert_has 'Failed: 1'
}

check_invalid_test_type() {
    local name="$1" root="$2" color="$3" version="$4" dir status=0
    dir="$(setup_consumer "$name-invalid-test-type" "$root" "$color" "$version")"
    run_in_consumer "$dir" --test-type=bogus || status=$?
    [ "$status" -ne 0 ] || fail "$name accepted an invalid test type"
    assert_has 'Unknown test type'
    assert_lacks 'LTEST_E2E:'
    pass "$name rejects invalid test type before marker execution (exit $status)"
}

check_unsupported_library() {
    local name="$1" root="$2" color="$3" version="$4" dir
    dir="$(setup_consumer "$name" "$root" "$color" "$version")"
    local requests
    if [ "$name" = "published-0.14.0" ]; then
        requests=("--module=e2e_unit_pass" "--suite=e2e_unit_pass" "--test=marker" "--test=")
    else
        requests=("" "--module=e2e_unit_pass" "--suite=e2e_unit_pass" "--test=marker")
    fi
    for args in "${requests[@]}"; do
        local status=0
        # The empty vector exercises the ordinary run; nonempty vectors are fixed CLI options.
        if [ -n "$args" ]; then run_in_consumer "$dir" $args || status=$?
        else run_in_consumer "$dir" || status=$?
        fi
        [ "$status" -ne 0 ] || fail "$name request '$args' unexpectedly succeeded"
        assert_lacks 'LTEST_E2E:'
        if [ "$name" = "published-0.14.0" ]; then
            if [ "$args" = "" ]; then assert_has 'Tests:'
            elif [ "$args" = '--test=marker' ]; then assert_has 'function selection is unsupported'
            else assert_has 'published ltest 0.14.0 supports ordinary runs but not selectors'
            fi
        else
            assert_has 'ltest 0.14.0 or newer is required'
        fi
        pass "$name rejects '$args' before marker execution (exit $status)"
    done
}

check_ordinary_results "published-0.14.0" "$LTEST_014_ROOT" "$COLOR_014_ROOT" "0.14.0"
check_ordinary_results "selector-candidate" "$LTEST_SELECTOR_ROOT" "$COLOR_SELECTOR_ROOT" "0.14.0"
check_selector_candidate
check_invalid_test_type "published-0.14.0" "$LTEST_014_ROOT" "$COLOR_014_ROOT" "0.14.0"
check_invalid_test_type "selector-candidate" "$LTEST_SELECTOR_ROOT" "$COLOR_SELECTOR_ROOT" "0.14.0"
check_unsupported_library "published-0.14.0" "$LTEST_014_ROOT" "$COLOR_014_ROOT" "0.14.0"
check_unsupported_library "published-0.13.11" "$LTEST_013_ROOT" "$COLOR_013_ROOT" "0.13.11"

printf 'ltest E2E complete: source %s at %s\n' "$EXPECTED_SOURCE_BRANCH" "$EXPECTED_SOURCE_REVISION"
