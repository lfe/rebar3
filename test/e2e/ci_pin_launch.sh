#!/usr/bin/env bash
# Fail-closed owner/source/environment launcher for the CI candidate harness.
set -euo pipefail

usage() {
    echo "usage: ci_pin_launch.sh RUN_ROOT OWNER SOURCE_DIR BRANCH FULL_SHA STAGE_MANIFEST CWD LOG_LABEL -- EXECUTABLE [ARGS...]" >&2
    exit 2
}
[ "$#" -ge 10 ] || usage
RUN_ROOT_INPUT="$1"; OWNER="$2"; SOURCE_DIR_INPUT="$3"; BRANCH="$4"
EXPECTED_SHA="$5"; MANIFEST="$6"; CWD_INPUT="$7"; LOG_LABEL="$8"
shift 8
[ "$1" = -- ] || usage
shift
[ "$#" -ge 1 ] || usage
EXECUTABLE_INPUT="$1"
shift

case "$RUN_ROOT_INPUT" in /*) ;; *) echo "run root must be absolute" >&2; exit 2 ;; esac
case "$SOURCE_DIR_INPUT" in /*) ;; *) echo "source directory must be absolute" >&2; exit 2 ;; esac
case "$CWD_INPUT" in /*) ;; *) echo "cwd must be absolute" >&2; exit 2 ;; esac
case "$MANIFEST" in /*) ;; *) echo "stage manifest must be absolute" >&2; exit 2 ;; esac
case "$EXPECTED_SHA" in [0-9a-f][0-9a-f][0-9a-f][0-9a-f]*) ;; *) echo "expected ref must be a full SHA" >&2; exit 2 ;; esac
[ "${#EXPECTED_SHA}" -eq 40 ] || { echo "expected ref must be a full 40-character SHA" >&2; exit 2; }
[ -n "$OWNER" ] && [ -n "$LOG_LABEL" ] || usage
[[ "$LOG_LABEL" =~ ^[A-Za-z0-9._-]+$ ]] || { echo "log label must be a simple basename" >&2; exit 2; }
[ "$LOG_LABEL" != . ] && [ "$LOG_LABEL" != .. ] || { echo "invalid log label" >&2; exit 2; }

RUN_ROOT="$(cd "$RUN_ROOT_INPUT" && pwd -P)"
SOURCE_DIR="$(cd "$SOURCE_DIR_INPUT" && pwd -P)"
[ "$RUN_ROOT" = "$RUN_ROOT_INPUT" ] || { echo "run root must already be physical" >&2; exit 1; }
[ "$SOURCE_DIR" = "$SOURCE_DIR_INPUT" ] || { echo "source directory must already be physical" >&2; exit 1; }
[ -f "$RUN_ROOT/OWNER" ] || { echo "owned scratch marker is missing" >&2; exit 1; }
grep -qx "owner=$OWNER" "$RUN_ROOT/OWNER" || { echo "owned scratch marker has wrong owner" >&2; exit 1; }
grep -qx "purpose=ci-pin-launch-v1" "$RUN_ROOT/OWNER" || { echo "owned scratch marker has wrong purpose" >&2; exit 1; }
case "$CWD_INPUT" in "$RUN_ROOT"|"$RUN_ROOT"/*) ;; *) echo "cwd escapes owned scratch: $CWD_INPUT" >&2; exit 1 ;; esac
[ -d "$CWD_INPUT" ] || { echo "cwd does not exist: $CWD_INPUT" >&2; exit 1; }
CWD="$(cd "$CWD_INPUT" && pwd -P)"
case "$CWD" in "$RUN_ROOT"|"$RUN_ROOT"/*) ;; *) echo "resolved cwd escapes owned scratch: $CWD" >&2; exit 1 ;; esac
[ "$CWD" = "$CWD_INPUT" ] || { echo "cwd resolves through a symlink: $CWD_INPUT -> $CWD" >&2; exit 1; }

# A marked path is still unsafe if it is located in a known repository
# worktree. Resolve all worktrees from the source repository's read-only Git
# metadata, then reject a run root or consumer cwd inside any of them.
WORKTREE_PORCELAIN="$(git -C "$SOURCE_DIR" worktree list --porcelain)" || {
    echo "cannot read Git worktree list" >&2; exit 1;
}
while IFS= read -r line; do
    case "$line" in
        "worktree "*) worktree="${line#worktree }" ;;
        *) continue ;;
    esac
    [ -n "$worktree" ] || { echo "empty worktree path in Git metadata" >&2; exit 1; }
    if [ -d "$worktree" ]; then worktree="$(cd "$worktree" && pwd -P)"; fi
    case "$RUN_ROOT/" in "$worktree/"*) echo "run root is inside Git worktree: $worktree" >&2; exit 1 ;; esac
    case "$CWD/" in "$worktree/"*) echo "consumer cwd is inside Git worktree: $worktree" >&2; exit 1 ;; esac
done <<< "$WORKTREE_PORCELAIN"

[ "$(git -C "$SOURCE_DIR" branch --show-current)" = "$BRANCH" ] || {
    echo "source branch mismatch" >&2; exit 1;
}
[ "$(git -C "$SOURCE_DIR" rev-parse --verify HEAD^{commit})" = "$EXPECTED_SHA" ] || {
    echo "source revision mismatch" >&2; exit 1;
}

case "$MANIFEST" in "$RUN_ROOT"/*) ;; *) echo "stage manifest escapes owned scratch" >&2; exit 1 ;; esac
[ -f "$MANIFEST" ] && [ ! -L "$MANIFEST" ] || { echo "stage manifest must be a regular owned file" >&2; exit 1; }
MANIFEST_REAL="$(realpath "$MANIFEST")"
case "$MANIFEST_REAL" in "$RUN_ROOT"/*) ;; *) echo "resolved stage manifest escapes owned scratch" >&2; exit 1 ;; esac

# Verify private path targets before reading the manifest or creating a log.
# Existing paths are allowed only when they are real, physical descendants of
# this owned root.
for private_path in home tmp global-config cache logs; do
    target="$RUN_ROOT/$private_path"
    if [ -L "$target" ]; then echo "private path is a symlink: $target" >&2; exit 1; fi
    if [ -e "$target" ]; then
        resolved="$(cd "$target" && pwd -P)"
        case "$resolved" in "$RUN_ROOT"/*) ;; *) echo "private path escapes owned scratch: $target -> $resolved" >&2; exit 1 ;; esac
    fi
done

# Check every resolved symlink, including all nested candidate/consumer
# `_build` trees and any already-created private directory.
while IFS= read -r -d '' link; do
    target="$(realpath "$link")" || { echo "broken symlink in owned output tree: $link" >&2; exit 1; }
    case "$target" in "$RUN_ROOT"/*) ;; *) echo "symlink escapes owned scratch: $link -> $target" >&2; exit 1 ;; esac
done < <(find "$RUN_ROOT" -type l -print0)

# The manifest is a complete list of current modified/untracked source files and
# their SHA-256 bytes. It also makes an in-progress dirty implementation an
# explicit stage rather than treating it as the committed candidate.
[ -f "$MANIFEST" ] || { echo "stage manifest is missing" >&2; exit 1; }
EXPECTED_PATHS="$RUN_ROOT/expected-source-paths.txt"
ACTUAL_PATHS="$RUN_ROOT/actual-source-paths.txt"
awk -F '\t' 'NF == 2 { print $2 } NF != 2 { exit 2 }' "$MANIFEST" | LC_ALL=C sort > "$EXPECTED_PATHS" || {
    echo "stage manifest is malformed" >&2; exit 1;
}
[ "$(wc -l < "$EXPECTED_PATHS" | tr -d ' ')" -eq "$(wc -l < "$MANIFEST" | tr -d ' ')" ] || {
    echo "stage manifest has malformed rows" >&2; exit 1;
}
{
    git -C "$SOURCE_DIR" diff --name-only HEAD
    git -C "$SOURCE_DIR" ls-files --others --exclude-standard
} | LC_ALL=C sort -u > "$ACTUAL_PATHS"
diff -u "$EXPECTED_PATHS" "$ACTUAL_PATHS" >/dev/null || {
    echo "stage manifest path population differs from source dirty population" >&2; exit 1;
}
while IFS=$'\t' read -r expected_hash path; do
    [ -n "$path" ] && [ -f "$SOURCE_DIR/$path" ] || { echo "manifest source file missing: $path" >&2; exit 1; }
    case "$path" in
        Makefile|.github/workflows/ci.yml|priv/testing/rebar.config|priv/testing/rebar.config.script|test/e2e/template_e2e.sh|test/e2e/template_config.escript|test/e2e/ci_pin_launch.sh|test/e2e/format_e2e.sh) ;;
        *) echo "stage manifest includes non-allowlisted path: $path" >&2; exit 1 ;;
    esac
    file_real="$(realpath "$SOURCE_DIR/$path")"
    case "$file_real" in "$SOURCE_DIR"/*) ;; *) echo "manifest file escapes source tree: $path" >&2; exit 1 ;; esac
    actual_hash="$(shasum -a 256 "$SOURCE_DIR/$path" | awk '{print $1}')"
    [ "$actual_hash" = "$expected_hash" ] || { echo "stage bytes changed: $path" >&2; exit 1; }
done < "$MANIFEST"

if [[ "$EXECUTABLE_INPUT" = */* ]]; then
    [ -x "$EXECUTABLE_INPUT" ] || { echo "executable is not executable: $EXECUTABLE_INPUT" >&2; exit 2; }
    EXECUTABLE="$(cd "$(dirname "$EXECUTABLE_INPUT")" && pwd -P)/$(basename "$EXECUTABLE_INPUT")"
else
    EXECUTABLE_PATH="$(command -v "$EXECUTABLE_INPUT" || true)"
    [ -n "$EXECUTABLE_PATH" ] || { echo "executable not found: $EXECUTABLE_INPUT" >&2; exit 2; }
    EXECUTABLE="$(cd "$(dirname "$EXECUTABLE_PATH")" && pwd -P)/$(basename "$EXECUTABLE_PATH")"
fi
case "$EXECUTABLE" in /*) ;; *) echo "resolved executable is not absolute" >&2; exit 2 ;; esac

mkdir -p "$RUN_ROOT/logs" "$RUN_ROOT/home" "$RUN_ROOT/tmp" \
    "$RUN_ROOT/global-config" "$RUN_ROOT/cache"
LOG="$(mktemp "$RUN_ROOT/logs/${LOG_LABEL}.XXXXXXXX")"
LOG_REAL="$(realpath "$LOG")"
case "$LOG_REAL" in "$RUN_ROOT"/*) ;; *) echo "raw log escaped owned scratch" >&2; exit 1 ;; esac
CRASH_DUMP="$RUN_ROOT/${LOG_LABEL}-$$.crash.dump"
case "$CRASH_DUMP" in "$RUN_ROOT"/*) ;; *) echo "crash dump escaped owned scratch" >&2; exit 1 ;; esac
{
    printf 'owner=%s\nrun_root=%s\ncwd=%s\nsource=%s\nbranch=%s\nsource_sha=%s\n' \
        "$OWNER" "$RUN_ROOT" "$CWD" "$SOURCE_DIR" "$BRANCH" "$EXPECTED_SHA"
    printf 'executable=%s\nhome=%s\ntmpdir=%s\nglobal_config=%s\ncache=%s\ncrash_dump=%s\n' \
        "$EXECUTABLE" "$RUN_ROOT/home" "$RUN_ROOT/tmp" \
        "$RUN_ROOT/global-config" "$RUN_ROOT/cache" "$CRASH_DUMP"
    printf 'command=%q' "$EXECUTABLE"
    printf ' %q' "$@"
    printf '\n'
} > "$LOG"

status=0
(cd "$CWD" && env -u ERL_FLAGS -u ERL_AFLAGS -u ERL_ZFLAGS -u ERL_LIBS \
    -u ESCRIPT_EMULATOR -u REBAR_PROFILE \
    HOME="$RUN_ROOT/home" TMPDIR="$RUN_ROOT/tmp" \
    REBAR_GLOBAL_CONFIG_DIR="$RUN_ROOT/global-config" \
    REBAR_CACHE_DIR="$RUN_ROOT/cache" ERL_CRASH_DUMP="$CRASH_DUMP" \
    "$EXECUTABLE" "$@") >> "$LOG" 2>&1 || status=$?
printf 'exit=%s\n' "$status" >> "$LOG"
echo "log=$LOG"
if [ "$status" -ne 0 ]; then
    echo "child exit=$status; raw log=$LOG" >&2
    if [ "${CI_PIN_STREAM_OUTPUT:-0}" = 1 ]; then cat "$LOG"; fi
    exit "$status"
fi
if [ "${CI_PIN_STREAM_OUTPUT:-0}" = 1 ]; then cat "$LOG"; fi
