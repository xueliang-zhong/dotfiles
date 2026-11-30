#!/usr/bin/env bash
# CLI tests for bin/tuned: fake Emacs and git, a throwaway HOME/profile, and
# one case per command family.  Run with `tuned test cli`, or directly.
set -euo pipefail

HERE=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)
DOTFILES=$(cd "$HERE/../../.." && pwd -P)
TUNED="$DOTFILES/tuned-emacs/bin/tuned"
FAKE="$HERE/fake"
TMP=$(mktemp -d "${TMPDIR:-/tmp}/tuned-cli.XXXXXX")
trap 'rm -rf "$TMP"' EXIT

pass=0
fail=0

new_case() {
    CASE=$(mktemp -d "$TMP/case.XXXXXX")
    export HOME="$CASE/home"
    export PROFILES="$CASE/profiles"
    export PROFILE_DIR="$CASE/profile"
    mkdir -p "$HOME" "$PROFILES" "$PROFILE_DIR" "$CASE/bin"
    printf '%s\n' ';;; init.el' >"$PROFILE_DIR/init.el"
    ln -s "$FAKE/emacs" "$CASE/bin/emacs"
    ln -s "$FAKE/git" "$CASE/bin/git"
    export EMACS="$CASE/bin/emacs"
    export PATH="$CASE/bin:$PATH"
    export FAKE_EMACS_LOG="$CASE/emacs.log"
    export FAKE_GIT_LOG="$CASE/git.log"
    : >"$FAKE_EMACS_LOG"
    : >"$FAKE_GIT_LOG"
    export DOTFILES
}

assert_exit() {
    local expected=$1 actual=$2 name=$3 output=$4
    if [ "$actual" -eq "$expected" ]; then
        printf '  ok    %s\n' "$name"
        pass=$((pass + 1))
    else
        printf '  FAIL  %s (exit %s, wanted %s)\n%s\n' \
            "$name" "$actual" "$expected" "$output"
        fail=$((fail + 1))
    fi
}

assert_contains() {
    local text=$1 needle=$2 name=$3
    if printf '%s' "$text" | grep -Fq -- "$needle"; then
        printf '  ok    %s\n' "$name"
        pass=$((pass + 1))
    else
        printf '  FAIL  %s (missing %s)\n%s\n' "$name" "$needle" "$text"
        fail=$((fail + 1))
    fi
}

run_case() {
    local expected=$1 name=$2
    shift 2
    set +e
    output=$("$@" 2>&1)
    status=$?
    set -e
    assert_exit "$expected" "$status" "$name" "$output"
    LAST_OUTPUT=$output
}

printf 'tuned CLI tests\n'

new_case
run_case 0 "help exits zero" "$TUNED" help
assert_contains "$LAST_OUTPUT" "usage: tuned" "help prints usage"

new_case
rm -f "$PROFILE_DIR/init.el"
run_case 1 "test without a profile fails" "$TUNED" test smoke
assert_contains "$LAST_OUTPUT" "no profile" "test names the missing profile"

new_case
run_case 0 "test with a profile runs" "$TUNED" test smoke

new_case
run_case 1 "rollback without a snapshot fails" "$TUNED" rollback
assert_contains "$LAST_OUTPUT" "no package snapshot" "rollback names the snapshot"

new_case
rm -f "$PROFILE_DIR/init.el"
run_case 1 "coverage without a profile fails" "$TUNED" coverage
assert_contains "$LAST_OUTPUT" "no profile" "coverage names the missing profile"

new_case
run_case 1 "bench refuses an unknown target" "$TUNED" bench nope
assert_contains "$LAST_OUTPUT" "usage:" "bench prints usage"


new_case
mkdir -p "$PROFILE_DIR/elpa-31.1/pkg"
printf 'one\n' >"$PROFILE_DIR/elpa-31.1/pkg/file"
run_case 0 "snapshot records the package tree" "$TUNED" snapshot before
printf 'two\n' >"$PROFILE_DIR/elpa-31.1/pkg/file"
run_case 0 "rollback restores the snapshot" "$TUNED" rollback --force
restored=$(cat "$PROFILE_DIR/elpa-31.1/pkg/file")
assert_contains "$restored" "one" "rollback restores the exact file"

printf 'tuned CLI tests: %d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
