#!/usr/bin/env bash
# Regression fixtures for complete feature identities and branch-independent use.
set -euo pipefail

repo_root=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
fixture=$(mktemp -d)
trap 'rm -rf "$fixture"' EXIT
mkdir -p "$fixture/.specify/scripts/bash" "$fixture/.specify/templates"
cp "$repo_root/.specify/scripts/bash/"*.sh "$fixture/.specify/scripts/bash/"
cp "$repo_root/.specify/templates/plan-template.md" "$fixture/.specify/templates/"
cd "$fixture"
git init --quiet --initial-branch=master
unset SPECIFY_FEATURE
helper="$fixture/.specify/scripts/bash/check-prerequisites.sh"
plan_helper="$fixture/.specify/scripts/bash/setup-plan.sh"

assert_dir() {
    local expected="$1"
    shift
    local result
    result=$("$@")
    jq -e --arg expected "$fixture/specs/$expected" '.FEATURE_DIR == $expected' \
        <<< "$result" >/dev/null
}

expect_failure() {
    if "$@" >"$fixture/output" 2>"$fixture/error"; then
        echo "Expected failure: $*" >&2
        exit 1
    fi
}

# An unrelated branch must not implicitly create a new feature or plan.
expect_failure "$plan_helper" --json
grep -Fq 'Set SPECIFY_FEATURE=<exact-directory-name>' "$fixture/error"
test ! -e specs/master

# A single different feature with the same number must never be selected.
mkdir -p specs/008-other
touch specs/008-other/plan.md
git symbolic-ref HEAD refs/heads/008-example
assert_dir 008-example "$helper" --json --paths-only
expect_failure "$helper" --json
grep -Fq "Feature directory not found: $fixture/specs/008-example" "$fixture/error"
expect_failure "$plan_helper" --json
test ! -e specs/008-example
test ! -s specs/008-other/plan.md

# Two directories sharing a prefix still resolve unambiguously by full name.
mkdir -p specs/008-example
touch specs/008-example/plan.md specs/008-example/tasks.md
assert_dir 008-example "$helper" --json --require-tasks --include-tasks
git symbolic-ref HEAD refs/heads/008-other
assert_dir 008-other "$helper" --json

# Ordinary branch prefixes work, and an override can select an existing feature.
git symbolic-ref HEAD refs/heads/fix/helper
mkdir -p specs/fix-helper
touch specs/fix-helper/plan.md
assert_dir fix-helper "$helper" --json
assert_dir 008-example env SPECIFY_FEATURE=008-example "$helper" --json

# Overrides name a single feature, not a path or shell expression.
# shellcheck disable=SC2016 # Deliberately pass literal substitution syntax as input.
for invalid in ../008-example /tmp/feature fix/helper legacy HEAD '$(touch injected)'; do
    expect_failure env SPECIFY_FEATURE="$invalid" "$helper" --json --paths-only
done
test ! -e injected

# A non-Git checkout requires explicit selection rather than guessing the latest.
rm -rf "$fixture/.git"
expect_failure "$helper" --json --paths-only
assert_dir 008-example env SPECIFY_FEATURE=008-example "$helper" --json

# Plan initialization uses the same complete identity and accepts a named feature.
SPECIFY_FEATURE=new-feature "$plan_helper" --json >"$fixture/plan-output"
cmp .specify/templates/plan-template.md specs/new-feature/plan.md
echo 'Spec Kit helper regression fixtures passed.'
