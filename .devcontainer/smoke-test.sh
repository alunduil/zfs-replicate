#!/usr/bin/env bash
# Run this inside the dev container to verify that a contributor can work there.
set -euo pipefail

check_tools_installed() {
    echo "==> Checking for missing tools"
    # This also fails when mise.lock lacks a tool. `mise ls --missing` doesn't.
    mise install --dry-run-code
}

# git commit succeeds silently when no hook is installed.
check_hooks_installed() {
    echo "==> Checking for missing hooks"
    git hook list pre-commit
    git hook list commit-msg
}

check_hooks_pass() {
    echo "==> Running the hooks on every file"
    pre-commit run --all-files --show-diff-on-failure
}

commit_on_scratch_branch() {
    local hooks=$1
    git switch --quiet --create smoke-test
    echo "# Smoke test" >smoke-test.md
    git add smoke-test.md
    git -c core.hooksPath="$hooks" \
        -c user.name=smoke-test -c user.email=smoke-test@localhost \
        commit --no-gpg-sign --message "chore: smoke-test the dev container"
}

# A temporary clone protects the caller's branch and index.
check_commit_succeeds() (
    echo "==> Committing with the installed hooks"
    hooks=$(realpath "$(git rev-parse --git-path hooks)")
    scratch=$(mktemp -d)
    trap 'rm -rf "$scratch"' EXIT
    git clone --quiet . "$scratch"
    cd "$scratch"
    commit_on_scratch_branch "$hooks"
)

cd "$(dirname "$0")/.."
check_tools_installed
check_hooks_installed
check_hooks_pass
check_commit_succeeds
echo "==> Smoke test passed"
