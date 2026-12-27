#!/usr/bin/env bash
# Checks from inside the dev container that a contributor can work in it.
set -euo pipefail

check_tools_installed() {
    echo "==> Checking for missing tools"
    # Unlike `mise ls --missing`, this also fails on a tool mise.lock lacks.
    mise install --dry-run-code
}

check_hooks_pass() {
    echo "==> Running the hooks on every file"
    pre-commit run --all-files --show-diff-on-failure
}

# A temporary clone protects the caller's branch and index.
check_commit_succeeds() (
    echo "==> Committing with the installed hooks"
    # git commit succeeds silently when no hook is installed.
    git hook list pre-commit
    git hook list commit-msg

    hooks=$(realpath "$(git rev-parse --git-path hooks)")
    scratch=$(mktemp -d)
    trap 'rm -rf "$scratch"' EXIT
    git clone --quiet . "$scratch"
    cd "$scratch"
    git switch --quiet --create smoke-test
    echo "# Smoke test" >smoke-test.md
    git add smoke-test.md
    git -c core.hooksPath="$hooks" \
        -c user.name=smoke-test -c user.email=smoke-test@localhost \
        commit --no-gpg-sign --message "chore: smoke-test the dev container"
)

cd "$(dirname "$0")/.."
check_tools_installed
check_hooks_pass
check_commit_succeeds
echo "==> Smoke test passed"
