#!/usr/bin/env bash
# Render a failed dependency-ceiling run as an issue body.
#
# Run after `uv sync --upgrade`. Before it, `uv tree` reports the committed
# lock's versions, not the ones that failed.
set -euo pipefail

: "${ISSUE_FILE:=dependency-ceiling-issue.md}"

run_url="${GITHUB_SERVER_URL}/${GITHUB_REPOSITORY}/actions/runs/${GITHUB_RUN_ID}"

{
  echo "The nightly \`Test the newest dependency releases\` job failed"
  echo "against the newest runtime releases pyproject.toml allows:"
  echo
  echo '```text'
  uv tree --frozen --depth 1 --no-default-groups
  echo '```'
  echo
  echo "See [the failing run]($run_url). Fix the incompatibility, or"
  echo "lower the ceiling in pyproject.toml if the release drops"
  echo "something this project needs."
} > "$ISSUE_FILE"
