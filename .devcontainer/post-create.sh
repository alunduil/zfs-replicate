#!/usr/bin/env bash
# Post-create hook for the dev container. Installs mise tools, Python deps,
# pre-commit hooks, and Vale (the linter previously provided by the
# unmaintained ghcr.io/shinepukur/devcontainer-features/vale feature).
set -euo pipefail

# 1) Tools pinned in mise.toml, then the project's Python dependencies.
mise install
uv sync

# 2) Install the pre-commit hook into the local clone.
pre-commit install

# 3) Vale linter. The release tarball names carry a bare version while the
#    upstream tags are v-prefixed, hence extractVersion.
# renovate: datasource=github-releases depName=errata-ai/vale extractVersion=^v(?<version>.+)$
VALE_VERSION="3.33.1"
VALE_ARCH="64-bit"
VALE_TARBALL="vale_${VALE_VERSION}_Linux_${VALE_ARCH}.tar.gz"
VALE_URL="https://github.com/errata-ai/vale/releases/download/v${VALE_VERSION}/${VALE_TARBALL}"

if ! command -v vale >/dev/null 2>&1; then
    tmp=$(mktemp -d)
    trap 'rm -rf "$tmp"' EXIT
    curl -fsSL "$VALE_URL" -o "$tmp/$VALE_TARBALL"
    tar -xzf "$tmp/$VALE_TARBALL" -C "$tmp" vale
    sudo mv "$tmp/vale" /usr/local/bin/vale
    sudo chmod +x /usr/local/bin/vale
fi

# 4) Docker creates the Claude config volume root-owned because the image has
#    no ~/.claude to copy ownership from.
sudo chown "$(id -u):$(id -g)" "$CLAUDE_CONFIG_DIR"
