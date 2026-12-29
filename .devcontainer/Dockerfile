# Renovate needs release timestamps to enforce a minimum release age. Docker
# Hub provides them, and GHCR doesn't.
FROM jdxcode/mise:2026.12.18@sha256:df972b961bd7bd70fa65602b3e0ab170921af3e541a41ae1e54f0b86f94c7760 AS mise

FROM mcr.microsoft.com/devcontainers/base:3.0.14-ubuntu26.04@sha256:e15941f70f26542ef9b0ef4bb64f88b8ecdfe8c3372e730ab6e405792805e742

# The mise dev container feature calls GitHub's API without a token, even at a
# pinned version, and shared runners hit the rate limit.
COPY --from=mise /usr/local/bin/mise /usr/local/bin/
