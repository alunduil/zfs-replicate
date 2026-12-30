# Renovate needs release timestamps to enforce a minimum release age. Docker
# Hub provides them, and GHCR doesn't.
FROM jdxcode/mise:2026.12.20@sha256:9ca62459bad917fc9f84a46fd2fcd75bdc289c68ed64b043688b93eeb8821f72 AS mise

FROM mcr.microsoft.com/devcontainers/base:3.0.14-ubuntu26.04@sha256:e15941f70f26542ef9b0ef4bb64f88b8ecdfe8c3372e730ab6e405792805e742

# The mise dev container feature calls GitHub's API without a token, even at a
# pinned version, and shared runners hit the rate limit.
COPY --from=mise /usr/local/bin/mise /usr/local/bin/
