# Debian 13: the tree-sitter CLI needs glibc 2.39, and the VS Code packaging
# tool needs Node 20 or later.
FROM debian:trixie

ENV DEBIAN_FRONTEND=noninteractive
# GHC programs cannot print non-ASCII text under the default POSIX locale.
ENV LANG=C.UTF-8

RUN apt-get update \
    && apt-get install -y --no-install-recommends \
        build-essential \
        ca-certificates \
        curl \
        git \
        libffi-dev \
        libgmp-dev \
        libncurses-dev \
        nodejs \
        npm \
        pkg-config \
        xz-utils \
        z3 \
        zlib1g-dev \
    && rm -rf /var/lib/apt/lists/*

ENV PATH="/root/.ghcup/bin:${PATH}"

RUN curl -fsSL -o /usr/local/bin/ghcup \
        "https://downloads.haskell.org/~ghcup/$(uname -m)-linux-ghcup" \
    && chmod +x /usr/local/bin/ghcup \
    && ghcup install ghc 9.10.1 --set \
    && ghcup install cabal 3.12.1.0 --set \
    && ghcup gc --cache --tmpdirs

WORKDIR /workspaces/hydrangea-compiler
