#!/usr/bin/env bash
# Compiles the Lambda in the build container and copies the executable to ./bootstrap,
# ready for `podman build --file Dockerfile.deploy` (see README, "Deploying").
#
#   ./build-lambda.sh            # build, then copy the executable to ./bootstrap
#   ./build-lambda.sh --shell    # interactive shell in the build container instead
#
# Cabal's package cache and store are kept in the same named podman volumes as test.sh,
# so only the first build compiles all dependencies.
set -euo pipefail
cd "$(dirname "$0")"

home="/home/$(whoami)"
args=(
    # keep-id: you are the same user inside the container, so files keep your ownership on the host
    --rm --userns=keep-id --user "$(id -u):$(id -g)"
    -v ./project:"$home/workspace"
    -v gpg-decrypt-cabal-cache:"$home/.cache/cabal":U
    -v gpg-decrypt-cabal-state:"$home/.local/state/cabal":U
    --entrypoint bash
)

if [[ "${1:-}" == "--shell" ]]; then
    exec podman run -it "${args[@]}" haskell-build-lambda
fi

# The last line printed is the executable's path inside the container
container_path=$(
    podman run "${args[@]}" haskell-build-lambda -c '
        set -e
        export PATH="$PATH:$HOME/.ghcup/bin"
        cd ~/workspace
        [ -d ~/.cache/cabal/packages ] || cabal update
        cabal build all >&2
        cabal list-bin gpg-decrypt-app
    ' | tail -n 1
)
cp "project/${container_path#"$home/workspace/"}" ./bootstrap
echo "Copied to ./bootstrap"
