#!/usr/bin/env bash
# Runs the test suites in the build container (see README, "Testing").
#
#   ./test.sh                            # all suites
#   ./test.sh gpg-decrypt-unit           # unit tests only (no emulator)
#   ./test.sh gpg-decrypt-integration    # AWS integration tests only
#
# Extra arguments are passed to `cabal test`. No AWS account is used: the integration
# tests run against moto, a local AWS emulator started here in a container and removed
# afterwards. Cabal's package cache and store are kept in named podman volumes, so only
# the first run compiles all dependencies.
set -euo pipefail
cd "$(dirname "$0")"

MOTO_IMAGE="${MOTO_IMAGE:-docker.io/motoserver/moto:5.2.5}"
network=gpg-decrypt-test
moto=gpg-decrypt-moto
home="/home/$(whoami)"

args=(
    --rm --user "$(id -u):$(id -g)"
    -v ./project:"$home/workspace":U
    -v gpg-decrypt-cabal-cache:"$home/.cache/cabal":U
    -v gpg-decrypt-cabal-state:"$home/.local/state/cabal":U
)

if [[ "$*" != *gpg-decrypt-unit* ]]; then
    podman network exists "$network" || podman network create "$network" >/dev/null
    podman rm --force --ignore "$moto" >/dev/null
    podman run --detach --rm --name "$moto" --network "$network" "$MOTO_IMAGE" >/dev/null
    trap 'podman stop --time 1 "$moto" >/dev/null 2>&1 || true' EXIT
    # dummy credentials: moto accepts anything, and nothing here can reach a real account
    args+=(
        --network "$network"
        -e AWS_ENDPOINT_URL="http://$moto:5000"
        -e AWS_REGION=us-east-1
        -e AWS_ACCESS_KEY_ID=test
        -e AWS_SECRET_ACCESS_KEY=test
    )
fi

podman run "${args[@]}" --entrypoint bash haskell-build-lambda -c '
    set -e
    export PATH="$PATH:$HOME/.ghcup/bin"
    if [ -n "${AWS_ENDPOINT_URL:-}" ]; then
        for _ in $(seq 30); do curl -sf "$AWS_ENDPOINT_URL/moto-api/" >/dev/null && break; sleep 1; done
    fi
    cd ~/workspace
    [ -d ~/.cache/cabal/packages ] || cabal update
    cabal test --test-show-details=direct "$@"
' bash "$@"
