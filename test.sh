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

# The same moto version as the dev container (compose.yaml)
MOTO_IMAGE="${MOTO_IMAGE:-$(sed -n 's/^ *image: *\(.*motoserver\/moto:.*\)$/\1/p' compose.yaml)}"
[[ -n "$MOTO_IMAGE" ]] || { echo "no moto image found in compose.yaml" >&2; exit 1; }
network=gpg-decrypt-test
moto=gpg-decrypt-moto
home="/home/$(whoami)"

args=(
    # keep-id: you are the same user inside the container, so files keep your ownership on the host
    --rm --userns=keep-id --user "$(id -u):$(id -g)"
    -v ./project:"$home/workspace"
    -v gpg-decrypt-cabal-cache:"$home/.cache/cabal":U
    -v gpg-decrypt-cabal-state:"$home/.local/state/cabal":U
)

# Start moto unless only the unit suite was asked for: any other selection (including the
# default, all suites) may run the integration tests, which need the emulator.
needs_moto=true
if [[ "$*" == *gpg-decrypt-unit* && "$*" != *gpg-decrypt-integration* ]]; then
    needs_moto=false
fi

if $needs_moto; then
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
        ready=false
        for _ in $(seq 30); do
            if curl -sf "$AWS_ENDPOINT_URL/moto-api/" >/dev/null; then ready=true; break; fi
            sleep 1
        done
        $ready || { echo "moto did not start at $AWS_ENDPOINT_URL within 30s" >&2; exit 1; }
    fi
    cd ~/workspace
    [ -d ~/.cache/cabal/packages ] || cabal update
    cabal test --test-show-details=direct "$@"
' bash "$@"
