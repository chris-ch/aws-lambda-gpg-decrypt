# gpg-decrypt: development

Source code of the Lambda. What the service does, how to configure it and how to deploy it:
see the [top-level README](../README.md).

- [Layout](#layout)
- [Toolchain](#toolchain)
- [Working in the build container](#working-in-the-build-container)
- [VS Code dev container](#vs-code-dev-container)
- [Testing](#testing)
- [Running the handler locally](#running-the-handler-locally)
- [Developing on the host](#developing-on-the-host)
- [Development notes](#development-notes)

## Layout

| Path                    | Description |
|-------------------------|-------------|
| `Main.hs`               | Lambda entry point (`gpg-decrypt-app`, deployed as `bootstrap`). Runs `GPGDecryption.handleDecrypt` with the [hal](https://hackage.haskell.org/package/hal) runtime. |
| `Local.hs`              | CLI (`gpg-decrypt-local`) that runs the same handler on an SQS event read from a JSON file. |
| `src/GPGDecryption.hs`  | Core logic: request parsing, loading the key secret, GPG decryption, per-record processing. |
| `src/AWSEvent.hs`       | Types for the SQS event (`RecordSet`, `Record`). |
| `src/Helper.hs`         | AWS helpers built on amazonka 2.0: AWS environment (`newAwsEnv`, honours `AWS_ENDPOINT_URL`), S3 get/put, Secrets Manager, `s3://` URI parsing. |
| `src/GPGme*.hs`         | Bindings to `gpgme`, adapted from the [h-gpgme](https://hackage.haskell.org/package/h-gpgme) library because of dependency conflicts. Only the parts this project uses are kept. |
| `test/unit/`            | Unit tests (`gpg-decrypt-unit`). |
| `test/integration/`     | Integration tests (`gpg-decrypt-integration`) against the moto AWS emulator. |
| `test/fixtures/`        | Throw-away GPG key and encrypted files used by the tests (see its README). |
| `build.sh`              | Build script run inside the build container by `../build-lambda.sh`. |

Scripts at the repository root: [`build-lambda.sh`](../build-lambda.sh) (compile) and
[`test.sh`](../test.sh) (test).

## Toolchain

- GHC 9.6.6, cabal (installed with ghcup in [`Dockerfile.build`](../Dockerfile.build))
- System libraries: `gpgme`, `libassuan`, `libgpg-error`, `gmp`, `zlib`
- `gnupg2-full` (for `gpg-agent`) at runtime

## Working in the build container

Everything is built and tested in the `haskell-build-lambda` image, with **podman**. Build the
image once, as described in the [top-level README](../README.md#1-build-the-build-image-once).
Then, from the repository root:

```shell
./build-lambda.sh            # compile, and copy the Lambda executable to ./bootstrap
./build-lambda.sh --shell    # interactive shell in the build container
./test.sh                    # run the tests
```

- **Dependency cache.** Cabal's package cache and store are kept in two named podman volumes,
  `gpg-decrypt-cabal-cache` and `gpg-decrypt-cabal-state`, shared by both scripts, so only the
  first run compiles all dependencies. Remove them with `podman volume rm` to start from scratch.
- **File ownership.** The containers run with `--userns=keep-id`: you are the same user inside
  as on the host, so files the build or tests create stay owned by you.

## VS Code dev container

[`.devcontainer/devcontainer.json`](../.devcontainer/devcontainer.json) opens the repository in
a container built from [`Dockerfile.build`](../Dockerfile.build), with the Haskell extension
(it installs the language server, HLS, with ghcup).

1. Install the **Dev Containers** extension.
2. Run **Dev Containers: Reopen in Container**.

It runs on VS Code's default container engine, **Docker**. VS Code only lets you pick the engine
in your user settings (`dev.containers.dockerPath`), for all projects at once, so this project
doesn't depend on it. As a result, the dev container has its own image and its own cabal cache
(Docker volumes `gpg-decrypt-devcontainer-cabal-*`), separate from the podman ones used by the
scripts: the first time, it compiles all dependencies once.

In the container's terminal, from the repository root:

```shell
cabal build all                # via cabal.project
cabal test gpg-decrypt-unit    # unit tests
```

The integration tests need the moto emulator, which `test.sh` starts with podman on the host:
run `./test.sh` from a host terminal.

## Testing

No AWS account is needed. From the repository root:

```shell
./test.sh                            # all test suites
./test.sh gpg-decrypt-unit           # unit tests only
./test.sh gpg-decrypt-integration    # AWS integration tests only
```

`test.sh` runs `cabal test` in the build container. Except for a unit-only run, it also
starts [moto](https://github.com/getmoto/moto), an open-source AWS emulator, in a container on
a private podman network, and removes it afterwards. The moto version is pinned in `test.sh`;
override it with `MOTO_IMAGE=...`.

### Unit tests (`gpg-decrypt-unit`)

In [`test/unit/`](test/unit); no AWS at all:

- `s3://` path and `AWS_ENDPOINT_URL` parsing;
- request, secret and SQS event JSON parsing, including old-format messages, and that the
  secret never shows up in `show` output or error messages;
- GPG decryption with the throw-away key in [`test/fixtures/`](test/fixtures): the right key
  decrypts; a wrong passphrase, an invalid key, data encrypted for another key, and unencrypted
  data all fail.

### AWS integration tests (`gpg-decrypt-integration`)

In [`test/integration/`](test/integration). Each run creates its own bucket and secret in the
emulator, with the throw-away key, then checks:

- loading the key secret from Secrets Manager, and failing on a missing secret;
- writing and reading S3 objects, and failing on a missing object;
- `processRecord` decrypting one S3 object into another;
- `handleDecrypt` processing a complete SQS event end to end, including an old-format message.

They only run when `AWS_ENDPOINT_URL` is set (`test.sh` sets it to the emulator), so they can
never create resources in a real AWS account. When it is set, `Helper.newAwsEnv` sends every
AWS call to that URL, with path-style S3 addressing; the Lambda never sets it.

## Running the handler locally

`gpg-decrypt-local` feeds an SQS event from a JSON file to the same handler the Lambda uses,
against a real AWS account. Save this as `project/event.json`, with your own S3 paths:

```json
{
  "Records": [{
    "attributes": {"ApproximateFirstReceiveTimestamp": "0", "ApproximateReceiveCount": "1",
                   "SenderId": "local", "SentTimestamp": "0"},
    "awsRegion": "eu-west-1",
    "body": "{\"s3_input_path\": \"s3://my-bucket/encrypted/file.pgp\", \"s3_output_path\": \"s3://my-bucket/decrypted/file.xml\"}",
    "eventSource": "aws:sqs",
    "eventSourceARN": "arn:aws:sqs:eu-west-1:000000000000:local",
    "md5OfBody": "",
    "messageAttributes": {},
    "messageId": "1",
    "receiptHandle": "x"
  }]
}
```

Then, from the repository root (podman's user remapping stops the container from reading
`~/.aws`, so the credentials are passed in as environment variables):

```shell
podman run --rm --userns=keep-id --user $(id -u):$(id -g) \
    -v ./project:/home/$(whoami)/workspace \
    -v gpg-decrypt-cabal-cache:/home/$(whoami)/.cache/cabal:U \
    -v gpg-decrypt-cabal-state:/home/$(whoami)/.local/state/cabal:U \
    --env-file <(aws configure export-credentials --format env-no-export) \
    -e AWS_REGION="$(aws configure get region)" \
    -e GPG_KEY_SECRET_ID=gpg-decrypt/private-key \
    --entrypoint bash haskell-build-lambda \
    -c 'export PATH="$PATH:$HOME/.ghcup/bin"; cd ~/workspace && cabal run gpg-decrypt-local -- event.json'
```

On success it prints `[DecryptionComplete "decryption saved to ..."]`.

## Developing on the host

You can also build directly on your machine, without any container. You need GHC 9.6.6
([GHCup](https://www.haskell.org/ghcup/install/)) and the `gpgme` development headers
(`libgpgme-dev` on Debian/Ubuntu, `gpgme-devel` on Fedora/Amazon Linux):

```shell
curl --proto '=https' --tlsv1.2 -sSf https://get-ghcup.haskell.org | sh
ghcup install ghc 9.6.6
ghcup set ghc 9.6.6

cabal build all      # from the repository root, via cabal.project
```

The Lambda executable must still be built in the build container, because it has to link
against Amazon Linux 2023 libraries.

## Development notes

- The passphrase is given to GnuPG through a gpgme passphrase callback, with *loopback*
  pinentry mode (see `setPassphraseCallback` in `src/GPGme/Ctx.hs`). No pinentry program is needed.
- Each decryption uses a fresh temporary GnuPG home directory, so no key material stays on
  disk between invocations.
- Log with `logMessage` (one flushed line on stderr). Never log message bodies or whole
  events: producers on the old format still send a passphrase.
- `GpgKeySecret` has a redacting `Show` instance. Keep it that way, and never log the
  secret's content.
- `decryptGPG` returns errors as values; `processRecord` and `handleDecrypt` still report them
  with `die`, which fails the whole invocation (see "Error handling" in the top-level README).
- Create AWS clients only with `Helper.newAwsEnv`, so the tests can redirect them to the emulator.
