# gpg-decrypt (Haskell project)

Source code of the Lambda. For configuration, building, testing and deployment, see the
[top-level README](../README.md).

## Layout

| Path                    | Description |
|-------------------------|-------------|
| `Main.hs`               | Lambda entry point (`gpg-decrypt-app`, deployed as `bootstrap`). Runs `GPGDecryption.handleDecrypt` with the [hal](https://hackage.haskell.org/package/hal) runtime. |
| `Local.hs`              | CLI (`gpg-decrypt-local`) that runs the same handler on an SQS event read from a JSON file. |
| `src/GPGDecryption.hs`  | Core logic: request parsing, loading the key secret, GPG decryption, per-record processing. |
| `src/AWSEvent.hs`       | Types for the SQS event (`RecordSet`, `Record`). |
| `src/Helper.hs`         | AWS helpers built on amazonka 2.0: AWS environment (`newAwsEnv`, honours `AWS_ENDPOINT_URL`), S3 get/put, Secrets Manager, `s3://` URI parsing. |
| `src/GPGme*.hs`         | Bindings to `gpgme`, adapted from the [h-gpgme](https://hackage.haskell.org/package/h-gpgme) library because of dependency conflicts. Only the parts this project uses are kept. |
| `test/unit/`            | Unit tests (`gpg-decrypt-unit`): no AWS needed. |
| `test/integration/`     | Integration tests (`gpg-decrypt-integration`) against the moto AWS emulator; run with `./test.sh` from the repository root. |
| `test/fixtures/`        | Throw-away GPG key and encrypted files used by the tests (see its README). |
| `build.sh`              | Build script run inside the build container. |

## Toolchain

- GHC 9.6.6, cabal (installed with ghcup in `Dockerfile.build`)
- System libraries: `gpgme`, `libassuan`, `libgpg-error`, `gmp`, `zlib`
- `gnupg2-full` (for `gpg-agent`) at runtime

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
