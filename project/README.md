# gpg-decrypt

Haskell source of an AWS Lambda that decrypts GPG-encrypted S3 objects named in SQS messages.

- [Layout](#layout)
- [Requirements](#requirements)
- [Building](#building)
- [Testing](#testing)
- [Running the handler locally](#running-the-handler-locally)
- [Development notes](#development-notes)

## Layout

| Path                    | Description |
|-------------------------|-------------|
| `Main.hs`               | Lambda entry point (`gpg-decrypt-app`). Runs `GPGDecryption.handleDecrypt` with the [hal](https://hackage.haskell.org/package/hal) runtime. |
| `Local.hs`              | CLI (`gpg-decrypt-local`) that runs the same handler on an SQS event read from a JSON file. |
| `src/GPGDecryption.hs`  | Core logic: request parsing, loading the key secret, GPG decryption, per-record processing. |
| `src/AWSEvent.hs`       | Types for the SQS event (`RecordSet`, `Record`). |
| `src/Helper.hs`         | AWS helpers built on amazonka 2.0: AWS environment (`newAwsEnv`, honours `AWS_ENDPOINT_URL`), S3 get/put, Secrets Manager, `s3://` URI parsing. |
| `src/GPGme*.hs`         | Bindings to `gpgme`, adapted from the [h-gpgme](https://hackage.haskell.org/package/h-gpgme) library because of dependency conflicts. Only the parts this project uses are kept. |
| `test/unit/`            | Unit tests (`gpg-decrypt-unit`). |
| `test/integration/`     | Integration tests (`gpg-decrypt-integration`) against an AWS emulator. |
| `test/fixtures/`        | Throw-away GPG key and encrypted files used by the tests (see its README). |

## Requirements

- GHC 9.6.7 and cabal ([GHCup](https://www.haskell.org/ghcup/install/))
- System libraries and headers: `gpgme`, `libassuan`, `libgpg-error`, `gmp`, `zlib`
  (`libgpgme-dev` on Debian/Ubuntu, `gpgme-devel` on Fedora/Amazon Linux)
- `gpg-agent` at runtime (on Amazon Linux, `gnupg2-full`: `gnupg2-minimal` has no agent)

## Building

```shell
cabal build all
```

The Lambda custom runtime runs the `gpg-decrypt-app` executable under the name `bootstrap`;
`cabal list-bin gpg-decrypt-app` prints its path. It links dynamically against `gpgme`, so
build it on the same operating system as the image it will run in.

## Testing

No AWS account is needed.

```shell
cabal test gpg-decrypt-unit          # unit tests
cabal test gpg-decrypt-integration   # AWS integration tests (needs AWS_ENDPOINT_URL, below)
```

### Unit tests (`gpg-decrypt-unit`)

In [`test/unit/`](test/unit); no AWS at all:

- `s3://` path and `AWS_ENDPOINT_URL` parsing;
- request, secret and SQS event JSON parsing, including old-format messages, and that the
  secret never shows up in `show` output or error messages;
- GPG decryption with the throw-away key in [`test/fixtures/`](test/fixtures): the right key
  decrypts; a wrong passphrase, an invalid key, data encrypted for another key, and unencrypted
  data all fail.

### AWS integration tests (`gpg-decrypt-integration`)

In [`test/integration/`](test/integration). They run against an AWS emulator such as
[moto](https://github.com/getmoto/moto), and only when `AWS_ENDPOINT_URL` is set, so they can
never create resources in a real AWS account. For example, with moto listening on port 5000:

```shell
AWS_ENDPOINT_URL=http://localhost:5000 AWS_REGION=us-east-1 \
AWS_ACCESS_KEY_ID=test AWS_SECRET_ACCESS_KEY=test \
    cabal test gpg-decrypt-integration
```

When `AWS_ENDPOINT_URL` is set, `Helper.newAwsEnv` sends every AWS call to that URL, with
path-style S3 addressing; the Lambda never sets it. Each run creates its own bucket and secret
in the emulator, with the throw-away key, then checks:

- loading the key secret from Secrets Manager, and failing on a missing secret;
- writing and reading S3 objects, and failing on a missing object;
- `processRecord` decrypting one S3 object into another;
- `handleDecrypt` processing a complete SQS event end to end, including an old-format message.

## Running the handler locally

`gpg-decrypt-local` feeds an SQS event from a JSON file to the same handler the Lambda uses,
against a real AWS account. Save an event as `event.json`, with your own S3 paths:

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

Then, with AWS credentials and a region in the environment:

```shell
GPG_KEY_SECRET_ID=gpg-decrypt/private-key cabal run gpg-decrypt-local -- event.json
```

On success it prints `[DecryptionComplete "decryption saved to ..."]`.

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
  with `die`, which fails the whole invocation.
- Create AWS clients only with `Helper.newAwsEnv`, so the tests can redirect them to the emulator.
