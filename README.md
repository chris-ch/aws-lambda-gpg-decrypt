# aws-lambda-gpg-decrypt

An AWS Lambda function, written in Haskell, that decrypts GPG-encrypted objects stored in S3.

Send it an SQS message that names an encrypted S3 object and a destination. It decrypts the
object with a private key kept in AWS Secrets Manager and writes the plaintext to the destination.

```
            SQS message                  ┌──────────────────────┐
 producer ──────────────► SQS queue ───► │   Lambda (this app)  │
  {"s3_input_path": ...,                 │                      │
   "s3_output_path": ...}                │ 1. read key + pass ◄─┼── Secrets Manager
                                         │ 2. get object      ◄─┼── S3 (encrypted)
                                         │ 3. gpg decrypt       │
                                         │ 4. put object      ──┼─► S3 (decrypted)
                                         └──────────────────────┘
```

- [How it works](#how-it-works)
- [Configuration](#configuration)
- [Building](#building)
- [Testing](#testing)
- [Deploying](#deploying)
- [Developing on the host](#developing-on-the-host)
- [Troubleshooting](#troubleshooting)

Code layout and development notes: [project/README.md](project/README.md).

## How it works

### Request format

The Lambda takes a standard SQS event. The **body** of each message is a JSON object:

```json
{
  "s3_input_path": "s3://my-bucket/encrypted/report.xml.pgp",
  "s3_output_path": "s3://my-bucket/decrypted/report.xml"
}
```

| Field            | Description                                                |
|------------------|------------------------------------------------------------|
| `s3_input_path`  | `s3://bucket/key` of the GPG-encrypted object to read.     |
| `s3_output_path` | `s3://bucket/key` the decrypted object is written to. An existing object is overwritten. |

The input and output can be in different buckets. The decrypted object is stored with
content type `application/octet-stream`.

The private key and its passphrase are **not** part of the request. The Lambda reads them from
AWS Secrets Manager (see [Configuration](#configuration)).

### What happens per invocation

1. The SQS event is parsed.
2. The key secret is fetched from Secrets Manager. This happens once per invocation, not once per message.
3. For each message:
   1. download the encrypted object from S3;
   2. import the private key into a throw-away GnuPG home directory, deleted afterwards;
   3. decrypt;
   4. upload the result to `s3_output_path`.

The function returns one `DecryptionComplete` entry per message.

Message bodies are never logged, only message IDs and S3 paths. Messages in the old format
(with `s3_gpg_key_path` / `passphrase`) are still processed, but those fields are ignored and a
`WARNING` is logged with the message ID.

### Error handling

Any failure stops the process: a malformed message, an invalid `s3://` path, a missing object
or secret, a wrong passphrase, or a failed decryption. Lambda then reports the whole invocation
as failed, so **every message in the batch** goes back to the queue and is retried after the
visibility timeout. That includes messages that had already been decrypted. Retrying is safe,
because each retry just overwrites the same output object.

Recommendations:

- use an SQS **batch size of 1**, so one bad message doesn't hold up the others;
- set a **dead-letter queue** (redrive policy) on the source queue, so a message that always
  fails doesn't loop forever.

## Configuration

### 1. Store the private key in AWS Secrets Manager

The secret is a JSON string with two fields: the **ASCII-armored** private key and its passphrase.

```shell
# Export the key in armored form (a binary .gpg key file will not work as-is)
gpg --export-secret-keys --armor <KEY_ID> > private.asc

jq -n --rawfile key private.asc --arg pass "$GPG_PASSPHRASE" \
    '{private_key: $key, passphrase: $pass}' > secret.json

aws secretsmanager create-secret \
    --name gpg-decrypt/private-key \
    --secret-string file://secret.json

shred -u private.asc secret.json
```

If you only have a binary key file, first import it into a temporary keyring
(`GNUPGHOME=$(mktemp -d) gpg --import key.gpg`), then export it with `--armor` as above.

To rotate the key, use `aws secretsmanager put-secret-value` with the same `--secret-string`.
Each new invocation picks up the new value.

### 2. Lambda environment variables

| Variable            | Required | Description                                              |
|---------------------|----------|----------------------------------------------------------|
| `GPG_KEY_SECRET_ID` | yes      | Name or ARN of the Secrets Manager secret above.         |

The AWS region and credentials come from the Lambda execution environment.

### 3. IAM permissions of the execution role

- `AWSLambdaSQSQueueExecutionRole` (managed policy): read and delete SQS messages, and write CloudWatch logs.
- Plus:

```json
{
  "Version": "2012-10-17",
  "Statement": [
    {
      "Effect": "Allow",
      "Action": "secretsmanager:GetSecretValue",
      "Resource": "arn:aws:secretsmanager:<region>:<account-id>:secret:gpg-decrypt/private-key-*"
    },
    {
      "Effect": "Allow",
      "Action": "s3:GetObject",
      "Resource": "arn:aws:s3:::<input-bucket>/*"
    },
    {
      "Effect": "Allow",
      "Action": "s3:PutObject",
      "Resource": "arn:aws:s3:::<output-bucket>/*"
    }
  ]
}
```

If the secret or the buckets are encrypted with a customer-managed KMS key, also grant
`kms:Decrypt` (and `kms:GenerateDataKey` for the output bucket) on that key.

## Building

Everything is built in containers with **podman**. The commands below are run from the
repository root.

> The `:U` volume option is podman-specific. It changes the owner of `project/` to your user
> *inside* the container, so on the host those files show a sub-uid such as `171536`. That is
> expected. To edit them from the host, either use `podman unshare` or open the project in the
> container.

### 1. Build the Haskell build image (once)

Based on `public.ecr.aws/lambda/provided:al2023`, with GHC 9.6.6, cabal and gpgme.

```shell
podman build \
    --build-arg USER_NAME=$(whoami) \
    --build-arg UID=$(id -u) \
    --build-arg GID=$(id -g) \
    --file Dockerfile.build \
    --tag haskell-build-lambda \
    .
```

### 2. Compile the Lambda

```shell
podman run -it --user $(id -u):$(id -g) -v ./project:/home/$(whoami)/workspace:U --rm \
    --entrypoint bash haskell-build-lambda -i -c "/home/$(whoami)/workspace/build.sh"
```

[`build.sh`](project/build.sh) runs `cabal update` and `cabal build all`. Because the container
is started with `--rm`, the cabal package store is thrown away after each run, so every build
recompiles all dependencies. Drop `--rm` (and reuse the container) to keep them cached.

For an interactive shell in the build environment:

```shell
podman run -it --user $(id -u):$(id -g) -v ./project:/home/$(whoami)/workspace:U --rm \
    --entrypoint bash haskell-build-lambda
```

### 3. Build the deployment image

```shell
BOOTSTRAP_PATH=$(find project/dist-newstyle -type f -executable -name gpg-decrypt-app)
cp "$BOOTSTRAP_PATH" ./bootstrap
podman build --file Dockerfile.deploy --tag aws-gpg-lambda .
```

The executable is named `bootstrap` because that is what the Lambda custom runtime expects.

The deployment image swaps Amazon Linux's `gnupg2-minimal` for `gnupg2-full`. The minimal
package has no `gpg-agent`, and without it GnuPG cannot import or use a private key.

## Testing

Requires the build image (see [Building](#building)). **No AWS account is needed.** From the
repository root:

```shell
./test.sh                            # all test suites
./test.sh gpg-decrypt-unit           # unit tests only
./test.sh gpg-decrypt-integration    # AWS integration tests only
```

[`test.sh`](test.sh) runs `cabal test` in the build container. For the integration tests it
also starts [moto](https://github.com/getmoto/moto), an open-source AWS emulator, in a
container on a private podman network, and removes it afterwards. Cabal's package cache and
store are kept in two named podman volumes (`gpg-decrypt-cabal-cache`, `gpg-decrypt-cabal-state`),
so only the first run compiles all dependencies. Remove them with `podman volume rm` to start from scratch.

### Unit tests (`gpg-decrypt-unit`)

These live in [`project/test/unit/`](project/test/unit), and need no AWS at all:

- `s3://` path and `AWS_ENDPOINT_URL` parsing;
- request, secret and SQS event JSON parsing, including that the secret never shows up in
  `show` output or error messages;
- GPG decryption with a throw-away test key in [`project/test/fixtures/`](project/test/fixtures):
  the right key decrypts; a wrong passphrase, an invalid key, data encrypted for another key, and
  unencrypted data all fail.

### AWS integration tests (`gpg-decrypt-integration`)

These live in [`project/test/integration/`](project/test/integration). Each run creates its own
bucket and secret in the emulator, with the throw-away test key, then checks:

- loading the key secret from Secrets Manager, and failing on a missing secret;
- writing and reading S3 objects, and failing on a missing object;
- `processRecord` decrypting one S3 object into another;
- `handleDecrypt` processing a complete SQS event end to end.

They only run when `AWS_ENDPOINT_URL` is set (`test.sh` sets it to the emulator), so they can
never create resources in a real AWS account.

#### How the emulator is wired in

When `AWS_ENDPOINT_URL` is set, `Helper.newAwsEnv` sends every AWS call to that URL, with
path-style S3 addressing. The Lambda never sets it, so production is unaffected. The moto
version is pinned in `test.sh`; override it with `MOTO_IMAGE=...`.

### Running the handler locally

`gpg-decrypt-local` feeds an SQS event from a JSON file to the same handler the Lambda uses.
Save this as `project/event.json`, with your own S3 paths:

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

Then run it in the build container, with AWS credentials passed in as in `test.sh`:

```shell
... -i -c "cd ~/workspace && cabal update && cabal run gpg-decrypt-local -- event.json"
```

On success it prints `[DecryptionComplete "decryption saved to ..."]`.

## Deploying

Requires the AWS CLI. After authenticating with AWS:

```shell
export AWS_REGION=$(aws configure get region)
export AWS_ACCOUNT_ID=$(aws sts get-caller-identity --query "Account" --output text)
```

### 1. Push the image to ECR

```shell
REPO="$AWS_ACCOUNT_ID.dkr.ecr.$AWS_REGION.amazonaws.com/aws-gpg-lambda"

aws ecr get-login-password --region "$AWS_REGION" \
    | podman login --username AWS --password-stdin "$AWS_ACCOUNT_ID.dkr.ecr.$AWS_REGION.amazonaws.com"

aws ecr create-repository --repository-name aws-gpg-lambda || true

podman tag aws-gpg-lambda "$REPO:latest"
podman push "$REPO:latest"
```

### 2. Create the function (first time)

```shell
aws lambda create-function \
    --function-name gpg-decrypt \
    --package-type Image \
    --code ImageUri="$REPO:latest" \
    --role arn:aws:iam::$AWS_ACCOUNT_ID:role/<execution-role> \
    --timeout 120 \
    --memory-size 512 \
    --environment "Variables={GPG_KEY_SECRET_ID=gpg-decrypt/private-key}"
```

Choose the timeout and memory to fit your largest files: the encrypted and decrypted data are
both held in memory.

### 3. Connect the SQS queue

```shell
aws lambda create-event-source-mapping \
    --function-name gpg-decrypt \
    --event-source-arn arn:aws:sqs:$AWS_REGION:$AWS_ACCOUNT_ID:<queue-name> \
    --batch-size 1
```

Set the queue's visibility timeout to at least 6 × the function timeout, as AWS recommends.

### Updating

After pushing a new image:

```shell
aws lambda update-function-code --function-name gpg-decrypt --image-uri "$REPO:latest"
```

## Developing on the host

You can also build outside the container, for editor/HLS support. You need GHC 9.6.6
([GHCup](https://www.haskell.org/ghcup/install/)) and the `gpgme` development headers
(`libgpgme-dev` on Debian/Ubuntu, `gpgme-devel` on Fedora/Amazon Linux):

```shell
curl --proto '=https' --tlsv1.2 -sSf https://get-ghcup.haskell.org | sh
ghcup install ghc 9.6.6
ghcup set ghc 9.6.6

cabal build all      # from the repository root, via cabal.project
```

The Lambda binary must still be built in the build container, because it has to link
against Amazon Linux 2023 libraries.

## Troubleshooting

| Symptom (CloudWatch logs)                                   | Likely cause |
|-------------------------------------------------------------|--------------|
| `environment variable GPG_KEY_SECRET_ID is not set`         | Missing Lambda environment variable. |
| `AccessDeniedException` from Secrets Manager                | Execution role is missing `secretsmanager:GetSecretValue` (or `kms:Decrypt` for a customer-managed key). |
| `secret ... is not a JSON object with "private_key" and "passphrase" fields` | The secret value isn't in the expected format. |
| `failed to import private key`                              | The key in the secret is not a valid ASCII-armored private key. |
| `decryption failed`                                         | Wrong passphrase, or the object was not encrypted for this key. |
| `No agent running` / `gpg-agent` errors                     | The image lacks `gpg-agent`: `Dockerfile.deploy` must keep the `gnupg2-full` swap. |
| `WARNING message ... uses the old request format`          | A producer still sends `s3_gpg_key_path` / `passphrase`. They are ignored, but update the producer and rotate the passphrase. |
| `unrecognized request`                                      | `s3_input_path` or `s3_output_path` is not of the form `s3://bucket/key`. |
