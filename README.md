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
- [Deploying](#deploying)
- [Troubleshooting](#troubleshooting)
- [Development](#development)

The Haskell source is in [`project/`](project); its [README](project/README.md) covers the code
layout, the tests and building outside containers.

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

## Deploying

All builds run in containers with **podman**; run the commands below from the repository root.

### 1. Build the build image (once)

Amazon Linux 2023 with GHC, cabal and gpgme, used to compile the Lambda:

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
./build-lambda.sh
```

This compiles the Lambda in the build container and copies the executable to `./bootstrap`
(the name the Lambda custom runtime expects).

### 3. Build the deployment image

```shell
podman build --file Dockerfile.deploy --tag aws-gpg-lambda .
```

The deployment image swaps Amazon Linux's `gnupg2-minimal` for `gnupg2-full`: the minimal
package has no `gpg-agent`, and without it GnuPG cannot import or use a private key.

### 4. Push the image to ECR

The remaining steps need the AWS CLI. After authenticating with AWS:

```shell
export AWS_REGION=$(aws configure get region)
export AWS_ACCOUNT_ID=$(aws sts get-caller-identity --query "Account" --output text)
REPO="$AWS_ACCOUNT_ID.dkr.ecr.$AWS_REGION.amazonaws.com/aws-gpg-lambda"

aws ecr get-login-password --region "$AWS_REGION" \
    | podman login --username AWS --password-stdin "$AWS_ACCOUNT_ID.dkr.ecr.$AWS_REGION.amazonaws.com"

aws ecr create-repository --repository-name aws-gpg-lambda || true

podman tag aws-gpg-lambda "$REPO:latest"
podman push "$REPO:latest"
```

### 5. Create the function (first time)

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

### 6. Connect the SQS queue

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

## Development

### Repository layout

| Path                     | Description |
|--------------------------|-------------|
| `project/`               | The Haskell package (see [its README](project/README.md)). |
| `cabal.project`          | Lets you run `cabal` from the repository root. |
| `Dockerfile.build`       | Build image: Amazon Linux 2023 with GHC, cabal and gpgme. |
| `Dockerfile.deploy`      | Deployment image, around `./bootstrap`. |
| `build-lambda.sh`        | Compiles the Lambda in the build container, to `./bootstrap`. |
| `test.sh`                | Runs the tests in the build container, with an AWS emulator. |
| `compose.yaml`           | VS Code dev container: the development container and moto. |
| `.devcontainer/`         | VS Code dev container settings. |

### Working in the build container

Everything is built and tested in the `haskell-build-lambda` image, with **podman**. Build the
image once (see [Deploying](#1-build-the-build-image-once)), then:

```shell
./build-lambda.sh            # compile, and copy the Lambda executable to ./bootstrap
./build-lambda.sh --shell    # interactive shell in the build container
```

Both scripts mount `project/` in the container as `~/workspace`.

- **Dependency cache.** Cabal's package cache and store are kept in two named podman volumes,
  `gpg-decrypt-cabal-cache` and `gpg-decrypt-cabal-state`, shared by both scripts, so only the
  first run compiles all dependencies. Remove them with `podman volume rm` to start from scratch.
- **File ownership.** The containers run with `--userns=keep-id`: you are the same user inside
  as on the host, so files the build or tests create stay owned by you.

### Testing

No AWS account is needed:

```shell
./test.sh                            # all test suites
./test.sh gpg-decrypt-unit           # unit tests only
./test.sh gpg-decrypt-integration    # AWS integration tests only
```

`test.sh` runs `cabal test` in the build container. Except for a unit-only run, it also
starts [moto](https://github.com/getmoto/moto), an open-source AWS emulator, in a container on
a private podman network, points `AWS_ENDPOINT_URL` at it, and removes it afterwards. The moto
version is pinned in `compose.yaml`, shared with the dev container; override it with
`MOTO_IMAGE=...`. What the suites check is
described in [project/README.md](project/README.md#testing).

### Running the handler locally in the build container

To run `gpg-decrypt-local` (see [project/README.md](project/README.md#running-the-handler-locally))
against a real AWS account, save the event as `project/event.json`. podman's user remapping
stops the container from reading `~/.aws`, so the credentials are passed in as environment
variables:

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

### VS Code dev container

[`.devcontainer/devcontainer.json`](.devcontainer/devcontainer.json) opens the repository in
a container built from [`Dockerfile.build`](Dockerfile.build), with the Haskell extension
(it installs the language server, HLS, with ghcup). [`compose.yaml`](compose.yaml) runs it next
to [moto](https://github.com/getmoto/moto), so all the tests run in the dev container.

1. Install the **Dev Containers** extension.
2. Run **Dev Containers: Reopen in Container**.

It runs on VS Code's default container engine, **Docker**. VS Code only lets you pick the engine
in your user settings (`dev.containers.dockerPath`), for all projects at once, so this project
doesn't depend on it. As a result, the dev container has its own image and its own cabal cache
(Docker volumes `gpg-decrypt-devcontainer-cabal-*`), separate from the podman ones used by the
scripts: the first time, it compiles all dependencies once.

In the container's terminal, from the repository root:

```shell
cabal build all    # via cabal.project
cabal test all     # unit and AWS integration tests
```

`AWS_ENDPOINT_URL` is set to moto for the whole container, with dummy credentials, so every AWS
call made in it, including with the `aws` CLI, goes to moto and never to a real AWS account.
Moto keeps its data in memory until the dev container stops.

### Developing on the host

You can also build directly on your machine, without any container: install the toolchain
listed in [project/README.md](project/README.md#requirements), then run `cabal build all` from
the repository root. The Lambda executable must still be built in the build container, because
it has to link against Amazon Linux 2023 libraries.
