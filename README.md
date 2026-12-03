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

Development (code layout, building, testing): [project/README.md](project/README.md).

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
