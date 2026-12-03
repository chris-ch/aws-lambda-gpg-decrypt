# Changelog

## Unreleased

### Changed

- **Breaking:** the GPG private key and its passphrase are now read from AWS Secrets Manager
  (secret id given by the `GPG_KEY_SECRET_ID` environment variable) instead of S3 and the
  request message. The `s3_gpg_key_path` and `passphrase` request fields are removed.
- The passphrase no longer travels in SQS messages, so it no longer appears in the logged event.
