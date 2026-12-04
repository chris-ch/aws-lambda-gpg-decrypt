# Changelog

## Unreleased

### Changed

- **Breaking:** the GPG private key and its passphrase are now read from AWS Secrets Manager
  (secret id given by the `GPG_KEY_SECRET_ID` environment variable) instead of S3 and the
  request message. The `s3_gpg_key_path` and `passphrase` request fields are removed.
- The passphrase no longer travels in SQS messages, so it no longer appears in the logged event.
- Message bodies are no longer logged (only message IDs). Messages still carrying the old
  `s3_gpg_key_path` / `passphrase` fields are processed with those fields ignored, and logged as a `WARNING`.
- Log lines are written straight to stderr and flushed; the previous buffered logger could lose lines.
- `AWS_ENDPOINT_URL` must use a host name or IPv4 address and a port in 1..65535.
- `s3://` paths with an empty bucket or key (`s3://bucket/`, `s3:///key`) are now rejected.
- `AWS_ENDPOINT_URL`, when set, redirects all AWS calls (used by the tests to target the moto emulator).
- Built with GHC 9.6.7 (was 9.6.6).

### Removed

- Unused dependencies (`email-validate`, `generic-lens`, `data-default`, `transformers`,
  `directory`, `wai-handler-hal`, and `fast-logger`, replaced by plain stderr) and unused helpers (`toCamel`, `toSnake`, `today`, `formatDate`).

### Tests

- New unit test suite (`gpg-decrypt-unit`) that needs no AWS, with a throw-away test key.
- Integration tests (`gpg-decrypt-integration`) now run against the moto AWS emulator instead of
  a real AWS account.
