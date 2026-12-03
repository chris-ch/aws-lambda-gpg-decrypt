# TODO

Planned improvements, in suggested order.

## 1. Cleanup

- [x] Remove unused dependencies from `gpg-decrypt.cabal`: `email-validate`, `generic-lens`,
      `data-default`, `transformers`, `directory`, and `wai-handler-hal` (on `gpg-decrypt-app`).
- [x] Remove unused helpers in `src/Helper.hs`: `toCamel`, `toSnake`, `today`, `formatDate`
      (`time` is now only a dependency of the integration tests).
- [x] Remove the leftover `HLINT` pragma in `src/GPGDecryption.hs`.

## 2. Tests that don't need AWS

- [x] Split the test suite into `gpg-decrypt-unit` and `gpg-decrypt-integration`.
- [x] `decryptGPG` returns errors as values instead of calling `die`.
- [x] Unit tests: `s3://` paths, `AWS_ENDPOINT_URL`, request / secret / SQS event JSON,
      no secret leaks in `show` or errors, GPG round trip with a test-only key.
- [x] Integration tests against moto (local AWS emulator) instead of a real AWS account.
- [x] `./test.sh` runs everything in the build container, with cached dependencies.

## 3. Upgrade GHC

- [ ] Move from GHC 9.6.6 to **9.14.1** (the LTS series): `Dockerfile.build` (`VERSION_GHC`),
      README "Developing on the host", `project/README.md`.
- [ ] Check that `amazonka` 2.0, `hal` and `bindings-gpgme` build with the newer `base`;
      fall back to 9.10.3 (ghcup's recommended version) if one of them blocks.
- [ ] Rebuild the image and run both test suites.

## 4. Later

- [ ] Report partial batch failures (`ReportBatchItemFailures`) so that one bad message doesn't
      make SQS retry the whole batch.
- [ ] Create the amazonka `Env` once per invocation instead of once per AWS call
      (`Helper.newAwsEnv` is now the single place that creates it).
- [ ] CI (GitHub Actions): build in the container and run `./test.sh` on every push.
- [ ] Use the cached cabal volumes from `test.sh` in `build.sh` / the README build commands too.
