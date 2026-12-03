# TODO

## Improvements

- [ ] Report partial batch failures (`ReportBatchItemFailures`) so that one bad message doesn't
      make SQS retry the whole batch.
- [ ] Create the amazonka `Env` once per invocation instead of once per AWS call
      (`Helper.newAwsEnv` is the single place that creates it).
- [ ] CI (GitHub Actions): build in the container and run `./test.sh` on every push.
- [ ] Use the cached cabal volumes from `test.sh` in `build.sh` / the README build commands too.

## Upgrade GHC (blocked)

> On hold: `amazonka` doesn't support the newer GHC yet. Revisit when a compatible release is out.

- [ ] Move from GHC 9.6.6 to **9.14.1** (the LTS series): `Dockerfile.build` (`VERSION_GHC`),
      README "Developing on the host", `project/README.md`.
- [ ] Check that `amazonka`, `hal` and `bindings-gpgme` build with the newer `base`;
      fall back to 9.10.3 (ghcup's recommended version) if one of them blocks.
- [ ] Rebuild the image and run both test suites.
