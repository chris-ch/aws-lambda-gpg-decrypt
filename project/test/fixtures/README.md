# Test fixtures

Throw-away GPG material for the unit tests. **Not used anywhere else, not secret.**

| File                          | Content |
|-------------------------------|---------|
| `test-private-key.asc`        | Private key `test-key@example.invalid`, passphrase `test-passphrase` |
| `plaintext.txt`               | The plaintext |
| `encrypted-for-test-key.gpg`  | `plaintext.txt` encrypted for the test key |
| `encrypted-for-other-key.gpg` | `plaintext.txt` encrypted for another key (`other-key@example.invalid`, not included) |

Regenerate (in the build container):

```shell
export GNUPGHOME=$(mktemp -d)
gen() { gpg --batch --pinentry-mode loopback --passphrase "$2" --quick-gen-key "$1" default default never; }
gen test-key@example.invalid test-passphrase
gen other-key@example.invalid other-passphrase
gpg --batch --pinentry-mode loopback --passphrase test-passphrase --armor \
    --export-secret-keys test-key@example.invalid > test-private-key.asc
gpg --batch --trust-model always -r test-key@example.invalid --encrypt < plaintext.txt > encrypted-for-test-key.gpg
gpg --batch --trust-model always -r other-key@example.invalid --encrypt < plaintext.txt > encrypted-for-other-key.gpg
```
