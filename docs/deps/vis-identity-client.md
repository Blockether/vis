# vis-identity-client dependencies

| Dependency | Use | Size cost |
| --- | --- | --- |
| `vis-contract`, `vis-codec` | Signed documents and wire encoding | Reused by the host; codec brings its existing native dependencies |
| `vis-crypto` | Verify enrollment and sign device proofs | Existing signature backends; no new algorithms |
| `serde`, `serde_json` | Decode bounded replies | Already linked by the host |
| `getrandom`, `zeroize` | Generate device nonces and wipe transient secrets | Already linked by the host |
