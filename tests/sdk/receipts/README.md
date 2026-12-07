# Staged check receipts

A receipt identifies a gateway revision, its pinned inputs, and a host target.
It lists each required replay set and each SDK test. Counts do
not include optional replays or setup requests. Package digests include
file paths, execute bits and file contents. A receipt does not verify
release signing, real provider accounts or all routes.

Stage the locked SDK, jail, manual, runtime and model inputs as in
[golden replay](../../../docs/GOLDEN.md) and with `tools/e2e/sdk-suite.sh --stage-only`. Stage the full native inference
libraries with `bin/stage-inference`. In a clean checkout, run:

```sh
bin/receipts
```

This runs `bin/check` with the full SDK suite and requires the staged
inputs. It checks the binary build IDs, compares the locked input digests,
and writes `target/compatibility-receipt.json` only if all required results
are present and pass. Save a copy named for the tested gateway revision.
