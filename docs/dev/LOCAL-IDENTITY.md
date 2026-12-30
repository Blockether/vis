# Local identity: rebuild rehearsal

**Fixture only.** The trusted local launcher can activate and reopen test records.
The public gateway does not yet select this launcher for a migrated installation.
Do not provision a live home, run a second gateway or restart the operator's gateway.
A green rehearsal does not authorize cutover.

## Reproduce on a development host

Use the workspace Rust toolchain from [RUST.md](RUST.md). Use a clean build
environment without `VIS_BUILD_IDENTITY_ROOT`. Do not export a passphrase.
Build two library test executables from the same checkout. The extra fixture
feature gives the second executable a separate Cargo build identity.

```sh
cargo test --locked -p vis-gateway-server --features identity-bootstrap --lib --no-run
cargo test --locked -p vis-gateway-server --features identity-bootstrap,turn-fixture --lib --no-run
```

Set `A` and `B` to the distinct absolute executable paths printed by Cargo, in
order. Use only binaries you just built and trust. This test executes `B`.

```sh
VIS_TEST_REBUILT_GATEWAY_LIB="$B" "$A" --ignored rebuilt_process_reopens_local_identity
VIS_TEST_REBUILT_GATEWAY_LIB="$A" "$B" --ignored rebuilt_process_reopens_local_identity
```

Require **one passed test per invocation**. The parent checks the child reported
the opposite `turn-fixture` setting, not just another file path. Do not mix builds
from different checkouts. The parent creates private temporary
slots, an isolated grant and a synthetic migration. The child receives only public
IDs, protection pins and a test digest on stdin. Each build knows the synthetic
test input. The child must reject a wrong passphrase, then reopen both original
identities without setup. The parent removes the fixture. No listener, Keychain,
real database or browser is involved. This checks separate builds, not compatibility
with an arbitrary older release.

Run the ordinary and opt-in suites as well:

```sh
cargo test --locked -p vis-gateway-server -- --test-threads=4
cargo test --locked -p vis-gateway-server --features identity-bootstrap --lib -- --test-threads=4
```

Check the local activation tests, including the foreground PTY and redirected
input cases. They stop before serving. Separate tests cover interrupted activation,
retry, missing records, locked provider selection and the existing remote flow.
Record revision, platform, test counts and failures. Do not record secrets.

## Operator contract for a future cutover

1. Verify the trusted build, stable identity root and grant. Keep the gateway
   and owner slots distinct from each other, the data home and approved project
   roots. Keep private directories at 0700 and the grant at 0600. A build or
   upgrade must not enroll a user. Never replace an enrolled launcher with an
   ordinary build.
2. Check the effective database, including `--db`. For the primary installation
   `~/.vis/vis-rust.mdb/store.db` and `~/.vis/vis.mdb/store.db` are different
   files. Stop if the selected file or approved folder bindings differ. Require
   independent operator access, verified recovery and explicit migration approval.
3. Only explicit setup can request consent and two matching hidden entries.
   One passphrase protects two independent keys with separate Argon2id salts.
   Never put it in arguments, environment variables, configuration or logs.
4. On an enrolled local passphrase installation, direct interactive `gateway start`
   should ask once without echo. No extra flag. A redirected or unattended start
   must refuse without reading stdin. An unenrolled start must not prompt. Keep
   the remote operator pipe separate. Unlock does not invite users or enable federation.
5. Verify the committed migration, both original IDs and owner access before
   serving. Reject old credentials. Check the existing projects, Spaces and
   sessions before separately approving any sharing.

## If startup fails

Cancel on unexpected setup, a changed store or an unexpected credential request.
Do not delete records, replace keys or try a legacy token. A failed acknowledgement
is not proof that activation failed. Reconcile under the installation lock through
the approved activation path; never roll authority back. Missing or inconsistent
evidence blocks service. Keep the existing records intact for operator review.

An independent terminal allows another unlock attempt. It cannot recover a lost
passphrase. Without a separately approved recovery mechanism, losing it can
make **both identities inaccessible**. There is no password-reset bypass.
