# Host models with the Python identity

A historical Vis commit holds the host models: worker lifecycle, grant epochs,
snapshot persistence, block execution, runtime activation and runtime selection.
Those models name two abstract runtime slots, A and B, and no concrete runtime.
This directory binds slot A to this runtime and checks the same models here.

- `GuestRuntimeIdentity.tla` is the binding. It is the only module of that name
  on the module path, because the lock does not list the neutral one of Vis.
- `host-models.lock` pins the Vis commit and the SHA-256 of each model file.
  From `crates/gateway/vis-python-runtime`, run `scripts/check-tla --only host/`.
  The checker reads local Git history and caches the files under
  `~/.cache/vis-tla/host-models/<commit>/`. It verifies each digest. In a shallow
  checkout, set `VIS_TLA_HOST_MODELS` to a local copy of the pinned model directory.
- Each `Host<Model>.tla` extends one pinned model. Each config is the Vis config
  for this slot. A config changes only together with the lock.

Facts that the binding states about this runtime:

- The runtime ID is `python` and the state format is `vis-python-package`
  (`package/session/vis-runtime.json`, `session.state.format_id`).
- The host audits the sandbox policy over RPC before a block of this runtime.
  `HostSandboxGrantEpoch` starts from that slot.
- The host saves the state after a completed guest error of this runtime.
- A session without a runtime ID gets this runtime.

| Config | Vis config | Result | Distinct states |
| --- | --- | --- | --- |
| `HostWorkerLifecycle.cfg` | `WorkerLifecycle.cfg` | PASS, exhaustive | 5,439,960 |
| `HostSandboxGrantEpoch.cfg` | `SandboxGrantEpoch.cfg` | PASS, exhaustive | 1,303,328 |
| `mutants/HostSandboxGrantEpoch_NoAdmissionCheck.cfg` | `mutants/SandboxGrantEpoch_NoAdmissionCheck.cfg` | FAIL `FreshEntryAfterAckAndAudit` | 94,023 |
| `HostSandboxPersistence.cfg` | `SandboxPersistence.cfg` | PASS, exhaustive | 68 |
| `HostSandboxPersistence.manifest.cfg` | `SandboxPersistence.manifest.cfg` | PASS, exhaustive | 684 |
| `HostBlockExecution.cfg` | `BlockExecution.cfg` | PASS, exhaustive | 1,026 |
| `HostBlockExecution.evidence.cfg` | `BlockExecution.evidence.cfg` | PASS, exhaustive | 20 |
| `HostBlockExecution.rollback.cfg` | `BlockExecution.rollback.cfg` | PASS, exhaustive | 24 |
| `HostRuntimeActivation.cfg` | `RuntimeActivation.cfg` | PASS, exhaustive | 18 |
| `HostRuntimeActivation.cache.cfg` | `RuntimeActivation.cache.cfg` | PASS, exhaustive | 9 |
| `HostRuntimeSelectionPrompt.cfg` | `RuntimeSelectionPrompt.cfg` | PASS, exhaustive | 17 |
| `HostRuntimeSelectionPrompt.adversarial.cfg` | `RuntimeSelectionPrompt.adversarial.cfg` | PASS, exhaustive | 29,602 |

The state counts are equal to the counts of the neutral models in Vis. A
different count after a new lock means that the config and the model differ.

## Take a newer Vis commit

Choose a commit that contains `resources/tla/runtime` and copy any changed configs here.
Set `commit` to the full commit ID and `model_dir` to a copy of that directory. The following
command rewrites the lock with the commit and the digests of the local files:

    VIS_TLA_HOST_MODELS="$model_dir" scripts/check-tla --relock "$commit" --only host/
