# Hand-off vocabulary for the Runtime and Jail models

Each model uses these names for values that cross a model boundary. A model can add local names. Only the lead changes
this file. Each model states, in its header, the assumptions that another model must discharge.

| Name | Meaning | Code anchor |
|---|---|---|
| `SessionId` | Session identity. | `gateway/state.clj` |
| `TurnRunKey` | One run of one turn; a resumed turn gets a new key. | `gateway/state.clj:5124-5185` |
| `InvocationId` | One sandbox block (call id). | `loop/python_exec.clj` |
| `CallbackId` | One host call from the guest, per direction and transport epoch. | `python/worker_peer.clj` |
| `WorkerIdentity` | Worker key: sandbox, shared trusted, or per-session trusted. | `python/worker.clj:331-351` |
| `WorkerGeneration` | One started process for one key; a replacement is a new generation. | `python/worker.clj` |
| `TransportEpoch` | One connection between host and worker. | `python/worker_peer.clj` |
| `GrantEpoch` | One version of the live sandbox grant of a session. | `sandbox/jail.clj:132-185` |
| `ContextLease` | A use of a trusted extension context that holds it open. | `python/extensions.clj:1781-1843` |
| `EffectOwner` | The (session, run, invocation, generation) that may commit an effect, incl. a snapshot publish. | - |
| `JailGeneration` | The loaded jail library of one host process (one per process). | `Jail.java:66-89` |
| `OwnerRecord` | Jail owner record: host PID + start time. | `sandbox/jail.clj:240-327` |
| `PolicyProfile` | Capability profile of a jail (live-path Unix, copy-in Windows). | `visjail.h` |
| `ManagedLaunch` | Spawn through `sandbox/jail.clj:677-708` (shell, PTY, MCP stdio, worker). | `sandbox/jail.clj` |
| `RuntimeId` | Guest runtime of a session (python, babashka, javascript, typescript); immutable per session. | - |
| `FormatId`, `FormatVersion` | Persistence format of one runtime; a reader accepts only known pairs. | - |
| `TurnSlot` | Persisted turn identity for a checkpoint. Not `TurnRunKey`. | `gateway/state.clj:10822-10856` |
| `SnapshotRevision` | One immutable, committed artifact set. Not `WorkerGeneration`. | `python/env.clj:2371-2925` |
| `SnapshotManifest` | Verified runtime, format, name inventory, native-language helper source refs and value blob refs with digests. | - |
| `SnapshotRef` | Host pointer to a revision: live, or one `TurnSlot`. | `python/env.clj:2625-2660` |
| `SnapshotPin` | Durable GC claim on a revision (restore, fork copy, active reader). | - |
| `SessionEpoch` | Durable deletion fence of a session; a publish after it fails. Not `GrantEpoch`. | `gateway/state.clj:10940-11003` |

## Rules for each model
- Files: `<Name>.tla`, `<Name>.cfg` (small, exhaustive), optional `<Name>.adversarial.cfg`, `mutants/<Name>_<guard>.tla`,
  and `<Name>.md` (code map, assumptions, bounds, results).
- First model the current code (baseline). Mark each proposed change as `PROPOSAL` in the `.md` file.
- Each mutant removes one guard of the code and must fail on the property that the guard protects.
- Other cases that must fail (fault injection, changed behavior, effect test, other policy) go in
  `faults/<Name>_<case>.tla` with a `.cfg`. A proposed change is `<Name>.proposal.cfg` or `<Name>.proposal.tla`.
- Check: `bin/check-tla` checks each config against `expected.txt` in its model directory, with the pinned checker
  from `everystate.lock`. A line is `<config> pass` or `<config> fail <Property>`. Use `--only <text>` for one model.
- Directories: `jail/` (host side of the jail), `runtime/` (sandbox runtime in Vis), `server/` (gateway),
  `contract/` (wire contract of `packages/vis-contract/`). The jail library has its models in `~/vis-jail/specs/tla/`,
  the embedded runtime in `~/vis-python-runtime/specs/tla/`. Each repository has the same runner.
- Text in these files is Simplified English (ASD-STE100).
