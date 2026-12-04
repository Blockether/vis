# Hand-off vocabulary for the Runtime and Jail models

Each model uses these names for values that cross a model boundary. A model can add local names. Only the lead changes
this file. Each model states, in its header, the assumptions that another model must discharge.

| Name | Meaning | Code anchor |
|---|---|---|
| `SessionId` | Session identity. | `gateway/state.clj` |
| `TurnRunKey` | One run of one turn; a resumed turn gets a new key. | `gateway/state.clj:5173-5206` |
| `InvocationId` | One sandbox block (call id). | `loop/python_exec.clj` |
| `CallbackId` | One host call from the guest, per direction and transport epoch. | `python/worker_peer.clj` |
| `WorkerIdentity` | Worker key: sandbox, shared trusted, or per-session trusted. | `python/worker.clj:329-346,377-381,1233-1241` |
| `WorkerGeneration` | One started process for one key; a replacement is a new generation. | `python/worker.clj` |
| `TransportEpoch` | One connection between host and worker. | `python/worker_peer.clj` |
| `GrantEpoch` | One version of the live sandbox grant of a session. | `sandbox/jail.clj:124-164` |
| `ContextLease` | A use of a trusted extension context that holds it open. | `python/extensions.clj:1831-1862` |
| `EffectOwner` | The (session, run, invocation, generation) that may commit an effect, incl. a snapshot publish. | - |
| `JailGeneration` | The loaded jail library of one host process (one per process). | `Jail.java:66-89` |
| `OwnerRecord` | Jail owner record: host PID + start time. | `sandbox/jail.clj:236-264,318-334` |
| `PolicyProfile` | Capability profile of a jail (live-path Unix, copy-in Windows). | `visjail.h` |
| `ManagedLaunch` | Spawn through `sandbox/jail.clj:711-743` (shell, PTY, MCP stdio, worker). | `sandbox/jail.clj` |
| `RuntimeId` | An open string that identifies the guest runtime. It cannot change during a session. | - |
| `FormatId`, `FormatVersion` | Persistence format of one runtime; a reader accepts only known pairs. | - |
| `TurnSlot` | Persisted turn identity for a checkpoint. Not `TurnRunKey`. | `session/checkpoint.clj:234-244` |
| `SnapshotRevision` | One immutable, committed artifact set. Not `WorkerGeneration`. | `python/env.clj:2517-2551,2619-2635` |
| `SnapshotManifest` | Verified runtime, format, name inventory, native-language helper source refs and value blob refs with digests. | - |
| `SnapshotRef` | Host pointer to a revision: live, or one `TurnSlot`. | `session/checkpoint.clj:234-244,287-293` |
| `SnapshotPin` | Durable GC claim on a revision (restore, fork copy, active reader). | - |
| `SessionEpoch` | Durable deletion fence of a session; a publish after it fails. Not `GrantEpoch`. | `gateway/state.clj:11148-11156` and `session/checkpoint.clj:186-192,213-224` |

`GuestRuntimeIdentity` defines two abstract runtime slots, `GuestA` and `GuestB`.
`DefaultGuest` selects slot A when the request omits a runtime ID.
`AuditsPolicyOverRpc` and `CapturesGuestError` describe the capabilities of slot A.
Each runtime repository binds its real ID in its own `resources/tla/host/`.

## Rules for each model
- Files: `<Name>.tla`, `<Name>.cfg` (small, exhaustive), optional `<Name>.adversarial.cfg`, `mutants/<Name>_<guard>.tla`,
  and `<Name>.md` (code map, assumptions, bounds, results).
- First model the current code (baseline). Mark each proposed change as `PROPOSAL` in the `.md` file.
- Each mutant removes one guard of the code and must fail on the property that the guard protects.
- Other cases that must fail (fault injection, changed behavior, effect test, other policy) go in
  `faults/<Name>_<case>.tla` with a `.cfg`. A proposed change is `<Name>.proposal.cfg` or `<Name>.proposal.tla`.
- Check: `bin/check-tla` checks each config against `expected.txt` in its model directory, with the pinned checker
  from `everystate.lock`. A line is `<config> pass` or `<config> fail <Property>`. Use `--only <text>` for one model.
- Directories: `jail/` (host side of the jail), `runtime/` (host side of the guest runtimes), `server/` (gateway),
  `contract/` (wire contract of `packages/vis-contract/`). Each runtime repository has the models of its guest side
  in `resources/tla/`. The jail library has its models in `~/vis-jail/specs/tla/`. Each repository has the same runner.
- Text in these files is Simplified English (ASD-STE100).
