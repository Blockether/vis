# RuntimeSelectionPrompt

The historical default-guest check and the modern check pass at the tested bounds.
The current gateway reads `runtime_id`. The modern model also checks PROPOSAL
rules that the current code does not enforce. Its thirteen fault cases fail as
expected.

## Historical compatibility check

`LegacyCreate` models an old gateway that does not read `runtime_id`. A raw
request for slot B can succeed and still create a default-guest session. The failure
of `ExplicitLegacyChoice` shows why a client cannot use a successful response as
proof of support. This check does not send an HTTP request to a real gateway.

## Current code

Clojure paths start at `src/com/blockether/vis/internal/`.

- **Capability.** `gateway/server/views.clj:487-496` advertises
  `session_runtime_selection`. The SDK checks this field before it sends a
  create for a guest other than the default (`packages/vis-agent/src/blockether/vis/_backend/_routes.py:1424-1431,1445-1450,1541-1548`).
- **Create and retry.** `gateway/server/sessions.clj:181-185,229-258` defaults an
  omitted ID to the default guest. `gateway/state.clj:8364-8368,8388-8391` checks availability
  and passes the ID to the store. `session/runtime.clj:51-67` refuses unknown or
  unavailable IDs. For one key in the process cache, `gateway/state.clj:8460-8463,8476-8493`
  keeps the first successful result and removes the cache entry if create fails.
  The response reads the actual runtime (`gateway/state.clj:8331-8335`). An
  update cannot change it (`gateway/server/sessions.clj:763-772`).
- **Boot and binding.** `gateway/server.clj:2453-2460` activates the catalog at
  start. `runtime/activation.clj:17-52,93-98` keeps one boot view per process.
  The default guest is built in. Slot B represents an optional installed guest. The session
  environment binds the adapter and saves the digest for an optional package
  (`loop/environment.clj:540-550,630-632,885-889`). `session/runtime.clj:69-97`
  uses that adapter for prompt text, the tool and readiness checks.
- **Prompt and tool.** `context/prompt.clj:372-376,681-726` gets the default
  core text and the turn's runtime section from the adapter. `loop/transcript.clj:2270-2285`
  returns one tool for the bound guest (`runtime/python_surface.clj:52-66`;
  `runtime/process.clj` (`SessionRuntime.provider-tool`)). `loop/iteration.clj:884-901,1145-1157`
  checks a guest other than the default before it builds the provider request and accepts
  only the session's tool in the reply. The block uses the pinned adapter
  (`runtime/execution.clj:24-38`; `runtime/python.clj:23-26`).
- **Child prompt.** `loop/iteration.clj:2460-2477` can use the parent hand-off
  (`session/agents.clj:486-507`) when the runtime IDs match. With a different ID,
  it builds a new prefix. It does not remove a section from a copied prefix or
  compare package digests for this check.
- **Reopen.** `runtime/activation.clj:54-91` uses the saved digest or refuses
  the binding. It does not substitute a newer digest. `runtime/artifact.clj:49-78,95-125`
  claims exact bytes and keeps the optional package of a saved session. The
  session pin remains after deletion. `RuntimeActivation` covers the store rules.
- **Direct run.** `gateway/server/turns.clj:231-258` refuses sessions for guests other than the default
  on `/run`. `loop.clj:436-460` holds the session lock and uses the block executor;
  it does not call a model provider.

## PROPOSAL and limits

- **Match the capability response to the receiver.** `Probe`, `MoveCreateRoute`
  and `Admission` check that the same gateway answers the probe and receives the
  create. The SDK checks the feature field but does not bind it to a gateway
  identity across the two requests.
- **Check worker readiness at send.** `Send` requires a ready worker at the
  modeled send step, also if the worker was lost after assembly. In the code,
  `loop/iteration.clj:884-901,975-976` checks and sends in separate steps. The
  default guest has no pre-send check. The model gives a stronger guarantee.
- **Worker replacement.** `ReadyWorker` can recover a lost worker inside the
  turn. The code need not recover and continue that turn. For a failed block
  from another guest, `runtime/execution.clj:40-68` can retire the environment.
  The next lock acquisition can rebuild it (`loop/environment.clj:2567-2591`) with the saved
  binding, or fail. `WorkerLifecycle` and `SessionTurnRuntime` cover their own
  recovery and turn rules. The trusted extension host is out of scope.

`InheritPrefix` and `BuildPrompt` use separate slots to check that no inherited
runtime section reaches the provider with a new one. These slots do not model
the code's prefix choice. `Reopen` takes artifact availability as an input; it
does not model loss of a durable pin during normal collection. The two slot A
refs in `Catalog` are model inputs, not saved package digests. The
selection, worker and manifest checks use the same `GuestRuntimeIdentity` pins.
The model also omits other prompt text, lock wait, block results and public list, detail
and snapshot routes. The create cache does not promise replay across a process
restart or expiry. Session deletion is outside these bounds.

Weak fairness applies only to worker bootstrap and recovery. No fairness rule
requires a create, provider request, block, or turn end. The model permits idle.

## Checks

EveryState standalone check, one worker, deadlock check on. Times are one
local sample. Depth counts the initial state. Failure counts are search prefixes.
The historical check has one legacy gateway, one key and one turn. The small
modern check has one gateway, one key and one turn. The adversarial check covers
legacy and modern endpoints, up to two turns, slot A at two digests and slot B
at one digest. A new boot catalog can omit slot B and advance the slot A digest.
Worker loss and recovery can repeat without changing the saved session binding.
One inherited prefix, one pre-create route change and one post-create reopen are
in scope. The small modern check can change route between two modern gateways.

| Configuration | Verdict | Distinct / generated | Depth | ms |
|---|---|---:|---:|---:|
| `RuntimeSelectionPrompt.cfg` (omitted id) | PASS, exhaustive | 17 / 47 | 7 | 2.23 |
| Inline raw create on old gateway (expected failure) | FAIL `ExplicitLegacyChoice` | 2 / 2 | 2 | 1.72 |
| Small modern check (inline bounds) | PASS, exhaustive | 9,550 / 74,504 | 15 | 245.51 |
| `RuntimeSelectionPrompt.adversarial.cfg` | PASS, exhaustive | 29,602 / 232,641 | 18 | 864.47 |

For the raw legacy check, replace `BaselineInit` with `RawLegacyInit` in the
historical configuration and add `INVARIANT ExplicitLegacyChoice`. For the small
modern check, set `Gateways = {"modern"}` and `TurnLimit = 1` in the adversarial
configuration. Pass this configuration text to `t.check(path, config=...)`.

The modern fault cases use the adversarial bounds without fairness. Each changes one guard or
transition. The checker reports the named invariant, not a parse error or a
deadlock. These cases show the following traces:

- `SendWithoutWorker`: build the prompt and tool, lose the worker, then send
  while recovery is still pending.
- `CarryInheritedRuntime`: carry a parent section and write the child's own
  section, then send both.
- `StaleProbe`: probe the initial gateway, change route, then admit a create
  for another guest using the initial gateway's receipt.
- `ReopenLatest`: save a slot A v1 ref, select v2 and replace the gateway after
  v1 is unavailable, then wrongly reopen on v2 instead of reporting refusal.

The cases below are in `faults/`.

| Case suffix | Verdict | Distinct / generated | Depth | ms |
|---|---|---:|---:|---:|
| `NoNegotiation` | FAIL `SupportedSelection` | 8 / 8 | 2 | 2.01 |
| `NoIdempotency` | FAIL `OneSessionRuntime` | 132 / 345 | 4 | 2.46 |
| `RequestReadback` | FAIL `ReplyMatchesSession` | 132 / 345 | 4 | 2.49 |
| `LatestPrompt` | FAIL `ProviderPromptMatches` | 4,299 / 20,578 | 8 | 50.38 |
| `LatestTool` | FAIL `ProviderToolMatches` | 4,299 / 20,578 | 8 | 45.44 |
| `DuplicateSection` | FAIL `OneRuntimeSection` | 891 / 3,249 | 6 | 8.59 |
| `LatestRecovery` | FAIL `WorkerMatches` | 10,730 / 59,807 | 10 | 154.76 |
| `BootFallback` | FAIL `WorkerMatches` | 213 / 594 | 4 | 4.08 |
| `RunOtherRuntime` | FAIL `RunIsDefaultGuestOnly` | 142 / 366 | 4 | 2.36 |
| `SendWithoutWorker` | FAIL `ProviderHasWorker` | 3,621 / 17,134 | 8 | 42.55 |
| `CarryInheritedRuntime` | FAIL `NoInheritedRuntime` | 3,629 / 17,190 | 8 | 47.10 |
| `StaleProbe` | FAIL `CapabilityFromReceiver` | 128 / 331 | 4 | 2.46 |
| `ReopenLatest` | FAIL `ReopenExactOrRefuse` | 152 / 394 | 4 | 3.64 |
