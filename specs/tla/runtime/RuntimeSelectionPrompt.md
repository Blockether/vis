# RuntimeSelectionPrompt

**The Python-only baseline passes.** An extra `runtime_id` on an old gateway is
ignored. This is a compatibility limit, not a bug in the existing Python-only
contract. **PROPOSAL passes** at both checked bounds. All thirteen proposal fault cases fail as
intended.

## Baseline and code map

Paths below are relative to `src/com/blockether/vis/internal/`.

- `LegacyCreate`: `gateway/server/sessions.clj:221-241` reads known fields and
  has no `runtime_id` branch. It returns a created session for an otherwise valid
  request with that extra key. `LegacyRetry`: `gateway/state.clj:8316-8341`
  shares the first result for the key while its local cache entry is valid.
- `LegacyPrompt` and `LegacyRequest`: `context/prompt.clj:720-795` adds one
  Python sandbox section to the turn context; `loop/iteration.clj:804,2382-2389`
  uses the tool vector and stable context; `loop/transcript.clj:2263-2294` makes
  `py3` the only provider tool.
- `LegacyRun`: `gateway/server/turns.clj:230-249` accepts `code`; `loop.clj:432-456`
  takes the session turn lock and invokes the Python executor directly.

The compatibility test sends a raw create request for Babashka to the legacy
endpoint. `LegacyCreate` accepts it at step 1 without reading the extra key.
The resulting session has the same Python prompt, tool and execution route as
an omitted-id request. The failure of `ExplicitLegacyChoice` confirms why a
new client must not infer non-Python support from a successful create. The test
model does not send an HTTP request to a real gateway.

## PROPOSAL (spec sections 3.2 and 3.3)

- `Probe` and `Admission`: send a non-Python request only to a gateway that
  advertised runtime selection. A modern gateway resolves the first successful
  request against its own boot catalog. An omitted id selects Python. A first
  request for an unknown or unavailable runtime gets a refusal and does not
  reserve the idempotency key.
- `Replay`: an accepted key returns the first successful session, even if a
  retry asks for another runtime. A modern response reads the session's
  `RuntimeId`; an old response has no runtime field. The model covers one key
  in the create cache's lifetime. It does not assume a durable replay key across
  restart, expiration, or session deletion. The route can change once between
  probe and create, even to another gateway that advertises the same feature.
  The client must match the receipt's gateway identity to the receiver before
  it uses the feature. Moving the route does not refresh the receipt.
- Session start binds the immutable `RuntimeId` and one artifact ref. That ref
  selects the prompt source, tool descriptor and worker. `SelectNextCatalog`
  changes the next gateway's selection, not the current boot view. The
  `RuntimeActivation` model owns the publication, process claim and GC rules.
- A child can inherit a parent's stable prefix (`session/agents.clj:483-504`;
  `loop/iteration.clj:2377-2389`). `InheritPrefix` records the runtime ref in
  that prefix, which can differ from the child's. `BuildPrompt` strips the
  inherited runtime section and writes exactly one section from the child's
  binding. The model inspects both the newly written and the inherited section
  slots at the send. It does not model other prompt text or its serialization.
- `BuildTool` uses the session ref. A worker can be lost after either part is
  built, including after both are built but before `Send`. The assembled parts
  can stay, but `Send` checks that the worker is ready. A replacement before
  or after send must use the same artifact or give an explicit error. This
  assumes `WorkerLifecycle` can start or refuse the pinned artifact and
  `SessionTurnRuntime` does not migrate parked or resumed work. The trusted
  Python extension host is not part of guest selection.
- `Reopen` replaces the serving gateway at an idle boundary after the old
  catalog is superseded. The new gateway can use the saved ref only if it can
  claim that exact artifact. Otherwise it reports an explicit refusal and
  blocks future work for that session. A newer digest for the same runtime is
  not a substitute. Retention is an input: `RuntimeActivation` owns the atomic
  claim and the store decides whether the saved ref is still present. No create
  key crosses this replacement.
- `RunWithoutId` models the legacy direct route. It may run Python on a Python
  session. A non-Python session receives an explicit refusal. The model begins
  this action after it can take the session lock; it does not model lock wait,
  execution results, or a new direct route with an explicit runtime id.

Weak fairness applies only to reporting worker bootstrap or recovery success or
failure. There is no fairness assumption for creating sessions, sending provider
requests, running blocks, or closing a turn. An idle state is permitted. The
owner must still decide how long the store retains an old digest after its last
claim ends. The model covers both presence and absence at reopen, not that
retention policy. It does not model session detail, list or snapshot routes,
public schemas, JS/TS, or the choice of tool names. Those routes must use the
same immutable `RuntimeId` in the implementation.

## Checks

EveryState standalone check, one worker, deadlock check on. Times are one
local sample. Depth counts the initial state. Failure counts are search prefixes.
The baseline has one legacy gateway, one key and one turn. The small proposal
has one modern gateway, one key and one turn. The adversarial proposal checks
legacy and modern endpoints, up to two turns, Python at two digests and Babashka
at one digest. A new boot catalog can omit Babashka and advance Python's digest.
Worker loss and recovery can repeat without changing the saved session binding.
One inherited prefix, one pre-create route change and one post-create reopen are
in scope. The small proposal can change route between two modern gateways.

| Configuration | Verdict | Distinct / generated | Depth | ms |
|---|---|---:|---:|---:|
| `RuntimeSelectionPrompt.cfg` (omitted id) | PASS, exhaustive | 17 / 47 | 7 | 2.23 |
| Inline raw create on old gateway (expected failure) | FAIL `ExplicitLegacyChoice` | 2 / 2 | 2 | 1.72 |
| Small proposal (inline bounds) | PASS, exhaustive | 9,550 / 74,504 | 15 | 245.51 |
| `RuntimeSelectionPrompt.adversarial.cfg` | PASS, exhaustive | 29,602 / 232,641 | 18 | 864.47 |

For the raw legacy check, replace `BaselineInit` with `RawLegacyInit` in the
baseline configuration and add `INVARIANT ExplicitLegacyChoice`. For the small
proposal, set `Gateways = {"modern"}` and `TurnLimit = 1` in the adversarial
configuration. Pass this configuration text to `t.check(path, config=...)`.

The proposal fault cases use the adversarial bounds without fairness. Each changes one guard or
transition. The checker reports the named invariant, not a parse error or a
deadlock. These cases show the following traces:

- `SendWithoutWorker`: build the prompt and tool, lose the worker, then send
  while recovery is still pending.
- `CarryInheritedRuntime`: carry a parent section and write the child's own
  section, then send both.
- `StaleProbe`: probe the initial gateway, change route, then admit a non-Python
  create using the initial gateway's receipt.
- `ReopenLatest`: save a Python v1 ref, select v2 and replace the gateway after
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
| `RunOtherRuntime` | FAIL `RunIsPythonOnly` | 142 / 366 | 4 | 2.36 |
| `SendWithoutWorker` | FAIL `ProviderHasWorker` | 3,621 / 17,134 | 8 | 42.55 |
| `CarryInheritedRuntime` | FAIL `NoInheritedRuntime` | 3,629 / 17,190 | 8 | 47.10 |
| `StaleProbe` | FAIL `CapabilityFromReceiver` | 128 / 331 | 4 | 2.46 |
| `ReopenLatest` | FAIL `ReopenExactOrRefuse` | 152 / 394 | 4 | 3.64 |
