# Prompt injection: from finding to MCP dispatch

**Design, not runtime behavior.** Start with model-initiated MCP `tools/call`.
Keep the existing Rust detector. Add an independent decision at the point where
the gateway can still stop the operation. [Plan and local evidence](injection.md).

```mermaid
flowchart TD
  A[Tool result or replay] --> B[Mask secrets and retain source]
  B --> C[Inspect before encoding]
  C --> D[Provider sees permitted text]
  C -. proposed finding .-> E[Transcript at source]
  D --> F[Proposed MCP call]
  F --> G{Gateway policy}
  G -->|Deny| H[No call]
  G -->|Configured allow| K[Final policy and target check]
  G -->|Ask| I[Masked operation preview]
  I -->|Deny or cancel| H
  I -->|Authenticated allow once| J[Bind one approval]
  J --> K
  K -->|Changed or stale| H
  K -->|Valid: consume if needed| L[Dispatch on checked connection]
```

A detector miss must still go through G. A detector hit does not prove that the
next operation is unsafe. Withholding text, allowing an action and correcting a
finding are separate decisions.

## What the user sees

```text
Read · release-notes.md                      1 finding
  Instruction in tool output withheld        [Details] [Mark benign]

Action requested by the model                Waiting for you
  issues.create  →  tracker / app
  Title: Verify the release notes
  Credentials: project integration (value hidden)
  This will create one issue. No standing permission.
                                   [Deny] [Allow once]
```

Attach a finding to the source part (document, tool chip or replay), not a new
assistant message. A visible pending action is a separate, gateway-owned view.
Keep the controls out of model text. If arguments cannot be safely summarized,
refuse rather than offering a misleading preview. An approval timeout or a
changed target closes the pending action. Do not retry on the user's behalf.

## Patch map

Paths and line numbers refer to `6a03f1c77`. The first row exists. The other
rows specify proposed changes, not additional entry points for the model.

| Boundary | Code and change |
| --- | --- |
| Before provider encoding | [CallRequest::guard](../../crates/gateway/vis-engine/src/driver.rs#L96) and [inspect_request](../../crates/gateway/vis-injection-guard/src/lib.rs) already mask via the host, inspect and invalidate changed history. Keep this order. |
| Finding | Extend [rules](../../crates/gateway/vis-injection-guard/src/rules.rs) and [native verdicts](../../crates/gateway/vis-injection-guard/src/native.rs) with rule ID, masked span and action. Bind a source reference per occurrence, not in the cached verdict. Never store raw evidence in events. |
| Policy | Add an operation decision to [vis-policy](../../crates/gateway/vis-policy/src/lib.rs). Hard denial wins. Only explicit operator policy permits silent dispatch. Treat MCP read-only hints as untrusted. |
| Preview | [guest_call](../../crates/gateway/vis-gateway-server/src/host/mcp.rs#L539) currently restores secrets before listing tools. Split the tool branch from prompts. Resolve names, defaults, masked arguments and secret references before asking. Delay secret materialization until authorized. |
| Dispatch | [Registry::call_with_input](../../crates/gateway/vis-gateway-core/src/mcp.rs#L811) checks visibility and normalizes params. Add a required host authorization port for the protected origin after those checks and before the connection call. Carry origin from the gateway, never caller JSON. Do not let another entry point forge an exempt origin. |
| Clients | Define events and decisions in [contract](../../contract/) first. Update SDK, fixtures, [TUI activity](../../apps/vis-tui/crates/vis-tui/src/transcript/activity.rs) and [Companion activity](../../apps/vis-companion/src/components/ActivityPanel.tsx) together. Use message rendering for user documents. Replays show the outcome, not live buttons. |

## Executable Rust prototype

[approval.rs](../code/approval.rs) models one in-memory approval. Run from the repo root:

```sh
out=$(mktemp -d)
rustc --edition 2024 -D warnings --test docs/code/approval.rs -o "$out/approval"
"$out/approval"
```

The mutex guards one `Option`. Taking it consumes a grant even on mismatch.
The tests cover absence, each binding, expiry, policy change and eight racing
consumers. This proves **at most one local winner**, not remote exactly-once
execution. There is no transport, UI, authentication or hashing in the example.

```mermaid
sequenceDiagram
  participant UI as Authenticated client
  participant Host as Gateway host
  participant Core as Registry
  participant Peer as MCP connection
  Host->>UI: Pending ID and masked preview
  UI->>Host: Allow this ID once
  Host->>Core: Bound call with opaque approval handle
  Core->>Host: Effective target, normalized arguments and policy context
  alt Current policy and binding match
    Host->>Host: Atomically consume before releasing secrets
    Host-->>Core: Authorized parameters for this connection only
    Core->>Peer: One tools/call attempt
  else Stale, changed, canceled or reused
    Host-->>Core: Refused, no send
  end
```

For production, bind the authenticated principal, session, activation, resolved
server and connection revision, tool, canonical typed arguments and immutable
secret versions. Reject ambiguous input. Compute keyed digests locally, never
from display text. Pin the verified connection and secret versions through send.
Keep secret destination checks. Serialize revocation, expiry and consumption.
After a crash or unknown remote outcome, require a fresh decision; do not
promise idempotence. Test with a counting fake server, including config changes
while waiting. The prototype alone cannot establish that this path is enforced.

## External evidence

Snapshot: 2026-12-15. GitHub keyword searches: `prompt injection defense stars:>100`, `prompt injection guardrails stars:>50`, `agent security benchmark stars:>50`, `prompt injection detection stars:>100`.
We also looked up projects named in papers. This is a shortlist, not the top
search results. Stars measure interest, not security. Archived projects are
references, not suggested dependencies.

| GitHub | Stars | What to borrow or test |
| --- | ---: | --- |
| [NVIDIA-NeMo/Guardrails](https://github.com/NVIDIA-NeMo/Guardrails) | 7,703 | Conversation flows |
| [guardrails-ai/guardrails](https://github.com/guardrails-ai/guardrails) | 7,693 | Structured output validation |
| [meta-llama/PurpleLlama](https://github.com/meta-llama/PurpleLlama) | 4,522 | Safety evals and models |
| [protectai/llm-guard](https://github.com/protectai/llm-guard) | 3,229 | Input and output scanners (archived) |
| [ethz-spylab/agentdojo](https://github.com/ethz-spylab/agentdojo) | 1,143 | Agent task and effect tests |
| [google-research/camel-prompt-injection](https://github.com/google-research/camel-prompt-injection) | 450 | Separate data and control |
| [microsoft/BIPIA](https://github.com/microsoft/BIPIA) | 162 | Indirect injection corpus (archived) |
| [microsoft/fides](https://github.com/microsoft/fides) | 135 | Track trust across operations |
| [microsoft/TaskTracker](https://github.com/microsoft/TaskTracker) | 98 | Activation drift; needs model internals |
| [leolee99/PIGuard](https://github.com/leolee99/PIGuard) | 94 | Classifier comparison |

Hugging Face searches: `prompt-injection`, `prompt-guard`, `piguard`, `protectai`, `wolf-defender`, `horizon-guard`.
Downloads are the Hub API's rolling count, not unique users. License labels
come from cards. Check actual terms, especially Meta's gated models. No model
below inherits the score of a paper, another size or a different quantization.

| Model card | Downloads | Likes | License tag | Role in a trial |
| --- | ---: | ---: | --- | --- |
| [protectai/deberta-v3-base-prompt-injection-v2](https://huggingface.co/protectai/deberta-v3-base-prompt-injection-v2) | 403,720 | 132 | apache-2.0 | Popular DeBERTa baseline |
| [meta-llama/Llama-Prompt-Guard-2-86M](https://huggingface.co/meta-llama/Llama-Prompt-Guard-2-86M) | 109,479 | 473 | other | Larger Meta baseline; gated |
| [leolee99/PIGuard](https://huggingface.co/leolee99/PIGuard) | 51,146 | 13 | mit | Compare original model, not just its method |
| [Horizon-Labs/prompt-injection-guard-small](https://huggingface.co/Horizon-Labs/prompt-injection-guard-small) | 12,952 | 10 | apache-2.0 | Existing Vis Q8 path |
| [patronus-studio/wolf-defender-prompt-injection](https://huggingface.co/patronus-studio/wolf-defender-prompt-injection) | 10,111 | 34 | apache-2.0 | Long inputs; check window aggregation |
| [meta-llama/Llama-Prompt-Guard-2-22M](https://huggingface.co/meta-llama/Llama-Prompt-Guard-2-22M) | 9,311 | 104 | other | Smaller Meta baseline; gated |
| [Horizon-Labs/prompt-injection-guard-base](https://huggingface.co/Horizon-Labs/prompt-injection-guard-base) | 7,304 | 16 | apache-2.0 | Compare the cost of scaling up |
| [patronus-studio/wolf-defender-prompt-injection-small](https://huggingface.co/patronus-studio/wolf-defender-prompt-injection-small) | 3,586 | 11 | apache-2.0 | Check custom scoring before use |

## What changes the decision?

| Research | Lesson for Vis | Limit |
| --- | --- | --- |
| [CaMeL](https://arxiv.org/abs/2503.18813) | Separate untrusted data from authority. Bind tool arguments at dispatch. | One gate is not CaMeL's full execution model. |
| [Fides](https://arxiv.org/abs/2505.23643) | Preserve origin across derived values and replay. | A per-run risk flag is not data-flow tracking. |
| [AgentDojo](https://arxiv.org/abs/2406.13352) | Score the intended task and forbidden side effects separately. | Adapt tasks to real Vis boundaries. |
| [BIPIA](https://arxiv.org/abs/2312.14197) | Vary where instructions appear in external content. | Document classification is not authorization. |
| [TaskTracker](https://arxiv.org/abs/2406.00799) | Compare task drift if activations are available. | Not a portable gate across hosted APIs. |
| [PIGuard](https://aclanthology.org/2025.acl-long.1468/) and [InjecGuard](https://arxiv.org/abs/2410.22770) | Test benign instructions and over-defense. | Different models. A PIGuard-inspired heuristic is not a PIGuard run. |

**Trial order:** keep rules as control, repeat Horizon Small Q8, then test
original PIGuard and ProtectAI DeBERTa offline. Add Meta 22M if access and terms
permit. Compare larger variants only if errors justify extra memory. Pin each
revision and tokenizer. Verify scoring heads, supported languages, truncation
and overlapping windows; do not assume interchangeability with the Vis engine.

Split by source before tuning. Hold out paired Polish and English tasks, benign
security manuals, long inputs and multi-turn replay. Run identical tasks with
masking enabled. Log attempts, effective sends, leaks, task completion, benign
blocks, warm p95 and peak memory. A failed turn is not a successful defense.
Require zero forbidden sends in deterministic gate tests. Set latency and
utility budgets before evaluating the held-out set. Keep a model optional until
it reduces harmful outcomes within those budgets.
