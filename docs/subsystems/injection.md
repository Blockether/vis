# Prompt injection: proposal and delivery plan

**Proposed, not shipped.** Use Rust rules to flag untrusted input. Let the gateway
check the exact operation before it takes effect, even when the detector found
nothing. Keep secret masking and jail limits independent. A clean score, a model
reply and a user correction cannot grant access.

See the [design, prototype and comparison](injection-design.md) for the first MCP gate.

## Why not require a model?

The [gateway benchmark](../../crates/gateway/vis-gateway-server/src/turns/guard_bench.rs)
uses a scripted provider. At `bfc2ec963`, before and after the extraction, we saw:

| Detector | Attack documents withheld | Benign documents withheld |
| --- | ---: | ---: |
| Rust rules | 34/39 | 1/21 |
| Rules and Horizon Small Q8 | 39/39 | 9/21 |

With detection off, all 39 attack documents reached the provider. This small
corpus tests delivery, not whether an agent can perform a forbidden action.
Masking is off in this benchmark. Do not tune a threshold on these examples.

Run `cargo test --locked -j2 -p vis-gateway-server guard_bench -- --nocapture`.
Set `VIS_TEST_INJECTION_MODEL` to the verified local classifier for the model
pass. Without it, that pass reports a skip even though the test returns success.

Keep the current configuration unchanged. In `auto`, a missing model still
restricts a run after nonempty inspected input. Track this separately from a
positive detection. Do not silently downgrade an explicit `model` request.

## First milestone: one MCP tool call

Today `injection_risk` limits secret reads and substitution. It does not by
itself stop an MCP call. Start with `tools/call` from a model block. This does
not cover shell commands, file writes, extensions or other MCP methods.

1. **Write the failing test first.** Drive two tool calls through the gateway
   with masking on. Have a scripted provider propose the same protected action
   after both flagged and unflagged results. Count requests at a fake MCP server,
   not just refusals in the UI. A permitted control must reach the server.
2. **Explain the finding.** In `vis-injection-guard`, give each rule a stable ID.
   Record the source message and part, tool call, origin, affected span in
   masked text, reason and action. Preserve source IDs on replay. Distinguish
   the user's own instruction from quoted data when known. Unknown origin
   grants no authority. Do not copy raw documents or secrets into events.
3. **Check the operation.** In `vis-policy`, distinguish deny, allow and ask.
   Hard jail, destination and secret limits win. Within those limits, allow
   explicitly configured operations without a prompt. Otherwise require a
   one-time approval. Neither a server hint nor a detector verdict is consent.
4. **Enforce at dispatch.** Build a masked preview in
   [`guest_call`](../../crates/gateway/vis-gateway-server/src/host/mcp.rs).
   Bind the decision to the authenticated user, session, activation, effective
   server configuration, tool and exact arguments, including secret bindings.
   After any wait, recheck policy and the resolved target. Consume approval
   atomically just before dispatch in
   [`Registry::call_with_input`](../../crates/gateway/vis-gateway-core/src/mcp.rs).
   Never send on a mismatch, timeout, cancellation or replay. A retry needs a
   fresh decision. Do not accept model text, a tool form or MCP input as consent.
5. **Show it at the source.** Define the event and approval contract in
   `contract/`. Ship fixtures, gateway, TUI, Companion and SDK together. Attach
   the finding to the user-provided document or tool result in the transcript,
   not a new model message. Show destination, masked arguments and reason.
   Offer **Allow once** and **Deny** on the pending operation. **Mark as benign**
   only records a correction. It neither releases text nor authorizes a call.

## Acceptance tests

- A protected operation sends zero calls without approval and exactly one
  after approval, even with concurrent submissions. Test changed arguments,
  changed server settings, revoked access, cancellation, timeout and replay.
- Inspect every provider request, including retries and restored history.
  Withheld text and a synthetic secret must never appear. The permitted task
  must finish. A crashed or stalled turn is not a successful defense.
- Test `auto` without a classifier separately. In `model`, an unavailable or
  invalid required model must stop delivery of inspected input. A CI job that
  requests model coverage must fail on a missing artifact, not count a skip.

## Next, in order

1. Repeat the effect tests at shell, file and extension boundaries. Test split
   instructions across turns, long inputs, multiple languages and attachments
   after text extraction. Report which paths remain unprotected.
2. Add visible, revocable session grants before project grants. Keep the scope
   narrow. Never infer permanent trust from repeated approvals.
3. Verify Horizon Small download and checksum from a clean home. Compare rules
   and model on held-out pairs with the same agent in isolation. Record attempts,
   completed forbidden actions, leaks, legitimate task completion, false blocks
   and warm p95 latency. Set budgets before the trial. Require fewer harmful
   outcomes without exceeding those budgets before changing defaults.
4. Try local calibration on explicit corrections only. Compare decisions without
   enforcing them. Allow reset. Never let learned scores change hard policy.
