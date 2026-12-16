# Runtime host reply retry

This model describes the retired embedded runtime. See the [original code map and tests](https://github.com/Blockether/vis-python-runtime/blob/8e1001fb9945933be288611cc248972a0ff44d86/resources/tla/runtime/RuntimeHostReplyRetry.md).

## Assumptions and bounds

The model has one native thread and two callbacks for one `SessionId`. Both use
the same tool name and JSON payload. `InvocationId` is the C call ID for the block.
`CallbackId` is the identity of one logical callback in the model. The same
`CallbackId` applies to both upcalls in a buffer retry. Java does not receive
that identity. The model uses a small or large reply and omits host exceptions,
JSON parsing, socket transport, and nested upcalls. It models the binding with
discard support, not the legacy C ABI entry point.

The small config uses different invocation IDs. The adversarial config lets both
callbacks use one invocation ID. Both pass exhaustively in 27 states.

## Results

| Property | Rule | Mutant |
|---|---|---|
| `NoStaleReply` | A delivered reply comes from the current callback. | `ignoreAbortCleanup` keeps the reply on abort. With a shared invocation, the next callback can use that reply. |
| `InvokeOnce` | A buffer retry does not execute the host function again. | `ignorePendingReply` removes use of the cached reply. |
| `InterruptBeforeDelivery` | An upcall with a pending interrupt does not deliver a reply. | `ignoreFirstInterrupt` removes the first check. `ignoreRetryInterrupt` removes the retry check. |

Run `scripts/check-tla --only RuntimeHostReplyRetry` from the runtime root.
