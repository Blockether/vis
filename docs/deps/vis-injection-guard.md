# vis-injection-guard dependencies

| Dependency | Use | Size cost |
| --- | --- | --- |
| `vis-gateway-core` | Host inspection port and verdicts | Shared with the turn engine |
| `vis-llm-providers` | Inspect canonical messages before encoding | No transport |
| `vis-codec` (native) | Hash masked results for the verdict cache | Shared SHA-256 |
| `vis-inference-c` (native) | Score text with the pinned classifier | Shares the gateway's C engine; no model weights embedded |
| `tokio` (native and tests) | Bound concurrent scoring and keep it off the event loop | Shared gateway runtime |
