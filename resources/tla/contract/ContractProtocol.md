# Gateway protocol admission

## Promise

A normal API call reaches the handler only when both peers support the advertised versions. An unversioned client gets HTTP 426 on that call. A discovery call can read the gateway version even if the client and gateway do not match.

## Current code

| Rule | Source |
|---|---|
| `protocol`, `min_client`, and `min_gateway` come from the handshake schema. The gateway builds its handshake from those constants. | `packages/vis-contract/resources/vis-contract/schema/gateway.json:12475–12513`; `packages/vis-contract/src/com/blockether/vis/contract/gateway.clj:9–19,383–390` |
| Read the request headers, reject an absent version, and compare the two floors. When a floor is absent, use that peer's version. | `src/com/blockether/vis/internal/gateway/runtime.clj:202–232`; `packages/vis-contract/src/com/blockether/vis/contract/gateway.clj:480–485,520–562` |
| Exempt probe routes. Other calls get 426 on a refusal. If the verdict throws instead, the error wrapper returns 500. | `packages/vis-contract/resources/vis-contract/schema/gateway.json:1819–1829,2194–2213`; `src/com/blockether/vis/internal/gateway/server.clj:1647–1686,1688–1703,2140–2148` |
| The TUI sends headers from the schema constants and checks both version floors in `/healthz`. | `apps/vis-tui-rs/crates/vis-tui-wire/src/client.rs` (`request`, `health`); `tests/contract.rs` (`http_uses_bearer_lease_and_protocol_headers`) |
| Companion sends schema-derived headers and checks the gateway version and minimum client version. | `apps/vis-companion/src/lib/compat.ts:16–41,63–88,153–164`; `apps/vis-companion/src/lib/gateway.ts:2098–2106` |
| SDK gets its constants from the schema. It sends its headers and compares the advertised integer version and floor from `/v1/capabilities`. | `vis-python-runtime:sdk/src/blockether/vis/_backend/_transport.py:20–21`; `vis-python-runtime:sdk/src/blockether/vis/_backend/gateway.py:157–169,315–316,677–683` |

## Bounds and results

One request, one gateway, one client, and versions 21 through 24. The current schema uses 23 for the version and the client floor, and 22 for the gateway floor. Other values test the rules for mixed versions. Zero is an absent value in the model. A floor does not exceed its own build version. The model checks client verdicts for complete integer handshakes only. It does not check malformed values or client-specific parsing. Authentication, route permissions, release warnings, and individual payload schemas are outside this model. An answer means the protocol gate lets the call through, not that the route succeeds.

`ContractProtocol.cfg` passed exhaustively (940 states). `UnversionedCallGets426`, `GatewayClientFloor`, and `ClientGatewayFloor` check refusals. `DiscoveryAlwaysAnswers`, `CompatibleCallAnswers`, and `ClientVerdictAgrees` check the other outcomes.

| Mutant | Failed invariant | Trace |
|---|---|---|
| `RequireVersion` | `UnversionedCallGets426` | An absent client version reaches numeric conversion and gives 500 instead of 426. |
| `ClientFloor` | `GatewayClientFloor` | A client below the gateway's floor reaches the handler. |
| `GatewayFloor` | `ClientGatewayFloor` | A gateway below the client's floor serves the call. |

Run `bin/check-tla --only contract/ContractProtocol` **and** `bin/check-tla --only contract/mutants/ContractProtocol` from the Vis root, or run `bin/check-tla --only contract/` for the whole contract.
