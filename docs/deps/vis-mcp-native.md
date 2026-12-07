# vis-mcp-native dependencies

| Dependency | Use | WASM | Size cost |
| --- | --- | --- | --- |
| `vis-providers` | Existing outbound HTTP port | Yes | Not a second native HTTP or TLS stack |
| `vis-codec` | JSON and SSE framing | Yes | Already used by the gateway |
| `vis-core` | MCP inventory, errors and clock port | Yes | Already used by the gateway |
| `serde_json` | Wire messages | Yes | Shared with the gateway |

| `vis-providers-native` | macOS loopback test, uses the production HTTP port | No | Test only |
| `tokio`, `hyper`, `hyper-util`, `http-body-util` | macOS loopback server and test runtime | No | Test only |

The adapter is not part of either default binary. The live host selects the HTTP transport.
