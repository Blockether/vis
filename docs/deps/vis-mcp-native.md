# vis-mcp-native dependencies

| Dependency | Use | Size cost |
| --- | --- | --- |
| `vis-providers` | Existing outbound HTTP port | Not a second native HTTP or TLS stack |
| `vis-codec` | JSON and SSE framing | Already used by the gateway |
| `vis-core` | MCP inventory, errors and clock port | Already used by the gateway |
| `serde_json` | Wire messages | Shared with the gateway |
| `vis-providers-native` | macOS loopback test, uses the production HTTP port | Test only |
| `tokio`, `hyper`, `hyper-util`, `http-body-util` | macOS loopback server and test runtime | Test only |

The adapter is not part of either default binary. The live host selects the HTTP transport.
