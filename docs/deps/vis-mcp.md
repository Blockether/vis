# vis-mcp dependencies

| Dependency | Use | Size cost |
| --- | --- | --- |
| `vis-llm-providers` | Existing outbound HTTP port | Shared HTTP and TLS stack |
| `vis-codec` | JSON and SSE framing | Already used by the gateway |
| `vis-gateway-core` | MCP inventory, errors and clock port | Already used by the gateway |
| `vis-contract` | Type of an MCP server definition, readers of foreign JSON | Already used by the gateway |
| `serde` (`derive`) | Types of the answers of a server | Shared with the gateway |
| `serde_json` | Wire messages | Shared with the gateway |
| `vis-llm` (`native`) | macOS loopback test of production HTTP | Test only |
| `tokio`, `hyper`, `hyper-util`, `http-body-util` | macOS loopback server and test runtime | Test only |

The gateway links the adapter and supplies its HTTP transport.
