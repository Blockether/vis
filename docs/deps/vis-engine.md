# Engine dependencies

| Dependency | Use | Size cost |
| --- | --- | --- |
| serde | Turn and transcript DTOs. | Shared, plus DTO code |
| serde_json | Contract wire values. | Already linked |
| similar | Name the lines of the rules that changed during a session. | Already linked by `vis-tools` |
| vis-codec | Prompt digests. | Shared SHA-256 |
| vis-config | Automatic titles from merged `titling:` settings | Already linked by every host |
| vis-gateway-core | Shared system prompt parts and order | Existing gateway assembly code |
| vis-injection-guard | Inspect masked requests before encoding | No native classifier or runtime in the engine alone |
| vis-llm-providers | Canonical request, stream and error data. | Shared types without transport |
| vis-testkit | Offline wire checks. | No release cost. |
