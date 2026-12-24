# vis-llm dependencies

| Name | Reason | Size cost |
| --- | --- | --- |
| serde | Read provider answers, saved cursors and route inputs as structs | Build-only derives. The workspace already has serde |
| serde_json | Provider errors and request payloads | Shared workspace crate, unmeasured alone |
| vis-codec | Hash thread identity and history without saving headers or messages. | Shared gateway SHA-256 |
| vis-contract | Status, limits, price and sign-in types, and the tolerant readers of foreign JSON | Shared contract crate. The gateway already links it |
| vis-engine | Turn and stream types. Scripted turn tests | Shared engine crate, unmeasured alone |
| vis-llm-providers | Provider catalog, codecs and routing | Shared engine crate, unmeasured alone |
| vis-gateway-core (`native`) | Supply the routing and provider route ports. | The gateway already links the core. |
| http, httparse (`native`) | Validate request values and read HTTP/1.1 response heads. | Shared with the gateway server. Included in the direct client measurement |
| hyper-util (`native`) | Match proxy environment settings (client off) | Shared with server. Direct client with proxy support saved 199,872 bytes over Hyper with the same verifier |
| rustls, tokio-rustls (`native`) | TLS 1.2 and 1.3 with ring on Tokio | Direct client with platform verification: 6,193,600 stripped Micro bytes on macOS arm64, Rust 1.100.1 |
| rustls-platform-verifier (`native`) | System trust or explicit PEM roots | Saved 64,816 macOS bytes by replacing WebPKI roots in Hyper |
| tokio (`native`) | Connect sockets and bound credential helpers and timers. | Tokio already powers the gateway. |
| getrandom (`native`) | Generate flow IDs, PKCE input and atomic file names. | Native randomness is already used by the gateway. |
| rustix (`native`) | Use POSIX record locks on shared credential files. | Shared native crate, unmeasured alone |
| tokio-tungstenite (`native-websocket`) | Open Codex Responses WebSockets with custom headers and bounded frames. | 66,640 bytes with `futures-util` in the probe. On in `vis-gateway-server`, as Codex uses WebSockets first |
| futures-util (`native-websocket`) | Poll WebSocket send and receive without spawning a worker. | Included in the `native-websocket` measurement |
| rcgen, tempfile, hyper, http-body-util (test only) | Generate certificates, write a temporary PEM and serve loopback HTTPS tests. | No cost in the release build. |
| vis-testkit (test only) | Validate native provider replies against the gateway schema. | No release cost. |

The default build has no I/O. The `native` feature adds the module `vis_llm::native`: the HTTP/1.1 and TLS transport, provider credentials and OAuth flows of the host.
