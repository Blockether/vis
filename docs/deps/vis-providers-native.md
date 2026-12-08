# vis-providers-native dependencies

| Name | Reason | Size cost |
| --- | --- | --- |
| vis-providers | Transport port and request and response types | Included in the direct client measurement |
| http, httparse | Validate request values and read HTTP/1.1 response heads. | Shared with the gateway server. Included in the direct client measurement |
| hyper-util | Match proxy environment settings (client off) | Shared with server. Direct client with proxy support saved 199,872 bytes over Hyper with the same verifier |
| rustls, tokio-rustls | TLS 1.2 and 1.3 with ring on Tokio | Direct client with platform verification: 6,193,600 stripped Micro bytes on macOS arm64, Rust 1.100.1 |
| rustls-platform-verifier | System trust or explicit PEM roots | Saved 64,816 macOS bytes by replacing WebPKI roots in Hyper |
| tokio-tungstenite | Open Codex Responses WebSockets with custom headers and bounded frames. | 66,640 bytes with `futures-util` in the probe. Off by default |
| futures-util | Poll WebSocket send and receive without spawning a worker. | Included in the `ws` measurement |
| tokio | Connect sockets and bound credential helpers and timers. | Tokio already powers the gateway. |
| rcgen, tempfile, hyper, http-body-util | Generate certificates, write a temporary PEM and serve loopback HTTPS tests. | No cost in the release build. |
| vis-model | Build the driver and its shared fleet. | Shared with any host that uses the driver. |
| vis-codec | Check the UUID shape of a thread cursor key. | The gateway already links the codec. |
| vis-core | Supply the routing and provider route ports. | The gateway already links the core. |
| vis-engine | Prove complete scripted turns with the model driver. | No release cost. |
| vis-testkit | Validate native provider replies against the gateway schema. | No release cost. |
| serde_json | Parse credential and provider response files. | Shared workspace crate, unmeasured alone |
| getrandom | Generate flow IDs, PKCE input and atomic file names. | Native randomness is already used by the gateway. |
| rustix | Use POSIX record locks on shared credential files. | Shared native crate, unmeasured alone |
