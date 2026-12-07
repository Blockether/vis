# vis-providers-native dependencies

| Name | Reason | Size cost |
| --- | --- | --- |
| vis-providers | Owns the transport port and request/response types. | Included in the thin-client measurement. |
| http, httparse | Validate request values and read HTTP/1.1 response heads. | Already in the gateway server; included in the direct client measurement in [Size](../SIZE.md). |
| hyper-util | Match proxy environment settings. The native provider does not link its HTTP client. | Already in the gateway server. The direct client with proxy support is 199,872 bytes smaller than Hyper with the same TLS verifier. |
| rustls, tokio-rustls | Use ring for TLS 1.2 and TLS 1.3 on the Tokio stream. | See the full binary comparison in [Size](../SIZE.md). |
| rustls-platform-verifier | Verify certificates with system trust and accept an explicit PEM root bundle. | The baseline Hyper probe replaced WebPKI roots and saved 64,816 macOS bytes. |
| tokio-tungstenite | Open Codex Responses WebSockets with custom headers and bounded frames. | Earlier probe: 66,640 bytes with `futures-util`; not linked by default. |
| futures-util | Poll WebSocket send and receive without spawning a worker. | Included in the earlier `ws` delta. |
| tokio | Connect sockets and bound credential helpers and timers. | Tokio already powers the gateway. |
| rcgen, tempfile, hyper, http-body-util | Generate certificates, write a temporary PEM and serve loopback HTTPS tests. | No cost in the release build. |
| vis-model | Build the driver and its shared fleet. | Shared with any host that uses the driver. |
| vis-codec | Check the UUID shape of a thread cursor key. | The gateway already links the codec. |
| vis-core | Supply the routing and provider route ports. | The gateway already links the core. |
| vis-engine | Prove complete scripted turns with the model driver. | No release cost. |
| vis-testkit | Validate native provider replies against the gateway schema. | No release cost. |
| serde_json | Parse credential and provider response files. | Already in the workspace; marginal cost not measured. |
| getrandom | Generate flow IDs, PKCE input and atomic file names. | Native randomness is already used by the gateway. |
| rustix | Use POSIX record locks on shared credential files. | In the native dependency graph; marginal cost not measured. |
