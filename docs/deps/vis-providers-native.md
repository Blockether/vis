# vis-providers-native dependencies

| Name | Reason | WASM state | Size cost |
| --- | --- | --- | --- |
| vis-providers | Owns the transport port and request/response types. | The port builds for wasm32; this adapter is native. | Included in the thin-client measurement. |
| http, httparse | Validate request values and read HTTP/1.1 response heads. | Native transport only. | Already in the gateway server; included in the direct client measurement in [Size](../SIZE.md). |
| hyper-util | Match proxy environment settings. The native provider does not link its HTTP client. | Native transport only. | Already in the gateway server. The direct client with proxy support is 199,872 bytes smaller than Hyper with the same TLS verifier. |
| rustls, tokio-rustls | Use ring for TLS 1.2 and TLS 1.3 on the Tokio stream. | Native transport only. | See the full binary comparison in [Size](../SIZE.md). |
| rustls-platform-verifier | Verify certificates with system trust and accept an explicit PEM root bundle. | Native transport only. | The baseline Hyper probe replaced WebPKI roots and saved 64,816 macOS bytes. |
| tokio-tungstenite | Open Codex Responses WebSockets with custom headers and bounded frames. | Optional native `ws` feature. | Earlier probe: 66,640 bytes with `futures-util`; not linked by default. |
| futures-util | Poll WebSocket send and receive without spawning a worker. | Optional native `ws` feature. | Included in the earlier `ws` delta. |
| tokio | Connect sockets and bound credential helpers and timers. | Native adapter only. | Tokio already powers the gateway. |
| rcgen, tempfile, hyper, http-body-util | Generate certificates, write a temporary PEM and serve loopback HTTPS tests. | Test only. | No cost in the release build. |
| vis-model | Build the driver and its shared fleet. | Core driver builds for wasm32; this adapter is native. | Shared with any host that uses the driver. |
| vis-codec | Check the UUID shape of a thread cursor key. | Builds for wasm32. | The gateway already links the codec. |
| vis-core | Supply the routing and provider route ports. | Core ports build for wasm32; this adapter is native. | The gateway already links the core. |
| vis-engine | Prove complete scripted turns with the model driver. | Tests only. | No release cost. |
| vis-testkit | Validate native provider replies against the gateway schema. | Tests only. | No release cost. |
| serde_json | Parse credential and provider response files. | Builds for wasm32. | Already in the workspace; marginal cost not measured. |
| getrandom | Generate flow IDs, PKCE input and atomic file names. | Native provider usage only. | Native randomness is already used by the gateway. |
| rustix | Use POSIX record locks on shared credential files. | Unix only. | In the native dependency graph; marginal cost not measured. |
