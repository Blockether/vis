# vis-transport dependencies

| Name | Reason | Size cost |
| --- | --- | --- |
| rustls, tokio-rustls | TLS 1.2 and 1.3, ring and ALPN over the caller's stream. | Moved from vis-llm native. No second TLS stack. |
| rustls-platform-verifier | Platform verification with optional extra PEM roots. | Same verifier as before. No bundled CA list. |
| tokio | Async read and write traits. | Already used by tokio-rustls. |
