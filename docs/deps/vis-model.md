# vis-model dependencies

| Name | Reason | WASM state | Size cost |
| --- | --- | --- | --- |
| serde_json | Read provider error data and build request payloads. | Builds for wasm32. | Already in the workspace; marginal cost not measured. |
| vis-codec | Hash thread identity and history without saving headers or messages. | Builds for wasm32. | The gateway already links SHA-256. See `docs/SIZE.md` for the release measurement. |
| vis-engine | Supply the model adapter with turn and stream types. | Builds for wasm32. | Already part of the engine; marginal cost not measured. |
| vis-providers | Use the provider catalog, codecs and routing policy. | Builds for wasm32. | Already part of the engine; marginal cost not measured. |
