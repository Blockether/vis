# vis-model dependencies

| Name | Reason | Size cost |
| --- | --- | --- |
| serde_json | Read provider error data and build request payloads. | Already in the workspace; marginal cost not measured. |
| vis-codec | Hash thread identity and history without saving headers or messages. | The gateway already links SHA-256. See `docs/SIZE.md` for the release measurement. |
| vis-engine | Supply the model adapter with turn and stream types. | Already part of the engine; marginal cost not measured. |
| vis-providers | Use the provider catalog, codecs and routing policy. | Already part of the engine; marginal cost not measured. |
