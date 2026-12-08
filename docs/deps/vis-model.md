# vis-model dependencies

| Name | Reason | Size cost |
| --- | --- | --- |
| serde_json | Provider errors and request payloads | Shared workspace crate, unmeasured alone |
| vis-codec | Hash thread identity and history without saving headers or messages. | Shared gateway SHA-256 |
| vis-engine | Turn and stream types | Shared engine crate, unmeasured alone |
| vis-providers | Provider catalog, codecs and routing | Shared engine crate, unmeasured alone |
