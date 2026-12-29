# vis-contract dependencies

| Crate | Why | Size cost |
| --- | --- | --- |
| `serde` | Encode and decode the types that `vis-gen` writes from `contract/schema` | Already in the gateway; adds only the codecs of the types in use. |
| `serde_json` | Hold the JSON that the contract leaves open, and read a union field whose type depends on its variant | Already in the gateway. |
| `base64` | The bytes that JSON carries, for the gateway, the runtimes and the store | Already in the gateway. Two to three times as fast as the code that it replaces. |
| `vis-testkit` | Validate language results against the offline contract | Test only. |
| `schemars` | Describe grouped findings in extension manifests | Optional; already linked in manifest builds |
