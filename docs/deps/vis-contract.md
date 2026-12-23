# vis-contract dependencies

| Crate | Why | Size cost |
| --- | --- | --- |
| `serde` | Encode and decode language results, Tasks and team rows | Already in the gateway; adds only the codecs of the types in use. |
| `serde_json` | Check exact wire values | Test only. |
| `vis-testkit` | Validate language results against the offline contract | Test only. |
| `schemars` | Describe grouped findings in extension manifests | Optional; already linked in manifest builds |
