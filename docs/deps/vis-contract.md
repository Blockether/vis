# vis-contract dependencies

| Crate | Why | Size cost |
| --- | --- | --- |
| `serde` | Encode and decode typed language results | Already in the gateway; adds only the result codecs. |
| `serde_json` | Check exact language result wire values | Test only. |
| `vis-testkit` | Validate language results against the offline contract | Test only. |
| `schemars` | Describe grouped findings in extension manifests | Optional; already linked in manifest builds |
