# vis-guest dependencies

| Name | Reason | Size cost |
| --- | --- | --- |
| serde | Typed guest frames | Build-only derives, shared runtime code |
| serde_json | JSON Lines and JSON text in Python replies | Shared JSON code only |
| vis-testkit (test only) | Contract checks for descriptors and frames | None in releases. |
