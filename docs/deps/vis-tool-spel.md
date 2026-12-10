# vis-tool-spel dependencies

| Dependency | Use | Size cost |
| --- | --- | --- |
| `serde_json` | Read the embedded declarations and expose JSON tool results | Shared with the gateway |
| `rusqlite` (`bundled`) | Read the selected installation without migrating state | Shares the gateway's bundled SQLite |
