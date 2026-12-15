# Store crates

| Crate | Role |
| --- | --- |
| [`vis-store`](vis-store/) | The storage port: the `Store` trait, its row types and typed errors |
| [`vis-store-sqlite`](vis-store-sqlite/) | The SQLite backend and its schema |

The gateway reaches durable state only through `vis_store::Store`. It chooses
the backend once, at start (`crates/gateway/vis-gateway-server/src/store/backend.rs`).
