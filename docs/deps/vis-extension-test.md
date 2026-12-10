# vis-extension-test dependencies

| Dependency | Why | Size cost |
|---|---|---|
| serde_json | Construct and compare scripted JSON frames | Test host only |
| tokio | In-memory pipes and test timeouts | Test host only; the timing example also uses process I/O |
| vis-extension | Run the real SDK codec and worker | Test host only |
| serde | Derive integration test argument types | Dev dependency only |
