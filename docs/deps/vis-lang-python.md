# vis-lang-python dependencies

| Dependency | Why | Size cost |
|---|---|---|
| serde | Tool arguments and result shapes | Already in the gateway |
| serde_json | JSON results and the declaration | Already in the gateway |
| vis-extension | Worker protocol, tool declarations, jailed shells and the call context | Already in the gateway |
| vis-lang | Shared result shapes, jailed runs and project file walks | Already in the gateway |
| quick-xml | Reads pytest's JUnit XML for counts and failures | Small; pure Rust, only memchr below it |

Ruff, pytest, coverage and the interpreter are the project's own tools, not crate dependencies.
