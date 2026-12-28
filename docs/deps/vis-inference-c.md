# vis-inference-c dependencies

This crate builds the C speech engine in `c/` into the binary. It needs no sidecar library.

| Dependency | Use | Size cost |
| --- | --- | --- |
| `cc` (build only) | Compile `c/src`, in parallel, and one kernel table per instruction set | None at run time; the engine adds about 300 KB |

The engine is based on [tstt](https://github.com/spelabs-ai/tstt) by SPE Labs (MIT); see `NOTICE`.
