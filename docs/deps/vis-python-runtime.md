# vis-python-runtime dependencies

| Dependency | Use | Size cost |
| --- | --- | --- |
| `serde_json` | Decode the interpreter probe | Already linked by `vis-gateway-server` |
| `pytest-xdist` (tests only) | Run the Python tests on four workers: 15 s, not 45 s | None. No package contains it |
