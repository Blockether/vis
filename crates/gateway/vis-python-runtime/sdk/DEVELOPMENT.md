# SDK development

The package name is `vis-agent`. The import name is `blockether.vis`.

From `crates/gateway/vis-python-runtime`:

```sh
uv sync --inexact   # makes .venv with the SDK and the test tools
uv run pytest       # all tests, with 4 workers
```

`uv run pytest test/session_guide_test.py::NAME` starts no workers. `-n` sets another number.
Check types with `uv run pyright sdk/src resources package scripts` and style with `uv run ruff check`.

The SDK is an editable install. It reads its sources and the contract from this checkout, so a
change needs no reinstall. The wheel has its own copy of the contract.

Maintain the view builders in `sdk/src/blockether/vis/_ui_generated.py`. Keep their test rows
and source plans in `sdk/src/blockether/vis/_builders.json`.
To regenerate the wire types in `_types_generated.py`, run `cargo run --bin vis-gen`.

`VIS_TEST_LOCAL_COMMAND` can select a built Vis engine for the live tests.
