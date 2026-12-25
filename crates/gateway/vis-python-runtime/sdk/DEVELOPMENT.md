# SDK development

The package name is `vis-agent`. The import name is `blockether.vis`.

From `crates/gateway/vis-python-runtime`, with a virtual environment active:

1. Install the SDK and the test tools: `uv pip install ./sdk pytest pytest-xdist ruff pyright`.
2. Run `python -m pytest -n 4 sdk/tests`. Without `-n 4` the tests need three times as long.

Maintain the view builders in `sdk/src/blockether/vis/_ui_generated.py`. Keep their test rows
and source plans in `sdk/src/blockether/vis/_builders.json`.
To regenerate the wire types, run `python sdk/tests/test_contracts.py` with the SDK installed.

The wheel and tests use the contract from this checkout. Reinstall after contract changes.
`VIS_TEST_LOCAL_COMMAND` can select a built Vis engine for the live tests.
