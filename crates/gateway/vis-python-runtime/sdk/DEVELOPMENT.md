# SDK development

The package name is `vis-agent`. The import name is `blockether.vis`.

From `crates/gateway/vis-python-runtime`:

```sh
uv sync --inexact   # makes .venv with the SDK and the test tools
uv run pytest       # all tests, with 4 workers
```

`uv run pytest test/session_guide_test.py::NAME` starts no workers. `-n` sets another number.
Check types with `uv run pyright sdk/src resources package scripts` and style with `uv run ruff check`.
`uv run pyright -p sdk` uses the stricter settings of the published SDK. Its files in the `strict` list
of `sdk/pyproject.toml` pass all rules. When one more file passes, add it to the list.

The SDK is an editable install. It reads its sources and the contract from this checkout, so a
change needs no reinstall. The wheel has its own copy of the contract.

Maintain the view builders in `sdk/src/blockether/vis/_ui_generated.py`. Keep their test rows
and source plans in `sdk/src/blockether/vis/_builders.json`.
To regenerate the wire types in `_types_generated.py`, run `cargo run --bin vis-gen`.

Name the type of each value. A shape of the contract has a type in `_types_generated.py`. Open data has a
named type in `_wire.py`, such as `JSONObject`. Ruff and the rule `sdk-loose-json` refuse `Any`, and the
rule also refuses `Mapping[str, object]`, `dict[str, object]` and `**name: object`.
Give keyword arguments `Unpack` of a `TypedDict`. For an operation that sends them in its request body,
`vis-gen` writes that class from the body in the contract, such as `SessionSendOptions`.
A builder of `ui` gives a `BuiltNode`. A parameter that takes nodes has the type `NodeInput`, so a type
checker finds a wrong key in a node that an author writes as a dict.
The same rules and the same Pyright test cover the workers in `package/` and `resources/vis-python/`.
The workers import types only under `TYPE_CHECKING`, so that they start as fast as without them.

`VIS_TEST_LOCAL_COMMAND` can select a built Vis engine for the live tests.
