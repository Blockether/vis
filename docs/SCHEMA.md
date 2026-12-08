# JSON Schema

`vis-schema` checks draft 2020-12 and follows Skjema 0.3.5 (`6d1c17c6ef4fe9ab252620e4ec7e27b9322d8ce7`).

1. Run `check_schema(&schema)` to check the bundled meta-schema, regexes and static references. Boolean `false` is valid. CLI commands that need a possible answer must reject it.
2. Run `validate(&schema, &answer)`. It asserts formats and returns the first ten problems with instance pointer, schema pointer, keyword and message. The root pointer is empty. `$ref` results keep the reference path.

References resolve within the document, the bundled meta-schema or the runner's local registry. An absolute `$id` names a resource without fetching it. The crate uses no files, network or clock and has no production host.

## Limits

Regex compilation and schema nesting are bounded. `pattern` and `patternProperties` lack lookaround and backreferences. The `regex` format checks syntax only. Some regex syntax and errors differ from Skjema. IDN checks use Skjema ranges with partial Unicode normalization. Exact JSON numbers drive comparisons. Only number errors use doubles.

Skjema 0.3.5 supplies the meta-schema. Generate `crates/core/vis-schema/src/idn_props.rs` from Skjema derived and joining properties and Unicode character properties. See `crates/core/vis-schema/NOTICE`.

## Tests

Skjema fixtures check all four fields and the static missing-reference message. Fetch and run the external suite:

```sh
git clone https://github.com/json-schema-org/JSON-Schema-Test-Suite.git target/schema-official
git -C target/schema-official checkout 3c25e5f709192aadf67cf7f2eb19771a57131fec
VIS_SCHEMA_SUITE="$PWD/target/schema-official" \
  cargo test --locked -j2 -p vis-schema --test suite -- --ignored --nocapture
```

The pinned suite matches Skjema's draft 2020-12 cases and remote resources. The runner asserts formats in the optional format tests and when the schema requires format assertion. All 2,311 cases pass without allowlist entries.
