# JSON Schema

`vis-schema` checks JSON Schema draft 2020-12. Its results follow Skjema
0.3.5 (`6d1c17c6ef4fe9ab252620e4ec7e27b9322d8ce7`).

Call `check_schema(&schema)` first. It checks the bundled meta-schema,
regular expressions and static references. A Boolean `false` is a valid
schema. The CLI must reject it separately if the command requires at least
one possible answer. Then call `validate(&schema, &answer)`. It asserts
formats and returns the first ten problems. Each problem has an instance
pointer, a schema pointer, a keyword and a message. The root pointer is the
empty string. Pointers to a result through `$ref` keep the reference path.

References resolve to resources in the document and to the bundled
meta-schema. An absolute `$id` names a resource; it does not fetch it. The
test runner supplies other resources in a local registry. The library does
not open files, make network requests or need a clock. Native and Wasm use
the same rules. No production host links this crate yet.

## Limits

The regular-expression matcher has a compile size limit, and schema walks
have a nesting limit. Lookaround and backreferences in `pattern` and
`patternProperties` are not available in the linked automata engine. The
`regex` format does a syntax check, not a match. Some regular-expression
grammar and error messages are not exact. Internationalized host checks use
the Skjema property ranges, but do not implement all Unicode normalization.
Comparisons keep the exact JSON number rather than first rounding its
fraction to a double. Only error wording uses the double form.

The bundled meta-schema documents come from Skjema 0.3.5. The IDN table
comes from the derived and joining properties in Skjema 0.3.5 and the
Unicode character properties. See the notice in
`crates/core/vis-schema/NOTICE`. `crates/core/vis-schema/src/idn_props.rs`
is generated data. Do not edit it by hand.

## Tests

The Skjema fixtures compare the four result fields, not just the verdict.
The static missing-reference fixture compares the recorded preflight
message. The official suite is not in this repository. Run:

```sh
git clone https://github.com/json-schema-org/JSON-Schema-Test-Suite.git target/schema-official
git -C target/schema-official checkout 3c25e5f709192aadf67cf7f2eb19771a57131fec
VIS_SCHEMA_SUITE="$PWD/target/schema-official" \
  cargo test --locked -j2 -p vis-schema --test suite -- --ignored --nocapture
```

This revision has the same draft 2020-12 case files and remote resource
files as the Skjema checkout. The runner asserts formats in the optional
format cases and when the schema requires the assertion vocabulary.

All 2,311 cases pass. The allowlist has no entries.
