# vis-contract

`resources/vis-contract/schema/` contains the language-neutral JSON Schemas.
Skjema validates Clojure payloads; the `vis-agent` SDK ships these same schemas
for Python validation. Runtime readers derive field names, vocabulary and bounds
from schema definitions instead of maintaining separate catalogs.

## Extension declarations

`extension.json` defines the rows for extension SDKs. The Python SDK returns
these rows from `Extension.to_declaration()`. Each `handler` is an
ID in the implementation. A function does not cross the process boundary.
The host checks the declaration before it binds the callbacks. The `contract`
field of a tool can add signature details to its parameter and result rows.
Python sets `result` to `true` when it does not check the result against a JSON
Schema; its callable contract still lists the return type.

A live declaration can specify `runtime`. A package descriptor does not use
this field and must supply a version and a category. Version 1 package
metadata and entry locators with a fragment remain valid. A version 2 package
specifies an entry locator for each implementation. The runtime package owns
the rules for its locator. Callback rows use version 2.

## SDK conformance

Use `git show <locked-vis-commit>:packages/vis-contract/resources/vis-contract/fixtures/sdk-exchanges.json`
to read the recordings from the Vis commit in the SDK lock. Use the schemas
and `gateway-answers.json` from that same commit. Do not fetch from `main`
during a test.

Read `exchanges` by HTTP method and route template, such as
`GET /v1/sessions/:sid`. `schema/sdk.json` maps SDK operations to these routes.
Each case has a `request` with the concrete `path`, optional `query`, and
`headers`. Its `response` has a `status` and `headers`. A `body`, when present,
has one key: `json`, `text`, `base64`, or `events`. Each event has `event`,
JSON `data`, and an optional `id`. The recordings omit credentials. Test an
operation with no HTTP route directly in the SDK.

Use a test transport: check the request and give the SDK the recorded response.
Also add an unknown field to a copy of a JSON object or event. The SDK can keep
or ignore that field, but must not reject the result. Do not put that field in
the recording. The server tests check the original against the wire schema.

The recordings do not cover all routes and response types yet. The Vis tests
list the gaps and fail if coverage decreases. Set `VIS_SDK_STRICT_RECORDINGS=1`
to require full coverage. To record again, run
`clojure -X:test com.blockether.vis.contract.sdk-recording/regenerate!` from the
Vis root and check the new data before you commit it.

## Changing a contract

Edit the relevant schema and its consumers, then run the affected contract tests.
Use standard schema keywords for structure, enums, defaults and constraints.
Operational annotations describe only behavior that validation cannot express;
callbacks, IO and mutable state belong in their implementation owners.
This package does not depend on the Vis engine.
