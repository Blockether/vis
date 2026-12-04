# vis-contract

`resources/vis-contract/schema/` contains the language-neutral JSON Schemas.
Skjema validates Clojure payloads; the `vis-agent` SDK ships these same schemas
for Python validation. Runtime readers derive field names, vocabulary and bounds
from schema definitions instead of maintaining separate catalogs.

## Extension declarations

`extension.json` defines the rows for both extension SDKs. A Babashka extension
projects the data in `babashka/extension.bb` to this contract. The Python SDK
returns the same rows from `Extension.to_declaration()`. Each `handler` is an
ID in the implementation. A function does not cross the process boundary.
The host checks the declaration before it binds the callbacks. The `contract`
field of a tool can add signature details to its parameter and result rows.
Python sets `result` to `true` when it does not check the result against a JSON
Schema; its callable contract still lists the return type.

A live declaration can specify `runtime`. A package descriptor does not use
this field and must supply a version and a category. Version 1 package
metadata and the Babashka namespace entry remain valid. A version 2 Babashka
package specifies its script and projects its descriptor without running that
script. Callback rows use version 2 for both SDKs.

## Changing a contract

Edit the relevant schema and its consumers, then run the affected contract tests.
Use standard schema keywords for structure, enums, defaults and constraints.
Operational annotations describe only behavior that validation cannot express;
callbacks, IO and mutable state belong in their implementation owners.
This package does not depend on the Vis engine.
