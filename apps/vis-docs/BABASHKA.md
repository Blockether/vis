# Babashka extension tools

Set `implementations.babashka.ns` in `vis-extension.json` to the namespace
of your implementation. For a tool ID such as `greet_user`, define a public
function named `greet-user` in that namespace. Vis checks that all declared
functions exist before it adds the extension to the tool catalog.

Vis passes required parameters by position in contract order. If the tool has
optional parameters, Vis always passes one final map. It uses hyphenated
keywords, for example `"is_formal"` in the contract becomes `:is-formal` in
Babashka. Vis adds the declared default for an omitted option. If the option
has no default, Vis leaves its key out of the map.

Return EDN data. Vis converts it to JSON and checks it against the tool's
`result` schema. Keyword map keys use snake_case in JSON; string keys do not
change. To report a tool error, throw `(ex-info "Your message" {})`. Vis reports
that message to the caller.

The `vis.extension` SDK supplies `setting`, `getenv`, `state-dir`,
`attach-file!`, `attach-bytes!`, `run-process!`, and `notify!` inside a tool call.
Settings and environment names must be in the contract. `attach-file!` stores
a readable session file. A file over the attachment limit stays on disk as a
reference for people. Use `attach-bytes!` for data that is not in a file.
Call these services on the tool thread. Use `run-process!` to run a command in
the current session's jail. Extension code itself is trusted and does not run
in that jail. Put source files on the
`:paths` in `babashka/bb.edn`. The Babashka worker reads those paths. It loads only
the package's source and prepared dependency paths. It does not download
dependencies or run tasks. The installer records prepared paths as absolute
paths in `classpath.json`. Each path must stay in the installed package.
