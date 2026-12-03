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

## Host services

Call these functions on the tool thread:

- `caller` returns `:session-id`, `:turn`, and `:is-child` for the calling session.
- `workspace-root` returns the absolute workspace path, or `nil` if there is no
  workspace. Use it to resolve relative paths. Do not use the worker directory.
- `temp-dir` returns a directory in the session scratch area. The jail permits
  access to this area. Repeated calls in one tool call return the same path.
  Vis removes the directory when the tool call ends.
- `ask!` accepts `:prompt`, optional `:title`, and optional `:is-masked`. It
  returns `{:status :answered :value text}` or `{:status :cancelled :value nil}`.
  Set `:is-confirmation true` to show Continue and Stop without a text field.
  A submitted confirmation has `:value true`. Set `:timeout-ms` to limit the wait.
  Do not print, store, or return a masked answer. It is for use in the trusted
  extension only.
- `setting`, `getenv`, `state-dir`, `attach-file!`, `attach-bytes!`, and `notify!`
  read extension data or send output to Vis. Declare settings and environment
  names in the contract. A file over the attachment limit stays on disk as a
  reference for people. Use `attach-bytes!` for data that is not in a file.

- `run-process!` runs a literal argument vector in the session jail with one
  output stream. `shell!` starts a managed shell in the same jail. Its options
  include `:cwd`, `:env`, `:read-write` (absolute paths), `:shell-id`, and
  `:timeout-secs` (the initial wait, zero by default). A wait that ends before
  the shell exits does not stop it.
- `shell-wait` takes an owned shell ID and seconds. Use zero to read its current
  state. `shell-attach` returns a live owned shell or `nil`. `shell-cancel!`
  stops an owned shell. A shell snapshot includes `:id`, `:exit`, `:out`,
  and `:status`; `:exit` is `nil` while the shell runs. Vis stops owned shells
  when it closes the extension scope. Do not start a process outside the jail
  as a fallback.
- `speech!` takes an operation and an options map. The operations are `:voices`,
  `:speak`, `:transcribe`, `:add-voice`, `:update-voice`, and `:remove-voice`.
  Use `:base64` for audio data. Speech uses the gateway's speech engines.

A tool call has no fixed deadline. When the person stops a call, Vis stops the
worker and the processes that the call started.

## Package paths

Put source files on the `:paths` in `babashka/bb.edn`. The Babashka worker reads
those paths. It loads only the package source and prepared dependency paths. It
does not download dependencies or run tasks. The installer records prepared
paths as absolute paths in `classpath.json`. Each path must stay in the installed
package.
