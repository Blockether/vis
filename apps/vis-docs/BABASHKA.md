# Babashka extension tools

Put one `vis-extension.json` in the package root. The declaration supplies the tool docs,
parameters, and result schemas. Do not generate the file from the entry code.

The [Greeter declaration](examples/vis-greeter/vis-extension.json) uses the locator
`babashka/extension.bb#vis-greeter.core`. The path names the entry file. The fragment after `#`
names its namespace. Use local functions. A tool ID such as `greet_user` binds `greet-user`.
A grouped ID such as `people.greet_user` binds `people--greet-user`.
The function can be private.

Set `vis-prompt` to add text for Babashka. The worker returns that text at bind time.
Vis appends the text to the common `prompt` in the declaration.

Vis passes required parameters by position in contract order. If the tool has
optional parameters, Vis always passes one final map. It uses hyphenated
keywords, for example `"is_formal"` in the contract becomes `:is-formal` in
Babashka. Vis adds the declared default for an omitted option. If the option
has no default, Vis leaves its key out of the map.

Return EDN data. Vis converts it to JSON and checks it against the tool's
`result` schema. To share a result schema, set it once in the package's `$defs`.
Use `{"$ref": "#/$defs/Greeting"}` to refer to the `Greeting` schema.
Keyword map keys use snake_case in JSON. String keys do not
change. To report a tool error, throw `(ex-info "Your message" {})`. Vis reports
that message to the caller.

## Host services

Call these functions on the tool thread:

- `caller` returns `:session-id`, `:turn`, and `:is-child` for the calling session.
- `workspace-root` returns the absolute workspace path, or `nil` if there is no
  workspace. Use it to resolve relative paths. Do not use the worker directory.
- `temp-dir` returns a directory in the session scratch area. The jail permits
  access to this area. Repeated calls in one tool call return the same path.
  Vis removes the directory when the tool call ends. Use `state-dir` for the
  pipes or other files that a persistent runtime needs across tool calls.
- `ask!` accepts `:prompt`, optional `:title`, and optional `:is-masked`. It
  returns `{:status :answered :value text}` or `{:status :cancelled :value nil}`.
  Set `:is-confirmation true` to show Continue and Stop without a text field.
  A submitted confirmation has `:value true`. Set `:timeout-ms` to limit the wait.
  Do not print, store, or return a masked answer. It is for use in the trusted
  extension only.
- `setting` reads a setting declared in the extension contract. `getenv` reads
  the effective value of a declared environment name. `host-env` reads that
  name from the host process only. It returns `nil` if the host has no value
  and reports an error for an undeclared name. It does not read workspace `.env`
  files or configured environment sources.
- `config` reads an effective Vis config value. It accepts the strings
  `"python.environment"` (`"project"` or `"shared"`) and
  `"python.dependency_sync"` (`"auto"` or `"never"`). Other keys are not available.
- `hook-env` returns a map with string keys for the current tool call. It
  includes the changes from the call's hooks and the session scratch variables,
  if available. A `nil` value means to unset the variable. Use the map in the
  shell's `:env` options when the child process needs these changes.
- `state-dir` returns the absolute path to the extension's persistent state.
- `attach-file!` adds an absolute file path to the call. A file over the
  attachment limit stays on disk as a reference. Use `attach-bytes!` for data
  that is not in a file. `notify!` sends a notice to the session.
- `run-process!` runs a literal argument vector in the session jail with one
  output stream. `shell!` starts a managed shell in the same jail. Its options
  include `:cwd`, `:env`, `:read-only`, `:read-write`, `:shell-id`, and
  `:timeout-secs` (the initial wait, zero by default). Give absolute paths for
  both grant options. Use `:read-only` for an extension toolchain. Vis checks
  these paths as it checks Python extension read grants. The jail's deny rules
  still apply. Do not select grant paths from tool inputs. A wait that ends
  before the shell exits does not stop it.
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

## Callbacks

Add callback rows to `vis-extension.json`. Bind by callback ID. For example,
`slash_commands/greet` binds `slash-commands--greet`. A handler takes one map with string keys.

```clojure
(defn- slash-commands--greet [event]
  (let [[person] (get event "args")]
    {:title (str "Hello, " person "!")}))

(defn- hooks--check-block [event]
  (let [[block] (get event "args")]
    (when (= "(println :draft)" (get block "code"))
      {:marker :block :reason "Use a final value, not the draft marker."})))

(defn- prompt [env]
  (str "Work in " (get env "workspace_root") "."))
```

- Slash commands receive `args`, `raw`, `channel`, `session_id`,
  `workspace_root`, and `project_root`. Return text or a map with `:status`,
  `:title`, `:body`, and `:data`. Use `:status :error` to report a refusal.
- `:context {:fn #'context-data}` returns a map to merge into the model's
  session data. `:activation {:fn #'active}` returns whether to use the
  extension. Both get the same environment fields as the prompt. A prompt
  returns text; its audience is `:all`, `:leader`, or `:subagent`.
- Operation hooks use `:before` or `:after`. A synchronous `:before` hook can
  allow a call with `nil`, block it with `{:marker :block :reason "..."}`, or
  add variables with `{:marker :env :env {"NAME" "value"}}`. An `:after` hook
  also gets `result`; its return does not change it. Set `:async? true` to
  observe without waiting. The `:fs/access` gate is synchronous and refuses
  access if the hook fails.
- A `:turn.answer/validate` hook gets the candidate in `answer`. Return `nil`
  to accept, or `{:reject true :message "..."}` to ask the model to correct
  it. A `:session_provider_kickoff` hook can return
  `{:llm-headers {"Header-Name" "value"}}`. Lifecycle hooks take no `:ops`.
