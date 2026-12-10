# Tools crates

| Crate | Role |
| --- | --- |
| [`vis-tools`](vis-tools/) | Tool and task rules. The `native` feature adds host tool and task execution. |

## Language tools

`vis-contract::language` owns the wire records. `vis-tools::language` counts line
changes, builds routing prompts and formats Activity presentations. None of
these functions starts a worker or publishes an event. The parity fixture in
`contract/fixtures/language-parity.json` is copied from `vis-lang-interface`.
The expected file holds key-sorted, compact UTF-8 JSON of the reference records.

The gateway ports below are still to be built. They take the live caller and
use the existing jail, process, and Activity services:

- `run(CommandSpec)` takes argv, cwd, stdin, env changes, write grants and a
  deadline. Resolve tools inside the jail. Keep stdout, stderr and exit status
  separate. Explicit env wins over hook env; null unsets a name.
- `repl_start(ReplKey, LaunchSpec)`, `request(handle, RequestSpec)`, `status`
  and `stop` use an owned process and a private response channel. Key by the
  project, adapter and launch settings; do not silently replace a live REPL.
  Correlate replies so a timed-out request cannot answer a later one.
- `project_root(start, markers)` and `source_files(paths, suffixes, limit)` use
  scoped reads. Return deterministic results and obey ignore rules and bounds.
- `check_changes(ParserAdapter)` calls the language's parser through the jail.
  The gateway owns edit hooks, revision checks and atomic writes. An adapter
  may offer a repair, but the gateway writes it only if the parser accepts it
  and the source still matches the checked revision.
- Activity publication owns the call phase, label and redaction. Adapters return
  presentation data only. Keep full tool records out of the preview path.
