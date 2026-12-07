# Configuration and settings

## Host interfaces

- `vis_config::Config::read` uses `ConfigPaths`, `ConfigSources`, and a `ConfigFiles`
  port. `raw` returns the merged values, `layer` and `provenance` show their
  source, and `expanded` expands environment references without changing the files.
  `update` writes only the machine state or project overlay with a file read-set check.
- `Config::providers()` returns `ProviderConfig`, with `ConfiguredProvider` and
  `ConfiguredModel` entries. The router must add its built-in provider metadata
  and use the credential command form through its own host port. Configuration reads
  do not run the commands. Use the same `ConfigSources` as the session launch.
- `vis_core::services::Configuration` supplies file paths and the two host ports
  to `Services`. `SettingHost` supplies extension rows and sections, live tool
  names, external values and writes, value checks, change hooks, the project
  access check, and extension reload. The native implementation currently
  checks access and custom sound paths. Compose it with the extension and tool
  owners; it is not the guest policy enforcement point.
- `SessionHost::preview_setting` starts native playback. Built-in presets find
  WAV files at `../share/vis/sounds/<preset>/<slot>.wav` relative to the executable
  directory. This change does not install those files. Custom sounds use machine
  files and a platform player. The browser must supply its own preview host.
- The native adapter uses a POSIX `state.yml.lock` record lock.
  The browser stores configuration records by path in its OPFS sidecar. It
  writes JSON, which is valid YAML. The storage worker loads the shared YAML
  codec separately to read authored YAML. Each edit compares the original
  text of all files at once. Non-Unix project policy checks refuse changed grants
  without a path resolver.

## Golden checks

`vis-core/tests/settings_golden.rs` compares both settings response bodies from
`settings`, `read-fresh-sessions`, and `read-populated-sessions`. These recorded golden exchanges
have the `bash` row. Only the revision is
not compared byte for byte: both revisions are opaque lowercase SHA-256 hex.
The recorded hash uses internal rows and process-local inputs. Secret values
have a process-local HMAC and serialized callbacks can have process-local
identities. The batch tests check stale-revision refusal and no writes when
validation fails.
