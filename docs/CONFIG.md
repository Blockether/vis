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
  files and a platform player.
- The native adapter uses a POSIX `state.yml.lock` record lock.
  Non-Unix project policy checks refuse changed grants
  without a path resolver.

## Checks

`vis-core/tests/settings_defaults.rs` checks the default settings. The batch tests check stale-revision refusal and no writes when
validation fails.

## Configuration notices

`Config::notices` lists each value that Vis rejects or ignores, with the file and the
key. `vis-agent -p` and `vis-agent tui` stop with status 2 on an error. `vis-agent
doctor` and the gateway log show every notice. The native host adds warnings for jail
keys that it does not apply to session commands. The session worker and its `bash`
children always run in the OS jail, so `jail.enabled: false` stops a session from
starting. The children have no network, no inbound port and no keychain, so
`jail.network` and `jail.keychain` apply only to `/net-probe` and extension proxies.
The worker cannot write the Vis state directory, and its file tools cannot read it.
