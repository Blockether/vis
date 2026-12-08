# Configuration and settings

`vis_config::Config::read` merges settings through `ConfigPaths`, `ConfigSources` and `ConfigFiles`.

## Host interfaces

| Interface | Role |
| --- | --- |
| `raw`, `layer`, `provenance`, `expanded` | Merged values, source layer, provenance and environment reference expansion without file changes. |
| `update` | Writes the machine state or project overlay with a file read-set check. Native uses the POSIX record lock `state.yml.lock`. |
| `Config::providers()` | Returns `ProviderConfig` with `ConfiguredProvider` and `ConfiguredModel` entries. Use the session's `ConfigSources`. The router adds built-in provider metadata and runs credential commands through its host port. Reads never run commands. |
| `vis_core::services::Configuration` | Gives `Services` file paths and the two host ports. |
| `SettingHost` | Provides extension rows and sections, live tool names, external reads and writes, value checks, change hooks, project access checks and extension reload. The native host checks access and custom sound paths. Compose it with tool and extension owners. Enforce guest policy separately. Non-Unix project policy checks refuse changed grants without a path resolver. |
| `SessionHost::preview_setting` | Plays presets from `../share/vis/sounds/<preset>/<slot>.wav` relative to the executable directory. The host expects these files to be installed separately. Custom sounds use machine files and a platform player. |

## Checks

`vis-core/tests/settings_defaults.rs` checks defaults. Batch tests reject stale revisions and check that failed validation leaves files untouched.

## Configuration notices

`Config::notices` gives the file and key for every rejected or ignored value. `vis-agent -p` and `vis-agent tui` exit 2 on error. `vis-agent doctor` and the gateway log show all notices. The host warns about jail keys it skips for session commands.

`jail.enabled: false` blocks session startup. The OS jail confines the worker and its `bash` children without network, inbound ports or keychain. `jail.network` and `jail.keychain` apply only to `/net-probe` and extension proxies. The worker cannot write Vis state, and its file tools cannot read it.
