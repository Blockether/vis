# Size8 link map

This table measures linked bytes, not source costs. Fat LTO can inline code
from one crate into a function in a different crate. The reference image is
stripped macOS arm64 small-std `vis-micro`, with `VIS_VERSION=0.0.1`, base
`7ccdb6d4a15ac54ac00d98e1680334c180b88e56` as `VIS_BUILD_ID`, and the
size changes through `4b4d7cd1`. The 6,935,600-byte image, map and assembly
come from the same LLD 23.1.4 link. This build uses published
`regex-syntax` 0.8.12. Its SHA-256 is
`1775c2d0cbdd0ae83b718a0c0c3c63730500239b7e198637e8f70b5a39814eec`.
The ordinary release build differs only in the Mach-O UUID and signature.
This comparison also passes after the Cargo-only rebase on `86cd160a`
with the same release metadata.

Use the Mach-O link map and the matching file. For a new snapshot, run
`cargo rustc` with the same compiler, build-std options, rustflags and
metadata as `bin/build`. In the final rustc arguments, add
`-Clink-arg=-Wl,-map,<absolute-map-path>` and `--emit=asm,link`. Use that
map, image and arm64 assembly from the same link. Pass `--image`,
`--assembly` and Cargo's release build directory as `--archive-dir`.
Pass each tracked `.zst` and `.json.gz` file as `--asset`. Use
`--llvm-prefix` if the LLVM tools are not in `PATH`. The tool writes `-text.tsv`,
`-const.tsv` and `-owners.tsv`. Save the `-modules.json` file before a
new build replaces an archive. Use `--module-map` with the same map,
image and assembly to read it again without the archives. The saved file
includes the image digest and the fixed word literals from linked archive
members, in link order. Use `--require-owned` to fail when a text
or constant atom has no owner. Read the atom TSV files for evidence.
The saved module map reproduces all three TSV files byte for byte.

The tool first uses live symbol names and object files. An LLVM private
module ID can identify one crate archive. Exact embedded bytes retain the
asset owner's name. On arm64, the tool uses the emitted assembly to split
an aggregate linker label into jump tables. The object, next named constant
and byte count must agree with the map. Some LLVM constants have only a
linker label. For these, the tool checks emitted literal bytes and pointer
relocations. It also checks direct arm64 address calculations and follows
pointer relocations from `llvm-objdump --macho --rebase`. A constant can
come from a different crate than its user. LLVM outlines from later
passes can call other outlines. The tool follows these direct branches
as well as direct calls from named code. Atoms with several callers or
owners stay in shared rows. The atom tables list their known users.

LLD puts 16-, 8- and 4-byte literals in one pool and omits its atoms from
its map. The tool reads the matching assembly and each native archive
member named by the map. All 25,660 pool bytes must match a unique split
with the same value order at each width. It uses the symbol, link object
or assembly user to name an owner. Shared values keep their known owners
in the atom table. An unmatched pool is not padding.

The rows below sum to the exact image size. The text column also counts
5,040 bytes of linker-generated stubs and helpers. All anonymous and
coalesced bytes have owners in this reference. Linker or padding counts
section gaps and named linker atoms. Other includes the Mach-O header,
sections other than text and constants, alignment outside those sections,
and the signature.

| Owner | Text | Constants | Other | Total |
| --- | ---: | ---: | ---: | ---: |
| `vis_gateway` | 829,952 | 109,246 | 0 | 939,198 |
| `vis_core` | 668,200 | 207,347 | 0 | 875,547 |
| `sqlite` | 596,256 | 62,953 | 0 | 659,209 |
| `core` | 521,808 | 35,989 | 0 | 557,797 |
| `regex_syntax` | 57,876 | 366,113 | 0 | 423,989 |
| `alloc` | 355,620 | 874 | 0 | 356,494 |
| `ring` | 105,956 | 188,270 | 0 | 294,226 |
| `vis_store_sqlite` | 215,888 | 72,799 | 0 | 288,687 |
| (outside text and constants) | 0 | 0 | 194,103 | 194,103 |
| (shared LLVM outlines) | 175,032 | 0 | 0 | 175,032 |
| `regex_automata` | 147,800 | 16,783 | 0 | 164,583 |
| `rustls` | 132,096 | 28,291 | 0 | 160,387 |
| `vis_providers_native` | 118,700 | 22,759 | 0 | 141,459 |
| `vis_providers` | 112,252 | 28,413 | 0 | 140,665 |
| `serde_json` | 126,352 | 8,634 | 0 | 134,986 |
| `std` | 114,016 | 12,962 | 0 | 126,978 |
| `vis_engine` | 107,012 | 13,330 | 0 | 120,342 |
| `vis_tools` | 106,476 | 12,551 | 0 | 119,027 |
| `tokio` | 108,196 | 9,733 | 0 | 117,929 |
| `vis_guest_native` | 70,572 | 17,236 | 0 | 87,808 |
| `vis_model` | 66,540 | 3,109 | 0 | 69,649 |
| `vis_cli` | 12,120 | 50,910 | 0 | 63,030 |
| `vis_tools_native` | 50,692 | 7,612 | 0 | 58,304 |
| `aho_corasick` | 54,368 | 3,663 | 0 | 58,031 |
| `vis_mcp_native` | 38,956 | 2,237 | 0 | 41,193 |
| `hyper` | 33,540 | 7,262 | 0 | 40,802 |
| `vis_guest` | 38,404 | 1,289 | 0 | 39,693 |
| `vis_config` | 30,108 | 9,260 | 0 | 39,368 |
| `http` | 32,604 | 3,099 | 0 | 35,703 |
| `vis_codec` | 30,040 | 3,027 | 0 | 33,067 |
| `yaml_rust` | 26,808 | 6,219 | 0 | 33,027 |
| `ruzstd` | 26,408 | 4,761 | 0 | 31,169 |
| `hashbrown` | 30,812 | 242 | 0 | 31,054 |
| `vis_jail_native` | 23,320 | 5,152 | 0 | 28,472 |
| `vis_contract` | 608 | 24,738 | 0 | 25,346 |
| `rusqlite` | 19,464 | 3,620 | 0 | 23,084 |
| `vis_events` | 19,504 | 2,077 | 0 | 21,581 |
| `regex_lite` | 16,936 | 4,629 | 0 | 21,565 |
| `miniz_oxide` | 14,092 | 3,811 | 0 | 17,903 |
| `webpki` | 10,852 | 2,470 | 0 | 13,322 |
| `vis_policy` | 8,972 | 796 | 0 | 9,768 |
| `serde` | 8,228 | 261 | 0 | 8,489 |
| `tokio_rustls` | 8,224 | 81 | 0 | 8,305 |
| `indexmap` | 8,268 | 0 | 0 | 8,268 |
| `vis_events_native` | 6,624 | 832 | 0 | 7,456 |
| `base64` | 6,256 | 577 | 0 | 6,833 |
| `globset` | 4,144 | 1,652 | 0 | 5,796 |
| `memchr` | 5,388 | 341 | 0 | 5,729 |
| `rustls_pki_types` | 4,084 | 1,266 | 0 | 5,350 |
| `bytes` | 4,740 | 559 | 0 | 5,299 |
| (linker stubs) | 5,040 | 0 | 0 | 5,040 |
| (shared constants) | 0 | 4,752 | 0 | 4,752 |
| `hyper_util` | 3,276 | 1,310 | 0 | 4,586 |
| `httparse` | 3,288 | 1,229 | 0 | 4,517 |
| `vis_micro` | 4,136 | 4 | 0 | 4,140 |
| `libsqlite3_sys` | 164 | 3,832 | 0 | 3,996 |
| `rustls_platform_verifier` | 3,012 | 688 | 0 | 3,700 |
| `rustix` | 3,012 | 296 | 0 | 3,308 |
| `zmij` | 1,484 | 1,016 | 0 | 2,500 |
| `serde_core` | 1,928 | 323 | 0 | 2,251 |
| `sha2` | 2,048 | 0 | 0 | 2,048 |
| `digest` | 1,796 | 0 | 0 | 1,796 |
| `mio` | 1,176 | 312 | 0 | 1,488 |
| `signal_hook_registry` | 920 | 552 | 0 | 1,472 |
| `security_framework` | 596 | 812 | 0 | 1,408 |
| `ipnet` | 916 | 212 | 0 | 1,128 |
| `itoa` | 852 | 220 | 0 | 1,072 |
| `compiler_builtins` | 1,056 | 0 | 0 | 1,056 |
| (linker or padding) | 120 | 889 | 0 | 1,009 |
| `linked_hash_map` | 992 | 0 | 0 | 992 |
| `http_body_util` | 920 | 21 | 0 | 941 |
| `httpdate` | 420 | 483 | 0 | 903 |
| `smallvec` | 832 | 11 | 0 | 843 |
| `core_foundation` | 676 | 160 | 0 | 836 |
| `ahash` | 716 | 0 | 0 | 716 |
| `percent_encoding` | 492 | 127 | 0 | 619 |
| `hashlink` | 436 | 0 | 0 | 436 |
| `bstr` | 396 | 0 | 0 | 396 |
| `twox_hash` | 364 | 0 | 0 | 364 |
| `atomic_waker` | 228 | 123 | 0 | 351 |
| `getrandom` | 324 | 0 | 0 | 324 |
| `want` | 144 | 175 | 0 | 319 |
| `ignore` | 72 | 227 | 0 | 299 |
| `untrusted` | 248 | 0 | 0 | 248 |
| `rustc` | 164 | 0 | 0 | 164 |
| `generic_array` | 152 | 0 | 0 | 152 |
| `subtle` | 128 | 0 | 0 | 128 |
| `zeroize` | 96 | 0 | 0 | 96 |
| `rustc_demangle` | 0 | 84 | 0 | 84 |
| `errno` | 20 | 0 | 0 | 20 |
| **Total** | 5,353,804 | 1,387,693 | 194,103 | 6,935,600 |

## Size7 link map

This is the macOS arm64 small-std `vis-micro` build at `695166f2`.
The stripped image is 6,830,928 bytes. The mapped build matches the image
byte for byte. `bin/size-link-map` gives 5,287,340 text bytes in atoms;
the text section has 140 more bytes of alignment. Fat LTO can inline
code into a different symbol. These are symbol owners, not source costs.

| Crate | Text bytes |
| --- | ---: |
| `vis_core` | 630,272 |
| `vis_engine` | 90,528 |
| `vis_gateway` | 747,880 |
| `vis_providers` | 114,408 |
| `vis_providers_native` | 114,496 |
| `vis_store_sqlite` | 201,808 |
| `vis_tools` | 105,256 |
| `vis_tools_native` | 49,676 |

## Function families

The family is the first module or type name. Route and view families
and selected gateway host families use one more name. Drop code is a
separate family.

### vis_core

| Family | Text bytes |
| --- | ---: |
| `agents` | 69,612 |
| `routes::transcripts` | 57,536 |
| `routes::sessions` | 43,572 |
| `routes::settings` | 40,388 |
| `views::ViewRegistry` | 37,860 |
| `routes::views` | 31,896 |
| `council` | 28,516 |
| `routes::events` | 23,464 |
| `automation` | 21,652 |
| `routes::mcp` | 20,936 |
| `mcp` | 20,520 |
| `routes::speech` | 18,992 |
| `extensions` | 14,464 |
| `routes::decisions` | 14,060 |
| `views::materialize` | 14,048 |
| `routes::automations` | 12,804 |
| `routes::projects` | 10,772 |
| `routes::files` | 10,616 |
| `Gateway` | 10,204 |
| `routes::extensions` | 9,424 |
| `routes::groups` | 8,516 |
| `routes::devices` | 8,280 |
| `routes::agents` | 8,108 |
| `coding` | 7,632 |
| `routes::gateway` | 6,888 |
| `http` | 6,636 |
| `store` | 5,868 |
| `routes::voice` | 5,500 |
| `routes::web` | 5,364 |
| `routes::evals` | 4,584 |
| `devices` | 4,488 |
| `services` | 4,124 |
| `routes::bash` | 3,772 |
| `routes::turns` | 3,208 |
| `views::operator` | 3,148 |
| `leases` | 3,120 |
| `routes::providers` | 2,976 |
| `routes::models` | 2,384 |
| `routes::manual` | 2,348 |
| `routes::tasks` | 2,308 |
| `routes::state` | 2,000 |
| `routes::tickets` | 1,716 |
| `views::Entry` | 1,612 |
| `views::Reader` | 1,408 |
| `routes::administration` | 1,392 |
| `routes::common` | 1,328 |
| `routes::docs` | 1,240 |
| `views::Owner` | 1,216 |
| `routes::secrets` | 1,192 |
| `protocol` | 1,048 |
| `views::publish_at` | 668 |
| `routes::routing` | 624 |
| `routes::resources` | 572 |
| `routes::health` | 476 |
| `views::Signal` | 456 |
| `views::save` | 380 |
| `cors` | 348 |
| `evals` | 348 |
| `views::readiness` | 344 |
| `views::validators` | 304 |
| `views::publish` | 304 |
| `views::status` | 224 |
| `views::text_chars` | 176 |
| `secret_eq` | 144 |
| `views::Offline` | 84 |
| `views::id` | 60 |
| `views::ViewRecord` | 20 |

### vis_engine

| Family | Text bytes |
| --- | ---: |
| `driver` | 51,400 |
| `queue` | 14,884 |
| `prompt` | 8,196 |
| `transcript` | 5,180 |
| `reducer` | 3,776 |
| `goal` | 2,512 |
| `cache` | 1,712 |
| `context` | 1,432 |
| `provider_failure` | 932 |
| `prompt_text` | 348 |
| `fold` | 156 |

### vis_gateway

| Family | Text bytes |
| --- | ---: |
| `store` | 130,604 |
| `host::extensions` | 114,884 |
| `host::runtime` | 73,308 |
| `turns` | 62,532 |
| `host::mcp` | 51,040 |
| `server` | 44,236 |
| `push` | 28,676 |
| `NativeLocal` | 25,800 |
| `store::NativeStore` | 20,140 |
| `events` | 19,672 |
| `host::callbacks` | 17,544 |
| `store::snapshots` | 15,424 |
| `store::activity` | 15,308 |
| `client::history` | 13,808 |
| `host::files` | 11,400 |
| `client::execute` | 10,468 |
| `host::providers` | 10,332 |
| `client::Endpoint` | 9,544 |
| `client::provider` | 7,580 |
| `store::transcript` | 6,284 |
| `store::turns` | 4,664 |
| `host::NativeExecution` | 4,504 |
| `policy_settings` | 4,208 |
| `client::Target` | 3,992 |
| `view_store` | 2,912 |
| `store::devices` | 2,780 |
| `client::launch` | 2,640 |
| `host::workspace_git` | 2,528 |
| `stdio` | 2,416 |
| `store::guest_files` | 2,412 |
| `evals` | 2,244 |
| `client::one_shot` | 2,156 |
| `store::facts` | 1,960 |
| `config` | 1,836 |
| `store::restart` | 1,748 |
| `discovery` | 1,748 |
| `sound_settings` | 1,728 |
| `site` | 1,704 |
| `store::turn_wire` | 1,464 |
| `client::status_report` | 1,220 |
| `Options` | 1,220 |
| `client::with_child` | 904 |
| `store::Worker` | 788 |
| `store::automation` | 616 |
| `host` | 472 |
| `panic_log` | 440 |
| `client::attached` | 412 |
| `client::utc_date` | 316 |
| `runtime_dir` | 316 |
| `client::release` | 296 |
| `client::should_upgrade` | 284 |
| `store::council` | 280 |
| `client::automations` | 248 |
| `store::session` | 240 |
| `store::turn_request` | 192 |
| `build_id` | 192 |
| `host::Unavailable` | 176 |
| `store::store_error` | 156 |
| `store::agents` | 152 |
| `client::listening` | 136 |
| `client::is_uuid` | 132 |
| `client::idle` | 128 |
| `client::build_label` | 104 |
| `nonblank` | 80 |
| `client::status_line` | 72 |
| `host::input` | 40 |
| `client::plural` | 36 |
| `argument` | 4 |

### vis_providers

| Family | Text bytes |
| --- | ---: |
| `codec` | 47,328 |
| `canonical` | 19,756 |
| `limits` | 18,768 |
| `catalog` | 10,084 |
| `error` | 7,200 |
| `auth` | 4,728 |
| `router` | 4,656 |
| `reasoning` | 1,116 |
| `presets` | 772 |

### vis_providers_native

| Family | Text bytes |
| --- | ---: |
| `routes::Routes` | 53,688 |
| `credentials` | 21,912 |
| `NativeHttp` | 10,664 |
| `routes::flows` | 5,520 |
| `routes::context` | 5,512 |
| `client` | 4,240 |
| `host` | 4,040 |
| `h2` | 3,100 |
| `wire` | 1,868 |
| `tls` | 1,816 |
| `ResponseBody` | 1,196 |
| `routes::openrouter` | 300 |
| `routes::definition_key` | 264 |
| `routes::unknown_status` | 128 |
| `CancelBody` | 120 |
| `routes::unknown` | 64 |
| `routes::text` | 40 |
| `routes::upstream` | 24 |

### vis_store_sqlite

| Family | Text bytes |
| --- | ---: |
| `connection` | 113,172 |
| `rows` | 16,968 |
| `agents` | 9,812 |
| `aggregates` | 8,140 |
| `attachments` | 7,564 |
| `iterations` | 6,364 |
| `council` | 4,596 |
| `payload` | 4,100 |
| `select_rows` | 3,996 |
| `turns` | 3,932 |
| `one` | 3,872 |
| `sessions` | 3,012 |
| `automation` | 2,912 |
| `snapshot` | 2,636 |
| `navigation` | 2,236 |
| `queue` | 1,920 |
| `select_one` | 1,768 |
| `forks` | 1,008 |
| `settings` | 696 |
| `Error` | 664 |
| `workspaces` | 572 |
| `usage` | 284 |
| `column_error` | 252 |
| `activity` | 236 |
| `json_col` | 232 |
| `blob_text` | 224 |
| `new_id` | 216 |
| `blob_json` | 180 |
| `search` | 176 |
| `now_ms` | 68 |

### vis_tools

| Family | Text bytes |
| --- | ---: |
| `shell` | 28,052 |
| `native` | 25,708 |
| `Tools` | 17,740 |
| `attachments` | 12,408 |
| `search` | 10,756 |
| `listing` | 4,748 |
| `page` | 1,512 |
| `shell_log` | 1,364 |
| `file` | 956 |
| `glob` | 796 |
| Runtime value formatter | 436 |
| `matcher` | 432 |
| `integer` | 148 |
| `PathGrant` | 104 |
| `Error` | 96 |

### vis_tools_native

| Family | Text bytes |
| --- | ---: |
| `session` | 23,608 |
| `files` | 19,380 |
| `jailed` | 5,012 |
| `authority` | 1,552 |
| `shell` | 124 |

## Async poll and closure candidates above 4 KiB

This list includes large closures that are not poll functions. A closure
name alone does not identify a future. Different atoms can have the same
name after the removal of the symbol hash.

| Atom | Text bytes |
| --- | ---: |
| `<vis_engine::driver::Driver<vis_gateway::turns::TurnPolicy>>::drive::{closure#0}` | 32,604 |
| `<vis_providers_native::routes::Routes as vis_core::services::ProviderRoutes>::provider::{closure#0}` | 30,640 |
| `<vis_gateway::turns::NativeTurns>::launch::{closure#0}` | 22,056 |
| `vis_core::agents::operation::{closure#0}` | 21,736 |
| `<vis_gateway::host::runtime::LazyWorker>::start::{closure#0}` | 19,688 |
| `<vis_gateway::host::extensions::package::session::Extensions>::load_report::{closure#0}` | 17,368 |
| `<vis_gateway::NativeLocal as vis_cli::Local>::execute::{closure#2}::{closure#0}` | 16,536 |
| `vis_gateway::host::extensions::package::command::{closure#0}` | 16,096 |
| `<vis_providers_native::credentials::NativeCredentials>::resolve_entry::{closure#0}` | 15,960 |
| `vis_core::agents::host_call::{closure#0}` | 15,152 |
| `vis_engine::driver::run_turn::<vis_gateway::turns::TurnPolicy>::{closure#0}` | 14,624 |
| `vis_gateway::host::callbacks::dispatch::{closure#0}` | 14,408 |
| `vis_gateway::server::build_gateway::{closure#0}` | 14,032 |
| `vis_core::routes::automations::handle::{closure#0}` | 12,080 |
| `<vis_gateway::turns::NativeTurns>::execute::{closure#0}` | 11,888 |
| `<vis_core::views::ViewRegistry>::action::{closure#0}` | 11,448 |
| `<vis_core::routes::settings::Resolved>::read::{closure#0}` | 11,300 |
| `<vis_gateway::host::extensions::package::session::services::bus::Bus>::start::{closure#0}::{closure#1}::{closure#1}` | 10,788 |
| `vis_core::routes::transcripts::inspect::route::{closure#0}` | 10,660 |
| `vis_core::council::publish::{closure#0}` | 10,528 |
| `<vis_gateway::host::mcp::login::Login>::start::{closure#0}` | 10,432 |
| `vis_core::routes::views::operation::{closure#0}` | 10,364 |
| `<vis_gateway::push::NativePush as vis_core::devices::PushSender>::send::{closure#0}` | 10,364 |
| `vis_core::council::publish::{closure#0}` | 9,536 |
| `vis_gateway::server::serve::{closure#0}::{closure#15}` | 9,248 |
| `<vis_store_sqlite::connection::SqliteStore>::read::<alloc::vec::Vec<vis_store_sqlite::search::SearchSession>, <vis_store_sqlite::connection::SqliteStore>::session_search::{closure#1}>::{closure#0}` | 9,220 |
| `<vis_core::views::ViewRegistry>::extension_live::{closure#0}` | 9,220 |
| `vis_core::routes::sessions::list::{closure#0}` | 8,780 |
| `<vis_gateway::host::runtime::LazyWorker as vis_engine::driver::Tools>::run::{closure#0}` | 8,348 |
| `<vis_store_sqlite::connection::SqliteStore>::read::<alloc::collections::btree::map::BTreeMap<alloc::string::String, vis_store_sqlite::sessions::SessionPageFacts>, <vis_store_sqlite::connection::SqliteStore>::session_page_facts::{closure#0}>::{closure#0}` | 7,988 |
| `<vis_store_sqlite::connection::SqliteStore>::write::<core::option::Option<alloc::string::String>, <vis_store_sqlite::connection::SqliteStore>::session_fork_at_turn::{closure#0}>::{closure#0}` | 7,380 |
| `vis_core::agents::spawn::{closure#0}` | 6,816 |
| `vis_core::routes::sessions::create::{closure#0}` | 6,676 |
| `<vis_gateway::host::mcp::Host as vis_core::mcp::Host>::connect_for::{closure#0}` | 6,652 |
| `vis_core::routes::devices::handle::{closure#0}` | 6,128 |
| `vis_core::routes::mcp::manage::{closure#0}` | 5,940 |
| `<vis_tools_native::session::Session as vis_engine::driver::Tools>::run::{closure#0}` | 5,432 |
| `<vis_gateway::host::extensions::package::InstallHost>::install_with::{closure#14}` | 5,428 |
| `<vis_store_sqlite::connection::SqliteStore>::write::<(alloc::string::String, bool), <vis_store_sqlite::connection::SqliteStore>::restore_snapshot::{closure#1}>::{closure#0}` | 5,320 |
| `<vis_gateway::host::mcp::form::Form as vis_core::mcp::CallInput>::form::{closure#0}` | 5,204 |
| `<vis_gateway::client::Endpoint>::send::{closure#0}` | 5,112 |
| `<vis_providers_native::NativeHttp>::bounded_h2_post::{closure#0}` | 5,048 |
| `<vis_gateway::host::runtime::Installed as vis_core::services::BashHost>::bash::{closure#0}` | 4,920 |
| `<vis_core::views::ViewRegistry>::ask_input::{closure#0}` | 4,716 |
| `vis_core::routes::mcp::app::{closure#0}` | 4,680 |
| `vis_core::routes::mcp::authentication::{closure#0}` | 4,656 |
| `vis_core::routes::transcripts::export::md::{closure#0}` | 4,572 |
| `vis_core::routes::events::events::{closure#0}` | 4,536 |
| `vis_core::routes::evals::handle::{closure#0}` | 4,528 |
| `<vis_gateway::host::runtime::Installed as vis_core::services::BashHost>::work::{closure#0}` | 4,408 |
| `<vis_gateway::host::runtime::Installed>::tool::{closure#0}` | 4,392 |
| `<vis_store_sqlite::connection::SqliteStore>::read::<core::option::Option<vis_store_sqlite::usage::SessionUsage>, <vis_store_sqlite::connection::SqliteStore>::session_usage::{closure#0}>::{closure#0}` | 4,380 |
| `vis_core::routes::transcripts::export::document::{closure#0}` | 4,208 |
| `vis_core::routes::agents::council_get::{closure#0}` | 4,172 |
| `<vis_gateway::turns::NativeTurns>::load_pending::{closure#0}` | 4,136 |

## Serde-derived readers above 2 KiB

Generic JSON readers can have the visitor type in the symbol instead of
naming it as the owner. Do not count store callbacks merely because they
take a JSON value.

| Atom | Text bytes |
| --- | ---: |
| `<vis_providers::canonical::Content as serde_core::de::Deserialize>::deserialize::<serde::private::de::FlatMapDeserializer<serde_json::error::Error>>` | 6,144 |
| `<serde_json::value::Value as serde_core::de::Deserializer>::deserialize_map::<<vis_engine::queue::Turn as serde_core::de::Deserialize>::deserialize::__Visitor>` | 6,064 |
| `<vis_engine::queue::Submission as serde_core::de::Deserialize>::deserialize::<serde_json::value::Value>` | 4,104 |
| `<vis_engine::transcript::ToolResult as serde_core::de::Deserialize>::deserialize::<&mut serde_json::de::Deserializer<serde_json::read::StrRead>>` | 2,824 |
| `<&mut serde_json::de::Deserializer<serde_json::read::StrRead> as serde_core::de::Deserializer>::deserialize_seq::<<alloc::vec::Vec<_> as serde_core::de::Deserialize>::deserialize::VecVisitor<vis_engine::transcript::Form>>` | 2,680 |

## Repeated instances and error paths

Council `publish` has two live atoms (10,528 and 9,536 bytes).
Agent `record` has two (2,484 and 2,172 bytes). Store `read`, `write`
and `call` have different type arguments. For example, the SQLite
store has `read` closures for session search (9,220 bytes), page
facts (7,988) and usage (4,380). The native store has `call` closures
for agent patch (5,116), session artifacts (3,580) and session usage
(3,148). These numbers include the work of the closure. A shared
call path cannot remove all of that work.

Look first at the large bodies that format errors in authentication,
provider routes, Council validation and package load. Some code such
as `ApiError::with_message` already shares its construction path.
The map does not separate inline formatting code from the caller.

## Constants after packing

| Section | Bytes |
| --- | ---: |
| `__TEXT,__const` | 818,828 |
| `__TEXT,__cstring` | 128,883 |
| `__DATA_CONST,__const` | 232,264 |
| Total | 1,179,975 |

| Packed asset | Linked bytes |
| --- | ---: |
| `crates/core/vis-core/src/routes/openapi.gen.json.zst` | 113,317 |
| `crates/store/vis-store-sqlite/src/schema.gen.sql.zst` | 15,033 |
| `crates/core/vis-core/src/views/rules.gen.json.zst` | 7,198 |
| `crates/llm/vis-providers/src/models.dev.gen.json.zst` | 6,784 |
| `crates/core/vis-config/src/schema.gen.json.zst` | 3,559 |
| `crates/core/vis-config/src/builtins.gen.json.zst` | 1,878 |
| `crates/core/vis-engine/src/prompts.gen.txt.zst` | 1,486 |
| `crates/core/vis-core/src/routes/speech/voices.gen.json.zst` | 1,300 |

The P-256 table occupies 151,552 bytes and the ring Curve25519
table occupies 24,576 bytes. The named simple-case-fold table
occupies 29,768 bytes. SQLite also includes two 3,530-byte FTS5
Unicode tables, and parser and query tables beyond the packed
schema. The largest route descriptor array occupies 20,736 bytes
(see the prior [size table](SIZE.md)). Route path and schema name
strings remain. SQL statements not in the packed schema and error
text are also in string or anonymous constant atoms. Neither can
be given an exact total from these names. An anonymous atom can
contain several strings, pointers or padding.

To repeat the attribution, link the small release with a Mach-O
map and run `bin/size-link-map <map> <output> --image <image>`.
Pass each packed asset with `--asset` to match linked data by content.
