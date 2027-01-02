# vis-gateway-server dependencies

| Dependency | Use | Size cost |
| --- | --- | --- |
| `core-foundation` | Own Keychain query values and results | Existing locked crate, small macOS wrappers |
| `security-framework-sys` | Store device-local wrapping keys without prompts | Existing locked bindings to the macOS system framework |
| `vis-crypto` | Verify local bootstrap identities | Optional; adds both signature backends and JSON proofs on Unix |
| `vis-identity-client` | Native enrollment and sessions | Optional Unix bootstrap. Moves existing code and reuses the same dependencies |
| `vis-transport` | Verify HTTPS for REMOTE CLI enrollment and requests | Optional Unix bootstrap. Reuses the existing Rustls and platform verifier stack |
| `rcgen`, `tokio-rustls` | Ephemeral certificates and the streaming TLS proxy fixture | Test only. Already locked for vis-llm. No shipped size increase |
| `image` | Scale model input and normalize MCP favicons | Existing locked crate; PNG, JPEG, GIF and WebP plus ICO and its BMP decoder |
| `argon2` | Derive a wrapping key only on explicit passphrase use | Optional Unix bootstrap. Adds `argon2` and `blake2` (79 KiB compressed source); 64 MiB scratch per derivation, one at a time |
| `zeroize` | Clear identity wrapping keys and plaintext buffers on drop | Existing locked crate; small buffer wipe routines on Unix |
| `vis-lang-clojure` | Run Clojure tools and serve the JVM sources | About 390 KiB of Clojure source plus the worker. JVM dependencies resolve on first use |
| `vis-lang-rust` | Run Cargo tools and the REPL driver | Uses the installed Rust toolchain for evaluation |
| `vis-python-runtime` | Check the system interpreter probe | Probe text and decoder only |
| Deno CLI | Run plugin servers and session workers in permission-restricted processes | External installation. Up to four processes per gateway, released after 60 seconds idle. One Deno 2.9.10 process used 26.3 MiB RSS after 100 small async calls on macOS arm64. |
| `vis-cli` | Parse commands and render pinned help | CLI text and validation alone |
| `vis-codec` | Discovery record JSON and key digest | Shared with `vis-gateway-core` |
| `vis-store` | Route all store calls through `Store` | Rows and trait only |
| `vis-store-sqlite` | SQLite backend, opened only by `store/backend.rs` | Includes bundled SQLite |
| `vis-gateway-core` | Run the gateway logic | Route handlers and middleware |
| `vis-contract` | Check route audience and response kind for the owned pipe | Reuses the route table linked by `vis-gateway-core` |
| `vis-inference` | Local model port when sidecars open | `full` only. 1,743,904 bytes on macOS arm64 with media commands and inference dependencies |
| `tokio` | Run tasks on a worker thread per processor (`rt-multi-thread`), TCP, timers, stop signals, plugin processes and sound previews | `rt-multi-thread` lets many sessions run at the same time and adds 116,592 bytes on macOS arm64. Process support is unmeasured alone. |
| `hyper` | Serve and send HTTP/1.1 | HTTP/1.1 server. Outbound provider client adds HTTP/2 and TLS |
| `hyper-util` | Adapt Tokio sockets for Hyper | Adapter only |
| `http-body-util` | Collect HTTP request frames | Body helpers only |
| `getrandom` | Get random bytes for credentials and leases | System random source |
| `ring` | Sign VAPID, bind live voice tickets, encrypt Web Push, and sign MCP DPoP proofs and client assertions (ES256, RS256) | Shared with TLS. Web Push added 16,688 bytes per edition on macOS arm64 at `f529eb9` |
| `md5` | Stable UUID v3 voice presentation IDs, for display only | Included in [inference size](../subsystems/inference.md) |
| `vis-testkit` | Check route answers with the contract | No release cost |
| `notify` | Make the kept session prompt parts old when a skill, guidance, configuration or extension file changes | Shares `notify` 9.0.1 with the search index. FSEvents on macOS, inotify on Linux, ReadDirectoryChanges on Windows. Defaults off; `macos_fsevent` enabled. Unmeasured alone |
| `qrcode` | Companion pairing QR in the terminal, using the same matrix as ZXing | Defaults off, no dependencies, unmeasured alone |
| `windows-sys` | Rename a runtime package without replacing an existing package on Windows | Shared bindings only |
| `serde` | Encode and decode runtime install receipts | Already linked through serialization |
| `serde_json` | Shared cross-host discovery record | Shares the core's existing JSON dependency |
| `libc` | Use POSIX record file locks, local PID checks, and interface addresses | POSIX calls only, shared with Tokio |
| `vis-events` | Session and fleet event hub | Shared with `vis-gateway-core` |
| `vis-engine` | Run turns and maintain the session queue | Adds the turn loop to the host |
| `vis-injection-guard` (`native`) | Apply rules and the optional classifier to tool text | Reuses the existing classifier and runtime |
| `vis-llm-providers` | Canonical requests and responses at the turn boundary | Shared with the turn engine; no transport |
| `vis-llm` (`native`) | Select a provider and run the canonical model call. Outbound HTTP, TLS and provider credentials | Included in the production build measurement below |
| `vis-mcp` | Read MCP over the shared HTTP port or a jailed stdio service | MCP and client callbacks added 66,800 Micro and 83,216 Full bytes on macOS arm64 |
| `vis-tools::worker` | Neutral worker messages. Launch installed Unix workers and verify Windows CLI packages and grants | Shared parser and digest. Separate worker artifact |
| `vis-tools` (feature `native`) | Supply tool ports and run session tools in the host | Included in the production join measurement |
| `vis-tools::jail` | Resolve paths in settings and confine the worker | Loads the pinned jail library at runtime |
| `vis-policy` | Check project access and limit worker grants | Shares policy rules and bounds |
| `vis-tools::jail` on Windows | Observe PIDs and load the pinned copy-in provider | Loads the pinned DLL and helper at runtime |

The macOS arm64 production build added 2,379,264 Micro bytes and 1,615,744 Full bytes for the provider fleet, turn host and confined workers together.

[Native settings file port and typed configuration](vis-config.md).
