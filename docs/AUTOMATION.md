# Automations and devices

The native gateway schedules automations and sends device alerts.

## Automations

| Command | Result |
| --- | --- |
| `vis-agent automations list --json` | Saved definitions. |
| `automations create FILE` | Loads JSON. Use `-` for stdin. Updates a user automation if exactly one name matches. |
| `show`, `run`, `pause`, `resume`, `delete` | Take an ID or unique prefix. `show --json` returns the full record. `run` returns the claim. Read status with `GET /v1/automations/runs`. |
| `POST /v1/automations/:automation-id/secrets` | Rotates a webhook or callback secret. Definition and run reads omit secrets. |

`Scheduler::pass` uses SQLite automation tables and the clock port. It checks `every`, `once` and five-field `cron` at least once per idle second. Cron supports UTC, fixed offsets and named zones with daylight saving.

Hooks verify the raw-body signature before claiming a run. `Services.turns` starts runs. `Services.automation_io` handles callbacks and matching SDK `vis.automation.*` signals. Both native editions use the shared HTTP client. Run ownership recovery, extension sync and runs, and hiding temporary sessions from live lists are unsupported.

`tools/e2e/automation.py` passed for both editions on macOS ARM64. It uses a fresh home and loopback provider and receiver to check a scheduled turn, SDK signal, signed callback and relay alert.

## Devices

The gateway keeps `devices.json` and masks tokens and grants in replies. The relay has no registry. Both editions send relay alerts through the shared HTTP client. Relay order is device URL, `VIS_PUSH_RELAY_URL`, `relay.json`, then default.

Web devices without a usable grant use direct Web Push. The gateway creates a stable P-256 VAPID key at first use, exposes its public key and creates the Unix private file with mode `0600`. Set `VIS_WEB_PUSH_SUBJECT` to a `mailto:` or `https://` contact URI. The sender signs a short-lived origin token, encrypts with RFC 8291 and drops subscriptions on 404 or 410.

Direct push uses TLS, HTTP/1.1 and port 443. It resolves once and uses checked public addresses. Proxies and redirects are disabled. The reply returns status alone. Device tests and automation alerts use this path. Turn completion and view input events do not.

`tools/e2e/web-push.py` checks the native key and rejects private endpoints. Rust tests verify VAPID signatures and decrypt a record offline.

| Unwired path | Missing operations |
| --- | --- |
| APNs | Signing with a file key or macOS Keychain, HTTP/2 delivery, retry in the other environment and token eviction on error. Capability reports the file key source. |
| FCM | Service-account key loading, OAuth access token exchange and refresh, sending and removing unregistered devices. |

The default host saves machine order in `machine-order.json`.
