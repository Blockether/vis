# Automations and devices

## Automations

Use `vis-agent automations list --json` to read the saved definitions. Use
`automations create FILE` to load a JSON definition (`-` reads standard input).
The command updates a user automation when exactly one has the same name.
Pass an automation ID or a unique ID prefix to `show`, `run`, `pause`,
`resume`, or `delete`. `show --json` reads the full record. `run` returns the
claimed run; use `GET /v1/automations/runs` to read its status.

The native loop and the browser worker use the same `Scheduler::pass` and
SQLite generation 27 tables. The scheduler uses the clock port. It checks
`every`, `once`, and five-field `cron` schedules. The cron parser supports UTC
and fixed offsets, not named time zones or daylight saving time. The browser
can make progress only while its service worker is active. The browser host
does not yet bind a turn runtime.

The public hook checks the signature on the raw body before it can claim a
run. `POST /v1/automations/:automation-id/secrets` rotates the webhook or
callback secret. The definition and run reads do not give these secrets.
The host starts runs through `Services.turns`. It can bind callback delivery
and event signals through `Services.automation_io`. Both native editions use
the shared HTTP client for callbacks and publish `vis.automation.*` to matching
SDK subscriptions. The scheduler checks for new work at least once per second
when idle. The host cannot recover run ownership, sync or run extension
automations, or hide a temporary session from a live list.

`tools/e2e/automation.py` uses a new home, a loopback provider, and a loopback
receiver. It checks a scheduled turn, the matching SDK signal, the signed
callback, and the relay alert. Both native editions passed on macOS ARM64.

## Devices

The native gateway owns `devices.json`. It masks tokens and grants in public
responses. The relay has no device registry. Both native editions use the
shared HTTP client to send relay alerts. The relay is selected in this order:
the device relay URL, `VIS_PUSH_RELAY_URL`, `relay.json`, and the default relay.

A web device without a usable relay grant uses direct Web Push. The gateway
creates a stable P-256 VAPID identity on first use and exposes only its public
key. On Unix, it creates the private key with mode `0600`. Set
`VIS_WEB_PUSH_SUBJECT` to a `mailto:` or `https://` contact URI. The sender
signs a short-lived token for the service origin and encrypts the alert with
RFC 8291. It removes the subscription after HTTP 404 or 410.

This path uses TLS with HTTP/1.1 on port 443. It resolves the service once and
uses only checked public socket addresses. It does not use a proxy or follow
redirects. The response includes the status, not the service response text.
`tools/e2e/web-push.py` checks the native key and rejects private endpoints.
The Rust tests check the VAPID signature and decrypt a record without a live
service. Direct push is connected to device tests and automation alerts, not
turn completion or view input events.

These direct push paths are not bound:

- APNs: signed provider tokens from a file key or the macOS Keychain, HTTP/2
  delivery, retry in the other APNs environment, and token eviction on APNs errors.
- FCM: service-account key loading, OAuth access token exchange and refresh,
  FCM send, and removal of unregistered devices.

The APNs capability reports the file key source. The default host saves the
machine order in `machine-order.json`.
