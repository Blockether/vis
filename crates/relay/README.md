# Companion push relay

The Rust relay sends Companion push notifications with publisher-owned APNs
and FCM credentials. Gateways send delivery grants. The APNs key must match
the app's Apple team and topic.

```
app     -> POST /v1/grants  {device_token}   => encrypted delivery grant
app     -> registers the grant with its paired gateway
gateway -> POST /v1/push    Bearer <grant>   => relay authenticates and sends
```

## Grant storage

`crates/relay/vis-relay-core/src/grant.rs` seals the device token, platform, environment and expiry with
AES-256-GCM and a Worker secret. Gateways get only the grant.

```
vg1.<base64url( iv(12) || AES-GCM({device token, platform, environment, expiry}) )>
```

| Property | Behavior |
| --- | --- |
| Integrity | GCM authenticates the fields. `additionalData` authenticates the format version. The relay rejects modified grants. |
| Storage | No device-token database, D1, KV, Durable Object, cron or queue. |
| Expiry | The relay reads expiry from the grant. `GRANT_TTL_DAYS` defaults to 90. |
| Revocation | Rotate `RELAY_SEAL_KEY` and remove the old key to revoke its grants. Individual grants can only expire. |

## No OAuth callbacks

MCP and model-provider callbacks return to the initiating client, which talks
directly to its gateway. Device authorization goes straight to the provider.
Keep authorization codes, state, PKCE verifiers and provider tokens off the
relay. It returns `404` for OAuth paths, including shared HTTPS callbacks and
browser fallbacks.

## Routes

| Route | Caller | Response |
| --- | --- | --- |
| `GET /healthz` | Anyone | Provider availability, topic, `is_accepting_grants` and active limits |
| `POST /v1/grants` | App, public | `201 {grant, relay_url, platform, environment, expires_at}` |
| `POST /v1/push` | Gateway, `Authorization: Bearer <grant>` | `200 {is_delivered:true}` |

| Status | Meaning |
| --- | --- |
| `404` | Invalid or expired grant. Gateway removes the registration. |
| `410` | Provider reports an unavailable device. Gateway removes the registration. |
| `429` | Rate limit |
| `502` | Provider failure |
| `503` | Missing relay credentials for the platform |

```bash
curl -sS -X POST "$RELAY/v1/grants" -H 'content-type: application/json' \
  -d '{"device_token":"<64 hex from APNs>","platform":"ios"}'

curl -sS -X POST "$RELAY/v1/push" -H "authorization: Bearer $GRANT" \
  -H 'content-type: application/json' \
  -d '{"title":"vis","body":"needs your input","data":{"session_id":"abc"}}'
```

## Request limits

| Check | Limit or behavior |
| --- | --- |
| Pushes per client address | `PUSH_ADDRESS_LIMIT`: 60/min, checked before reading or decrypting the body |
| Grant creation | `MINT_LIMIT`: 5/min per address |
| Pushes per device | `PUSH_DEVICE_LIMIT`: 20/min, keyed by device-token hash across all grants |
| Request body | 16 KiB maximum; `MAX_REQUEST_BYTES` may lower it |
| Payload fields | 4 KiB per field and at most 32 data keys |
| Provider payload | 4 KiB; long previews are shortened with `is_truncated`, oversized data returns `413 payload_too_large` |
| Device tokens | Platform-specific format validation at grant creation |
| Provider requests | 10-second timeout |

The Worker enforces limits on `workers.dev` too. A custom-domain WAF rule can
reject oversized requests before the Worker runs. Check Cloudflare limits and
pricing before deployment and set a spending limit where available.

Anyone with a valid grant can send pushes to its device. Push exposes neither
sessions nor device tokens. The relay receives titles, bodies and data without
end-to-end encryption.

## Native server

Run `cargo run --locked -j2 -p vis-relay-server` from the workspace root.
Set `RELAY_ORIGIN` to the public HTTPS origin and supply the same grant and
provider secrets as for the Worker. Set `RELAY_BIND` to change the default
`127.0.0.1:8787`. Terminate TLS at a reverse proxy. The server counts the
TCP peer, not forwarding headers: clients behind one proxy share its quota.
Counters live in one process. Do not spread traffic across replicas without
an upstream rate limit.

## Worker build

`vis-relay-core` owns the routes, grants, payloads, signing and delivery.
`vis-relay-worker` exposes that code to `src/index.ts`, which supplies Worker
streams, rate limits, timers and fetch. Use Clang with a Wasm backend
(Homebrew LLVM on macOS). Run the Worker commands below from
[`vis-relay-worker/cloudflare/`](vis-relay-worker/cloudflare/) in a build worktree:

```bash
rustup target add wasm32-unknown-unknown
cargo install --locked -j2 wasm-bindgen-cli --version 0.2.130
npm ci
npm run build
```

## Deploy

```bash
npx wrangler secret put RELAY_SEAL_KEY        # openssl rand -base64 32
npx wrangler secret put APNS_KEY_P8           # the AuthKey_XXXX.p8, whole file
npx wrangler secret put FCM_SERVICE_ACCOUNT   # the service-account JSON
npm run deploy
```

Set `APNS_KEY_ID`, `APNS_TEAM_ID`, `APNS_TOPIC`, `APNS_DEFAULT_ENV`,
`GRANT_TTL_DAYS` and `MAX_REQUEST_BYTES` under public `vars` in `wrangler.jsonc`.
Use APNs for iOS, FCM for Android, or both.

If `/healthz` shows `fcm.is_available` is false, check `FCM_SERVICE_ACCOUNT`
for valid service-account JSON. Decode hex from macOS Keychain first.

```bash
security find-generic-password -s vis-fcm -a service_account -w \
  | python3 -c "import sys; sys.stdout.write(bytes.fromhex(sys.stdin.read().strip()).decode())" \
  | npx wrangler secret put FCM_SERVICE_ACCOUNT
```

```bash
export VIS_PUSH_RELAY_URL=https://push.example.com
```

The store app and gateway default to the publisher's relay. The app gets a
grant there and registers `{grant, relay_url}` with its paired gateway over HTTPS.
`VIS_PUSH_RELAY_URL` overrides the gateway default. For self-hosting, use the app
build's credentials and set the relay URL in that build.

`npm run dev` uses `--remote` for APNs HTTP/2 support, which local workerd lacks.

### Rotating encryption keys

```bash
npx wrangler secret put RELAY_SEAL_KEY_PREVIOUS   # the current value
npx wrangler secret put RELAY_SEAL_KEY            # a new one
```

The relay accepts both keys and issues grants with `RELAY_SEAL_KEY`. Remove
`RELAY_SEAL_KEY_PREVIOUS` after devices re-register, or immediately to revoke
that key's grants.

## Verification and deployment

`.github/workflows/relay.yml` runs on changes to the relay, deployment helpers
or workflow, and on manual dispatch.

| Job | Behavior |
| --- | --- |
| **verify** | Also runs on PRs. Checks types, format, lint, Worker behavior and deployment helpers. |
| **deploy** | Only on manual dispatch from `main`. Uses the verified Wasm artifact and runs `wrangler deploy`. With either Cloudflare secret missing, it skips with a `::notice`. |
| Health checks | With `RELAY_HEALTHCHECK_URL`, deploy requires an enabled production Custom Domain and configures HTTP → HTTPS. GET and HEAD must return 308 and preserve path and query. `/healthz` must report that the relay accepts grants and has at least one provider. Checks retry during propagation. Bad redirects or health fail the deployment. |

| Where | Name |
| --- | --- |
| Secret | `CLOUDFLARE_API_TOKEN` (Workers Scripts:Edit and the Custom Domain zone's Single Redirect:Edit), `CLOUDFLARE_ACCOUNT_ID` |
| Variable | `APNS_KEY_ID`, `APNS_TEAM_ID`, `APNS_TOPIC`, `APNS_DEFAULT_ENV`, `GRANT_TTL_DAYS`, `RELAY_HEALTHCHECK_URL` |

Set `RELAY_HEALTHCHECK_URL` to `https://<custom-domain>/healthz`. The HTTPS
helper edits one edge rule for that hostname before the Worker runs. It
leaves unrelated rules, zone settings, DNS, certificates and local development
alone. [HTTPS helper](../../scripts/cloudflare-https.mjs)

Keep `RELAY_SEAL_KEY`, `APNS_KEY_P8` and `FCM_SERVICE_ACCOUNT` in Cloudflare.
`wrangler deploy` keeps existing secrets. Deploy config reuses public Worker
variables that CI leaves unset.

## Tests

```bash
npm run build
npm run typecheck
npm test
```

Tests mock providers and rate limiters. WebCrypto verifies ES256/RS256 signatures.
The suite runs without a Cloudflare account or provider calls.
