# Provider accounts

Status: proposal. Nothing here is built yet, except the shared quota router (`f80ffbfcc`).

## Goal

One person can sign in to the same provider more than once, for example a work and a private
Codex account. Vis uses a second account only when the first cannot take a turn. It never
spreads load across accounts.

## Rules

1. **No round robin.** Accounts of one provider have a fixed order: primary, then fallbacks.
   Vis never rotates or balances requests across them.
2. **Same model first.** When an account is out of quota, try the same model on the next account
   of the same provider. Leave the model only when no account of that provider can serve it:
   `astra@primary -> astra@fallback -> opus@primary -> ...`
3. **A session stays on its account.** Prompt caches and Responses threads belong to one
   account. A running session keeps its account and model while they work, so the cache and its
   cost survive. New sessions and new subagents start at the top of the order.
4. **A subagent starts on its leader's account** when that account has quota, so it can reuse
   the cached prefix.
5. **A manual session pin wins.** A pin names a provider and model, and may name an account.
6. **The gateway owns the router.** One router state for all sessions and subagents. Sessions
   read it; they do not compute availability themselves.

Open decision: a running session that fell back from Astra to Opus. Return to Astra after the
Codex quota resets (fresh cache, higher cost once), or stay until Opus fails (rule 3)?
The current code returns to Astra.

## Quota and reset (built in `f80ffbfcc`)

- A `QuotaExhausted` reply blocks the provider until the reset that the provider names
  (`resets_at`, `resets_in_seconds`, `Retry-After`), or 60 seconds when it names none.
- A background task in the gateway reads usage reports every 30 seconds. Concurrent reads share
  one request. A report row with `is_exhausted` blocks the provider until its window resets.
- A direct refusal and a usage report keep separate deadlines, so a stale report cannot lift a
  fresh refusal.
- Once the deadline passes, the provider returns to its place in the order. No restart.
- Rounded "0%" in the status bar does not block a provider; only `is_exhausted` or a refusal does.

With accounts, all of this moves from the provider to the account. The router already keys
health and limits by entry `id`, so it follows once each account is its own entry.

## Account identity

Vis gives each account its own stable UUID at sign-in, plus a label the person chooses.
The provider's id is not the key:

| Provider | Provider account id | Where Vis has it today |
| --- | --- | --- |
| `openai-codex` | `chatgpt_account_id` from the token | `account_id` in the auth file; `chatgpt-account-id` header |
| `anthropic-coding-plan` | `account.uuid`, else `organization.uuid` | `account_uuid` in the auth file |
| `antigravity` | email | `email` in the auth file |
| `github-copilot` | cache account hash of the OAuth token | Copilot lease |
| API key providers | none | — |

The provider id only detects duplicates: signing in to an account that already exists updates
that entry. It cannot be the key: API key providers have none, and a ChatGPT team workspace id
can be shared by several people.

## Files

```
~/.vis/auth/<kind>/<uuid>.json        # tokens, mode 0600
~/.vis/auth/<kind>/<uuid>.json.lock   # one refresh lock per account
~/.vis/state.yml                      # order and labels, no secrets
```

- A refresh of one account never waits for another.
- Logout removes one account file.
- One migration at update: `~/.vis/<kind>-auth.json` becomes `auth/<kind>/<uuid>.json`,
  the primary account. No compatibility reader after cutover.
- API keys stay in config or the secret store, one entry per account.

## Changes by layer

| Layer | Change |
| --- | --- |
| `vis-config`, `fleet.rs` | An entry has `id` (account UUID) and `kind` (`openai-codex`). Presets, OAuth adapters and limits look up `kind`. `without_duplicate_ids` stops dropping the second account. |
| `vis-llm-providers` | `OAuth::file()` takes the account. `usage_request` and codecs read `kind`. About 135 provider-id literals in 23 files, and 13 `preset(&def.id)` lookups, move to `kind`. |
| Credentials | One file and lock per account. Sign-in targets a named account. |
| Router | Order accounts inside a provider. Fallback walks accounts of the same model first, then models. Health and limits stay keyed by entry `id`. |
| Sessions | Store the account with the route. `cache_account` already exists for prompt caching. |
| `contract/` | Provider row gets `accounts: [{id, label, provider_account, status, limits}]`. Route `{provider, model}` gets optional `account`. Auth start takes a label and an optional account id. |
| SDK, TUI, Companion | Pick an account at sign-in and when pinning a model. Status bar shows the active account per provider; hover shows every account. |

`contract/` changes land with the gateway, TUI, Companion and SDK in the same work.

## SDK

The Python SDK has no account concept. Its provider methods are generated from
`contract/schema/gateway.json` and keyed by `provider-id`
(`get_provider_limits`, `post_provider_auth_start`, ...). Limit scopes already include
`account`, but nothing names one.

So the gateway owns accounts, and the SDK follows the contract:

- Account rows, the `account` field on routes and the auth label come from `vis-gen`.
  No hand-written wrapper.
- Account-scoped routes take `/v1/providers/:provider-id/accounts/:account-id/...`;
  provider routes without an account act on the primary account.
- The SDK never picks an account. Routing stays in the gateway (rule 6).

## Steps

1. Split `id` from `kind` in config and fleet; read presets by `kind`. Existing entries get
   `kind = id`.
2. Account auth files and locks, with the one-time migration.
3. Router: account order, same-model fallback, session account pin, subagent start on the
   leader's account.
4. Contract, then SDK, TUI and Companion together.
5. Later: per-model blocks inside an account, one trial request after a reset, ignore usage rows
   whose reset already passed.

## Prior art

- CLIProxyAPI: one credential per account; `round-robin`, `weighted-round-robin` or
  `fill-first`; per-account `NextRetryAfter` and per-model `ModelStates`. Vis takes per-account
  and per-model state, and only fill-first ordering.
- better-ccflare: accounts with priority and `rate_limited_until`; a reset from the provider
  benches the account until then; one probe after a cooldown; a past reset never counts as
  exhausted; session affinity for cache. Vis takes all four, not the balancing strategies.

## Terms of service

Pooling several personal subscriptions to get around a plan limit can break OpenAI or Anthropic
terms. The supported case is distinct accounts with their own purpose, such as work and private.
