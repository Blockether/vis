# Provider accounts

Status: partly built. Built: the shared quota router (`f80ffbfcc`), rule 3 for sessions
and subagents, account ids and order (step 1, `aa2acb874`) and per-account auth files,
locks, leases, projects and the migration (step 2, `30fb2e6a6`). Step 3 in part: account
order and per-account health in the router and driver. Step 4: the contract (`fdd9cfc33`),
the SDK routes (`83b004e24`), the Companion screens (accounts per provider with
status and limits, add with a label, sign in and out per account, pin text
`provider@label/model`), the gateway handlers for the account paths (`eb6394806`) and the
pinned account (store generation 45), the account on the turn row and stickiness to it,
rule 4 and the driver honouring a pinned account. The Companion model menu lists
`provider@label/model` per signed-in account when a provider has two or more, send `account`
on the pin, mark the pinned one and offer Auto. Their status bar and session header show
`provider@label/model` for the account the session runs on, read from `default.account` in
`GET /v1/sessions/:sid?include=model`. A gateway test over HTTP covers rules 2,
3 and 5 with two accounts. The turn row keeps its account from the first step, and the
Alibaba console sign-ins moved to `auth/`. Rule 6 for projects: one health map per project. Step 5: per-model
blocks, one trial request after a reset, and stale usage rows ignored. The gateway asks
before it saves a sign-in whose workspace id another account has (`confirm-account`), and the
Companion puts that question to the person, after PKCE and device-code sign-ins
(tests in `vis-llm/tests/oauth.rs`). Both Alibaba plans share one console sign-in per site.

## Goal

One person can sign in to the same provider more than once, for example a work and a private
Codex account. Vis uses a second account only when the first cannot take a turn. It never
spreads load across accounts.

## Rules

1. **No round robin.** Accounts of one provider have a fixed order: primary, then fallbacks.
   Vis never rotates or balances requests across them.
2. **Same model first.** When an account cannot serve a turn, try the same model on the next
   account of the same provider. Leave the model only when no account of that provider can
   serve it: `astra@primary -> astra@fallback -> opus@primary -> ...`
   An entry of a models setting that names an account keeps its model on that account. The
   next entry follows it: `astra@work -> opus@primary -> ...`
3. **A session keeps its route while it works.** Prompt caches and thread state belong to one
   account. A session reuses its last route `{provider, account, model}` until that route
   fails. New sessions and new subagents start at the top of the order.
4. **A subagent starts on its leader's account** when its first route has the leader's
   provider and model and that account has quota. Otherwise it starts at the top of its own
   `subagent_models` order.
5. **A manual session pin wins.** A pin names a provider and model, and may name an account.
6. **The gateway router is the only account picker.** One router state for all sessions,
   subagents and projects. Sessions, clients and the SDK never pick an account.

Decided: a session does not go back after a quota reset. A session that fell back to Opus
stays on Opus while Opus works, even when Astra has quota again. It leaves Opus only when
Opus fails, or when the user picks a model. `agents::session_routes` puts the route of the
last turn first, and `subagent_routes` does the same for a child's follow-up turns. The store
reads the route from the newest turn row. A fork keeps the route of its source. With
accounts, the turn row must also store `account`.

## Names

| Name | Meaning | Example |
| --- | --- | --- |
| `provider` | Provider kind, on the wire and in settings | `openai-codex` |
| `account` | Vis account UUID, optional on the wire | `5f1c...` |
| `label` | Name the person gives the account | `work` |
| `provider_account` | Account id that the provider reports, display and duplicate checks only | `chatgpt_account_id` |

- Settings, presets, `model_pref`, turn and agent rows keep `provider` = kind. They stay valid.
- The router works on `Pick {provider, account, model}`. Health and limits key on `account`.
- Every account, including the primary, gets a UUID at migration. The UUID never changes, so
  the prompt cache namespace (kind plus account) stays stable after that one change.
- Pin text: `provider/model` or `provider@label/model`.
- The contract already uses `account_id` for something else. New fields use `account` and
  `provider_account`.

## Quota and reset (built in `f80ffbfcc`)

- A `QuotaExhausted` reply blocks the provider until the reset that the provider names
  (`resets_at`, `resets_in_seconds`, `Retry-After`), or 60 seconds when it names none.
- A background task in the gateway reads usage reports every 30 seconds. Concurrent reads share
  one request. A report row with `is_exhausted` blocks the provider until its window resets.
- A direct refusal and a usage report keep separate deadlines, so a stale report cannot lift a
  fresh refusal.
- Once the deadline passes, the provider returns to its place in the order. No restart.
  One request tries it first (`Admission::Trial`); the others take the next route until that
  request answers. A refusal blocks it again; a success opens it for all.
- A usage report with quota left lifts the report's own block. A row whose reset already
  passed blocks nothing, even with `is_exhausted`.
- A quota refusal whose message names the model blocks only that model on that account
  (`router::model_key`, `account#model`). The account's other models still run, and the
  same model runs on the next account (rule 2). Any other quota refusal blocks the account.
- A rounded "0%" in the status bar does not block a provider; only `is_exhausted` or a refusal
  does.

Projects (rule 6): the base driver keeps one health map per project, keyed by the session's
canonical root (else the session id). `ModelDriver::scoped(project, ...)` uses it, so the next
turn of the project sees a refusal. Route choice (`agents::scoped_routes`) asks
`Routing::project_blocked(session)` and skips those providers, as it skips machine providers
that `route_available` rejects.

## Router changes

- Built: `Pick {provider, account, model}`, account None = primary. `router::Provider.accounts`
  lists the fallback accounts from `Credentials::accounts`. `candidates` expands each model
  into one route per account and sorts by pin or list position, then model, then account
  (rule 2). A priority entry is a `Listed`, not a `Pick`: its `Accounts` say `Each`, `Primary`
  or `Named`. An entry without `account` lists every account of its model; with one, only that
  account, also when its model is the pinned one. So `ordered_routes` needs no expansion.
- Built: health and quota key on the account id, the primary's too (`provider@uuid`), so a
  new account order moves no state. Only credentials without accounts (project, test) key on
  `provider`. A usage report blocks the current primary. A quota refusal blocks a whole
  account, or one model on it when its message names the model.
- Built: the driver skips one account after a failure, not the whole provider, and resolves
  credentials with `resolve_account`. A project overlay (`scoped`) keeps the machine accounts.
- Built: the reply names the account it ran on (`ContinuationFacts.account`). A routed turn
  runs first on the account that the first `model_priority` entry names, unless a pin names
  one. So a session stays on a fallback account after the primary resets (rule 3).
- Built: spawn takes the plain `subagent_models` order, not the leader's last route. A child
  that the person pinned (`llm_pref_at` set) runs on its pin; a spawn's own model is no pin.
- Built without `account`: the route of the newest turn goes first while `ordered_routes`
  keeps it, that is while the router can use it. `model_pref` cannot hold it: setting
  `model_pref` turns priority routing off.
- Built (store generation 44): `session_turn_state.llm_root_account` holds the account of the
  route, NULL = primary. `Store::session_route` returns `{provider, account, model}`. The
  reply names its account; the first routed step writes provider, model and account to the
  turn row with the step itself, so a gateway restart in the middle of a turn keeps them. The next
  turn puts `{provider, account, model}` first in `model_priority` while that account has
  quota, then the same model on the other accounts. A new subagent takes its leader's account
  when the leader's route is first in `subagent_models` (rule 4).
- Built: choosing a model or Auto stamps `session_soul.llm_pref_at`. A turn sticks only to a
  route of a turn that started after that choice, so Auto starts at the top of
  `model_routing`.
- Built (store generation 45): `session_soul.llm_pref_account` holds the pinned account,
  NULL = the router picks. `PATCH /v1/sessions/:sid/model` and session create take
  `account`; it needs `provider` and `model` (else 400) and must be listed in the
  provider's fleet row (else 404 `unknown-account`). A fork keeps it; a subagent does not.
  `model_pref.account` returns it. Clients turn `@label` into the id; the gateway takes
  ids only. `turns.rs` passes it as `pin_account`; the driver puts it first, and the
  primary's id means the primary.
- Built: thread cursors (also on disk, `provider-threads/<session>@<account>`), Codex sockets
  and the OpenCode `x-opencode-session` header key on `session@account`.
- Test (`driver/account_tests.rs`): `astra@A -> astra@B -> opus@A`, and a second turn that
  stays on `astra@B` while A has no quota.
- Test (`turns/behavior_tests/accounts.rs`, over HTTP with the real driver): add and sign in
  account B, A refuses with quota, the same model runs on B, later turns stay on B also after
  A resets, a pin on A runs on A, and Auto goes back to the top of the order.

## Account identity

Vis gives each account a UUID at sign-in, plus a label. The provider id is not the key:

| Provider | `provider_account` | Shared by several people? |
| --- | --- | --- |
| `openai-codex` | `chatgpt_account_id` from the token | Yes, for a team workspace |
| `anthropic-coding-plan` | `account.uuid`, else `organization.uuid` | The organization fallback is |
| `antigravity` | email | No |
| `github-copilot` | cache account hash of the OAuth token | No |
| API key providers | none | — |

Duplicate check: sign-in to an account with the same per-person id updates that entry. A
workspace or organization id never merges two entries by itself. When another account already
has it, `auth/complete` and `auth/poll` answer `confirm-account` with that account and its label,
and save nothing. The client asks the person and sends `confirm`: `same` updates that account,
`new` saves to the account of the flow. A client never answers alone. Without a per-person id,
Vis never merges.

## Files

```
~/.vis/auth/<provider>/<uuid>.json        # tokens or key, mode 0600
~/.vis/auth/<provider>/<uuid>.json.lock   # one lock per account
~/.vis/state.yml                          # order and labels, no secrets
```

Today one gateway-wide mutex (`serial`, `credentials.rs`) guards the Copilot lease, command
keys and the Antigravity project lookup, and the Copilot lease and Antigravity project each
have one slot. Accounts need a map keyed by account UUID for the lock, the lease and the
project. Then a refresh of one account never waits for another, and two accounts never
overwrite each other's lease.

Built in `30fb2e6a6`: one gate map keyed by purpose and account replaces `serial`; the
Copilot lease and the Cloud Code project are maps keyed by account UUID. The primary account
UUID is derived from the kind (`accounts::legacy_id`), so a repeated migration writes the same
file. Order and labels: `provider_accounts.<kind>: [{account, label}]` in `state.yml`; without
rows, the legacy id is the primary and unlisted files follow, sorted. Settings keys, key
commands and the environment belong to the primary only. An enterprise Copilot realm keeps
its files in `auth/github-copilot/<realm tag>/`, one level deeper. Only `antigravity` (email)
and `github-copilot` (token hash) count as per-person ids; Anthropic's id can be an
organization, so it never merges. The Alibaba Cloud console sign-in is one file per site,
`auth/alibaba-cloud/<intl|cn>.json`, with one lock. The primary accounts of both plans read
it. A refresh turns its refresh token, so a copy per plan would sign the other plan out; a
sign-in or sign-out on one plan acts on both. A key file cannot hold it, since a key change
rewrites that file.

Migration, once at update, safe to run twice:

| Old file | New files |
| --- | --- |
| `openai-codex-auth.json` | `auth/openai-codex/<uuid>.json` |
| `anthropic-auth.json` | `auth/anthropic-coding-plan/<uuid>.json` |
| `antigravity-auth.json` | `auth/antigravity/<uuid>.json` |
| `github-copilot-auth.json` | `auth/github-copilot/<uuid>.json` |
| `github-copilot-auth-<realm tag>.json` | `auth/github-copilot/<realm tag>/<uuid>.json` |
| `zai-auth.json` | split: `auth/zai/<uuid>.json`, `auth/zai-coding-plan/<uuid>.json` |
| `alibaba-auth.json` | split: `auth/alibaba-coding-plan/...`, `auth/alibaba-token-plan/...` |
| `alibaba-cloud-<intl\|cn>-auth.json` | `auth/alibaba-cloud/<intl\|cn>.json`, one file for both plans |
| `auth/<plan>/console/<intl\|cn>/<uuid>.json` (copies per plan) | `auth/alibaba-cloud/<intl\|cn>.json`; the newest wins |
| `openrouter-auth.json`, `opencode-auth.json` | `auth/openrouter/...`, `auth/opencode-go/...` |

Each step holds the old file's lock, writes the new file, reads it back, then deletes the old
one. The new file keeps the old file's time, so when several old files move to one file, the
one written last wins in any order. A token refresh during migration waits for the lock, so no refresh is lost. API keys move
with their files; they are not only in config. When both files exist, the one written last
wins, so a token that an older Vis rotated is kept. A file that fails stays for the next start
and does not stop the others. The jail and snapshot redaction treat `auth/` as credentials.

## SDK

The SDK has no account concept today. Its provider methods are generated from
`contract/schema/gateway.json` and keyed by `provider-id` (`get_provider_limits`,
`post_provider_auth_start`, ...). Limit scopes already include `account`, but nothing names one.

The gateway owns accounts. The SDK follows the contract. These rules are fixed:

1. **Accounts live in `contract/`.** The provider row lists its accounts. A route
   `{provider, model}` takes an optional `account`. Auth start takes a label and an optional
   account id. `vis-gen` generates the SDK from it. No hand-written SDK wrapper.
2. **Account routes have their own path:** `/v1/providers/:provider-id/accounts/:account-id/...`
   for auth, logout, limits and status. The same path without `accounts/:account-id` acts on
   the primary account.
3. **The SDK never picks an account.** Only the gateway router picks. The SDK may pass an
   account only where the person chose one: sign-in, logout, a limits read or a session pin.
   It never retries on another account and never reads quota to choose one.

Contract shape (built in `fdd9cfc33`; fixture `contract/fixtures/provider-accounts.json`):

- `GET /v1/providers` rows list `accounts: [{account, label, provider_account, is_primary,
  status, limits}]`.
- `POST /v1/providers/:provider-id/accounts` adds an account with a label and returns its
  `account`. Sign-in then uses the account path.
- Writes without an account (auth, logout, reset credits) act on the primary account, as rule 2
  of this section says. Clients that show several accounts always send the account.

## Steps

1. Names: `Pick {provider, account, model}`, account UUIDs for every entry, router health keyed
   by account. Existing entries become the primary account of their kind.
2. Auth files, per-account locks, lease and project maps, and the migration.
3. Router: account expansion in `ordered_routes`, account order in `candidates`, session
   `route`, thread cursors per account, subagent start on the leader's account, one health
   map for projects.
4. Contract, then SDK and Companion together.
5. Built: per-model blocks inside an account, one trial request after a reset, usage rows
   whose reset already passed are ignored.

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
