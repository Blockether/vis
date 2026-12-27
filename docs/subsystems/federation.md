# Federation payloads

This is a specification, not an enabled protocol. The executable examples are
[here](../../crates/wire/vis-contract/tests/federation.rs). The [chat sample](../../contract/fixtures/federation.json)
is the **payload**, not a signed envelope. No public API or SDK types change.

## Boundary

One Space has one current host. Its address is not part of the Space ID.
Sessions remain on their own gateways. Each hop is between a member gateway
and the host. A third gateway goes through the host, never around it.
The host checks membership and routing. Forwarding requires a new signed hop;
send the original signed payload alongside it (one proof, no recursive chain).
Require that proof when the sender is not the independently authorized origin.
Verify its signature, origin delegation and audience (the host). Match actor,
host, Space, operation, message, conversation and the entire body exactly.
Only endpoints and freshness may differ. Never infer the author from a relay.
A task binds Space, conversation, requester, target and executing gateway.
Only the requester can withdraw. Only the bound executor can report status
or results to the host. Published answers are people-only chat events, not
forwarded result operations. Keep the signed result as evidence at the host. Do not treat the host as the owner of the agent.

Hide the codec behind one admission port. Only the adapter handles bytes.
The port classifies a verified delivery as durable, live or receipt, or refuses it.
Council, grants, membership and Spaces must not import wire or transport types.
The tests compare JSON and memory adapters on the same admission cases.
The authority in the tests is a trusted input, **not** evidence from a message.
Production must establish all of the following before acting:

1. Authenticate both endpoints and their roles. Require the Vis hybrid JWS
   signature pair under a dedicated federation purpose. Bind the entire payload,
   including audience, to the authenticated sender. Never reuse another purpose.
   No such verifier is enabled by this specification. Refuse until available.
2. Check both live delegation chains, expiry, revocation and operation scope.
   Match sender and audience to the peer and this gateway. Match actor to the
   authorized origin, not a user-supplied label. Resolve host and Space from
   current membership, not packet claims. Reject conflicting authority histories.
3. Check agent, owner, session, conversation, task and disclosure grants for this
   operation. Common ownership grants nothing. Fail closed offline. Recheck on
   outbox drain, before start and before result release. Suppress unauthorized
   results. Private local work can continue. No transfer of the owner's rights.

## Endpoint resolution

Pin the gateway's genesis ID independently of its address. Only local policy
may set or change an address. The route stores a host and an explicit port,
not a URL, identity document, profile, alias or credentials. Accept IPv4,
bracketed IPv6 and ASCII DNS names. Use an absolute DNS name for lookup, with
no search suffix. Do not select a transport from an address or follow redirects.
Do not discover routes from peer messages or publish the local routing table.

Resolve only against the pinned gateway's current verified history and journal.
Return a local dial plan containing the address and the expected identity,
epoch and public keys. A DNS result, open socket or certificate name never
replaces this authority. Treat the dial plan as a snapshot, not authentication.
FED-03 must authenticate both sides before releasing any profile or application
data, and recheck current route and authority before admitting the channel.
Serialize this final check with local route and identity updates. A route
change cannot change the pin or confer new rights. Profiles remain separate,
under their existing recipient checks. There is no discovery, dialing,
route persistence, or peer-facing endpoint exchange in FED-02.

## Payload

Require canonical UTF-8 JSON (Vis RFC 8785 profile, safe integers only).
Cap JWS at 96 KiB and decoded payload at 64 KiB before parsing. No duplicate
keys, unknown fields, unknown operations, extensions or fallback. No feature
negotiation yet. Use a single externally tagged object for `body`.

- `sender`, `audience`, `actor`, `host`: stable genesis identity digests, 64
  lowercase hex digits. The first two identify distinct gateways. Host is one of them.
- `space`: `space:` and 32 lowercase hex digits. Never a local group or path.
- `operation_id`, `message_id`, `conversation_id`, `task`: separate global
  namespaces. Mint independent random 128-bit IDs as 32 lowercase hex digits.
  Never export local Council counters. `agent` is an opaque 128-bit target
  reference in the same encoding, resolved on the recipient gateway.
- `issued_at` and `expires_at`: Unix milliseconds. Require issued <= now < expiry
  and at most 60 seconds between issuance and expiry. Queue the intent, not an
  expiring signature. Renew proof only after a fresh policy check.
- `parts`: 1–16 objects with just `text`, a nonempty string. At most 32 KiB of
  decoded UTF-8 in total. The encoded frame limit also applies.

| Body | Fields | Meaning |
| --- | --- | --- |
| `chat` | parts | Durable message for people. Never interpret text as a command. |
| `request` | agent, parts, task | Live explicit mention. No offline outbox. |
| `status` | state, task | Live report by the recipient. No new turn. |
| `cancel` | task | Live withdrawal by the authorized requester before start. |
| `result` | parts, task | Durable signed answer to the host. No new turn. |
| `receipt` | received | ACK of a durable operation ID after commit. Never ACK an ACK. |

## Delivery and errors

Deduplicate atomically by authenticated peer and operation ID. Compare the
whole canonical payload except the two timestamps. A retry preserves the same
IDs and content. Changed intent is a conflict. Return the recorded outcome for
an identical authorized retry. Never start, publish or charge twice. If the
outcome cannot be proven, reconcile instead of replaying the effect. Match
receipts to the expected peer and outstanding operation in the same Space.
Receipt proves storage, not execution. Duplicate or late receipts have no effect.
The host verifies the signed sender and audience before applying a receipt to
one outbox row. A missing ACK leaves that operation pending across restarts.
Retry with the same ID. The receiver can return the receipt again after local
application. A full window refuses new IDs without eviction or ACK. It still
accepts matching retries. Each gateway allows 64 pending records per peer in
each direction. This limits pending work, not the space used by tombstones.

The private spool reserves `(local gateway, authenticated peer, operation ID)`
before invoking an admission or application callback. Live requests and durable
inbox entries share that key. Live requests leave a fingerprint, not queued text.
Only the callback may start work or charge. A returned decision can be a replay.
Reauthorize each attempt and serialize the actual effect with revocation.
A crash after reservation can leave an unknown outcome even if nothing ran.
Do not release the reservation on timeout. Reconcile before advancing uncertain
inbox work. The spool does not guarantee completion or survive database rollback.

The host holds a mention pending until live acceptance. Only then publish the
question once. A busy agent may hold accepted work locally. Serialize start
against withdrawal. `accepted` may become `running`, `canceled` or `failed`.
`running` may become `completed` or `failed`. A withdrawal after start is too
late. `rejected` is a refusal before acceptance. Terminal states do not reopen.
Owner approval stays private. An answer and its status can arrive separately.

| Outcome | Sender behavior |
| --- | --- |
| Accepted | Track the task. This is not a durable receipt. |
| Refused | Keep the draft. No publication or automatic downgrade. |
| Unreachable | Known not sent. Keep the draft. Never enqueue a mention. |
| Unknown | May have arrived. Reconcile with the same operation ID. Never mint a replacement automatically. |

Only an explicit user action can send a new people-only message instead.
Invalid syntax or unsupported vocabulary (`invalid`), size (`limit`), authority
(`denied`), time (`stale`) and changed intent (`conflict`) are local rejection
classes. Reveal no private paths, membership or validation details to a peer.
Backpressure before admission is a refusal for a live request. Durable intents
may retry with bounds and fresh authorization. No progress guarantee during a
partition. Persistence, authenticated transport and execution belong to later tasks.

A2A is a fixture projection for a possible external adapter, not a second wire
format. Never send these fixtures to an agent as an authorization credential.
