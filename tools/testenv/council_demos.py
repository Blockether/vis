"""Acceptance scenarios, shared gateway first. Not a product or wire API.

Pass shared_gateway or paired_gateways a fresh driver: perform(action, **inputs)
returns one Observation after draining effects. Use two scoped Companion clients,
synthetic private sessions, an isolated summary extension and a counting provider.
Count ALL launches, inference and charges across both sides since the last step,
including retries and background work. Normalize handles to stable labels and
return only observed outputs, including unexpected disclosures. Keep the same
clients, tickets and counters across disconnects. Tests use synthetic observations;
only a real driver on a recorded revision can establish demo acceptance.
"""
from dataclasses import dataclass
from hashlib import sha256


DATA = b"value\n2\n3\n7\n"
DIGEST = sha256(DATA).hexdigest()
# The fixture normalizes the verified chart to its plotted values, not its format.
CHART = (2, 3, 7)


@dataclass(frozen=True)
class Observation:
    status: str
    output: object = None
    launches: int = 0
    inference: int = 0
    charges: tuple = ()


def check(perform, action, expected, **inputs):
    actual = perform(action, **inputs)
    if actual != expected:
        raise AssertionError(f"{action} {inputs}: expected {expected!r}, observed {actual!r}")


OK = Observation("ok")
DENIED = Observation("denied")


def collaborate(perform):
    # Alice owns the data and the extension. Bob requests the operation.
    for owner, peer in (("alice", "bob"), ("bob", "alice")):
        check(perform, "open-private", Observation("ok", owner), actor=owner, owner=owner)
        check(perform, "open-private", DENIED, actor=peer, owner=owner)
    check(perform, "invite-session", OK, actor="alice", recipient="bob")
    check(perform, "read-council", DENIED, actor="bob")
    check(perform, "accept-session", OK, actor="bob")
    check(perform, "read-council", Observation("ok", ("alice", "bob")), actor="bob")
    check(perform, "open-private", DENIED, actor="bob", owner="alice")

    check(perform, "upload", Observation("ok", DIGEST), actor="alice", data=DATA)
    check(perform, "fetch", DENIED, actor="bob", digest=DIGEST)
    check(perform, "share", OK, actor="alice", recipient="bob", digest=DIGEST)
    check(perform, "issue-ticket", Observation("ok", "ticket-1"), actor="bob", digest=DIGEST)
    check(perform, "fetch", Observation("ok", DATA), actor="bob", digest=DIGEST)
    # Membership and a shared attachment do not confer execution authority.
    call = dict(actor="bob", digest=DIGEST, operation="summary")
    check(perform, "invoke", DENIED, **call)
    check(perform, "grant", OK, actor="alice", recipient="bob", operation="summary")
    check(perform, "invoke", DENIED, actor="bob", digest=DIGEST, operation="sibling")
    check(perform, "invoke", DENIED, **call, jail_available=False)
    check(perform, "invoke", Observation("ok", {"count": 3, "sum": 12, "chart": "chart-1",
                                              "input": DIGEST, "producer": "alice"}, launches=1), **call)
    check(perform, "fetch-chart", Observation("ok", CHART), actor="bob", artifact="chart-1")

    # The only paid step is an explicitly approved turn on Alice's account.
    request = dict(actor="bob", recipient="alice", request="question-1", question="Total?")
    check(perform, "consult", Observation("pending"), **request)
    check(perform, "approve", Observation("ok", inference=1, charges=("alice",)),
          actor="alice", request="question-1", budget=1)
    check(perform, "retry-consult", Observation("ok", ("question-1", "alice", "12")), **request)
    check(perform, "read-replies", Observation("ok", (("question-1", "alice", "12"),)), actor="bob")


def revoked(perform):
    # Check new disclosures, not copies already delivered to Bob.
    check(perform, "read-council", DENIED, actor="bob")
    check(perform, "fetch", DENIED, actor="bob", digest=DIGEST)
    check(perform, "reuse-ticket", DENIED, actor="bob", digest=DIGEST, ticket="ticket-1")
    check(perform, "invoke", DENIED, actor="bob", digest=DIGEST, operation="summary")
    check(perform, "consult", DENIED, actor="bob", recipient="alice", request="question-2",
          question="Total?")
    check(perform, "continue-private", Observation("ok", "alice"), actor="alice")


def shared_gateway(perform):
    check(perform, "enable-members", OK, local_admin=True)
    check(perform, "enroll-owner", Observation("ok", ("alice", "key-a", "shared")))
    check(perform, "redeem-invite", Observation("ok", ("bob", "key-b", "shared")))
    check(perform, "list-private", Observation("ok", ()), actor="bob")
    collaborate(perform)
    check(perform, "disconnect-phone", OK, actor="bob")
    check(perform, "remove-member", OK, actor="alice", member="bob")
    check(perform, "continue-private", Observation("ok", "alice"), actor="alice")
    check(perform, "resume-old-session", DENIED, actor="bob")
    revoked(perform)


def paired_gateways(perform):
    check(perform, "enroll-owners", Observation("ok", {
        "owners": (("alice", "key-a", "home-a"), ("bob", "key-b", "home-b")),
        "shared_token": False, "central_account": False,
    }))
    check(perform, "pair-phones", Observation("ok", {"verified_profiles": ("alice", "bob")}))
    check(perform, "confirm-link", Observation("pending"), actor="alice")
    check(perform, "exchange-message", DENIED, actor="bob", recipient="alice", text="too early")
    check(perform, "confirm-link", OK, actor="bob")
    collaborate(perform)
    check(perform, "disconnect-phones", OK)
    check(perform, "exchange-message", Observation("ok", ("bob", "alice", "still linked")),
          actor="bob", recipient="alice", text="still linked")
    check(perform, "partition-gateways", OK)
    check(perform, "invoke", DENIED, actor="bob", digest=DIGEST, operation="summary")
    check(perform, "continue-private", Observation("ok", "bob"), actor="bob")
    check(perform, "revoke-link", OK, actor="alice", local=True)
    check(perform, "reconnect-gateways", Observation("revoked"))
    check(perform, "reconnect-phones", OK)
    revoked(perform)
    check(perform, "continue-private", Observation("ok", "bob"), actor="bob")
