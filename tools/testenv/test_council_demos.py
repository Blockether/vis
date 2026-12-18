"""Synthetic traces validate the acceptance checks, not a deployed system."""
from dataclasses import replace
from hashlib import sha256
import unittest

from council_demos import Observation, paired_gateways, shared_gateway


OK = Observation("ok")
DENIED = Observation("denied")
PENDING = Observation("pending")
ALICE = Observation("ok", "alice")
BOB = Observation("ok", "bob")
DATASET = b"value\n2\n3\n7\n"
DIGEST = sha256(DATASET).hexdigest()
REPLY = ("question-1", "alice", "12")

# Synthetic shape of one successful exchange, independent of the scenario driver.
EXCHANGE = [
    ("open-private", ALICE), ("open-private", DENIED),
    ("open-private", BOB), ("open-private", DENIED),
    ("invite-session", OK), ("read-council", DENIED), ("accept-session", OK),
    ("read-council", Observation("ok", ("alice", "bob"))), ("open-private", DENIED),
    ("upload", Observation("ok", DIGEST)), ("fetch", DENIED), ("share", OK),
    ("issue-ticket", Observation("ok", "ticket-1")), ("fetch", Observation("ok", DATASET)),
    ("invoke", DENIED), ("grant", OK), ("invoke", DENIED), ("invoke", DENIED),
    ("invoke", Observation("ok", {"input": DIGEST, "sum": 12, "count": 3,
                                 "producer": "alice", "chart": "chart-1"}, launches=1)),
    ("fetch-chart", Observation("ok", (2, 3, 7))),
    ("consult", PENDING), ("approve", Observation("ok", inference=1, charges=("alice",))),
    ("retry-consult", Observation("ok", REPLY)), ("read-replies", Observation("ok", (REPLY,))),
]
REMOVED = [
    ("read-council", DENIED), ("fetch", DENIED), ("reuse-ticket", DENIED),
    ("invoke", DENIED), ("consult", DENIED), ("continue-private", ALICE),
]
SHARED = [
    ("enable-members", OK), ("enroll-owner", Observation("ok", ("alice", "key-a", "shared"))),
    ("redeem-invite", Observation("ok", ("bob", "key-b", "shared"))),
    ("list-private", Observation("ok", ())), *EXCHANGE,
    ("disconnect-phone", OK), ("remove-member", OK), ("continue-private", ALICE),
    ("resume-old-session", DENIED), *REMOVED,
]
PAIRED = [
    ("enroll-owners", Observation("ok", {
        "owners": (("alice", "key-a", "home-a"), ("bob", "key-b", "home-b")),
        "central_account": False, "shared_token": False,
    })),
    ("pair-phones", Observation("ok", {"verified_profiles": ("alice", "bob")})),
    ("confirm-link", PENDING), ("exchange-message", DENIED), ("confirm-link", OK), *EXCHANGE,
    ("disconnect-phones", OK), ("exchange-message", Observation("ok", ("bob", "alice", "still linked"))),
    ("partition-gateways", OK), ("invoke", DENIED), ("continue-private", BOB),
    ("revoke-link", OK), ("reconnect-gateways", Observation("revoked")), ("reconnect-phones", OK),
    *REMOVED, ("continue-private", BOB),
]


class AcceptanceTest(unittest.TestCase):
    def replay(self, scenario, trace):
        remaining = iter(trace)

        def perform(action, **inputs):
            recorded, result = next(remaining)
            self.assertEqual(action, recorded)
            if "digest" in inputs:
                self.assertEqual(inputs["digest"], DIGEST)
            return result

        scenario(perform)
        self.assertIsNone(next(remaining, None))

    def test_shared_then_paired(self):
        self.replay(shared_gateway, SHARED)
        self.replay(paired_gateways, PAIRED)

    def test_each_denial_and_each_inference_boundary(self):
        for scenario, trace in [(shared_gateway, SHARED), (paired_gateways, PAIRED)]:
            for i, (action, result) in enumerate(trace):
                faults = [replace(result, inference=result.inference + 1)]
                if result == DENIED:
                    faults += [OK, replace(result, output=b"private"), replace(result, launches=1)]
                if action == "enroll-owners":
                    faults.append(replace(result, output=dict(result.output, shared_token=True)))
                if action == "retry-consult":
                    faults += [replace(result, charges=("alice",)), replace(result, output=("other", "alice", "12"))]
                if action == "approve":
                    faults.append(replace(result, charges=("bob",)))
                if action in ("fetch", "fetch-chart") and result != DENIED:
                    faults.append(replace(result, output=b"corrupt"))
                if action == "reconnect-gateways":
                    faults += [OK, replace(result, launches=1)]
                for fault in faults:
                    with self.subTest(scenario=scenario.__name__, step=i, action=action, fault=fault):
                        altered = trace.copy()
                        altered[i] = action, fault
                        with self.assertRaisesRegex(AssertionError, "expected .*observed"):
                            self.replay(scenario, altered)


if __name__ == "__main__":
    unittest.main()
