"""Relay fault fixture, not a federation implementation. See test_gateways for setup."""
from http.client import HTTPConnection
import json
import unittest
from urllib.parse import urlsplit

from harness import ready
from test_gateways import TEXT, gateway


class Council:
    def __init__(self, client):
        self.client = client
        session = client.prompt(TEXT)
        assert session["status"] == "completed"
        self.sid = session["session_id"]

    def request(self, payload=None, *, token=None, expected=200):
        # Gateway.start validates the loopback address. Never follow redirects.
        port = urlsplit(self.client.address).port
        protocol = ready(self.client.child, self.client.token.read_text().strip(), port, timeout=5)
        conn = HTTPConnection("127.0.0.1", port, timeout=10)
        if token is None:
            token = self.client.token.read_text().strip()
        headers = {
            "Authorization": "Bearer " + token,
            "Content-Type": "application/json",
            "X-Vis-Protocol": str(protocol["protocol"]),
            "X-Vis-Min-Gateway-Protocol": str(protocol["min_gateway"]),
        }
        path = f"/v1/sessions/{self.sid}/council/"
        try:
            if payload is None:
                conn.request("GET", path + "entries", headers=headers)
            else:
                conn.request("POST", path + "wake", json.dumps(payload), headers)
            response = conn.getresponse()
            if response.status != expected:
                raise AssertionError(f"Council HTTP {response.status}, expected {expected}")
            if expected == 200:
                return json.load(response)
        finally:
            conn.close()

    def entries(self):
        page = self.request()
        if page["has_more"]:
            raise AssertionError("fixture exceeded one page")
        return [(row["entry_id"], row["content"]) for row in page["entries"]]

    def restart(self, *, rotate=False):
        self.client.close()
        if rotate:
            self.client.token.unlink()
        self.client.start()


class Relay:
    """One directed link. Rebuild retries from persisted source rows, not RAM."""
    def __init__(self, source, receiver):
        self.source = source
        self.receiver = receiver
        self.partitioned = False

    def send(self, *, lose_ack=False):
        if self.partitioned:
            return []
        receipts = []
        for entry, content in self.source.entries():
            row = self.receiver.request({"title": "Relay", "content": content,
                                         "idempotency_key": f"{self.source.sid}:{entry}"})
            if not lose_ack:
                receipts.append(row["entry_id"])
        return receipts


class DeliveryTest(unittest.TestCase):
    def test_partition_lost_ack_and_stale_token(self):
        with gateway() as a, gateway() as b:
            source, receiver = Council(a), Council(b)
            link = Relay(source, receiver)
            link.partitioned = True
            message = {"title": "Source", "content": "event one", "idempotency_key": "one"}
            first = source.request(message)["entry_id"]
            self.assertEqual(source.entries(), [(first, "event one")])
            self.assertEqual(link.send(), [])
            self.assertEqual(receiver.entries(), [])

            link.partitioned = False
            self.assertEqual(link.send(lose_ack=True), [])
            committed = receiver.entries()
            self.assertEqual([body for _, body in committed], ["event one"])
            stale = b.token.read_text().strip()
            receiver.restart(rotate=True)
            source.restart()
            self.assertEqual(receiver.entries(), committed)
            self.assertEqual(source.entries(), [(first, "event one")])
            receiver.request(message, token=stale, expected=401)
            self.assertEqual(receiver.entries(), committed)

            # A second event proves that recovery did not just reject all writes.
            second = source.request(dict(message, content="event two", idempotency_key="two"))
            self.assertNotEqual(first, second["entry_id"])
            link = Relay(source, receiver)
            receipts = link.send()
            self.assertEqual(receipts[0], committed[0][0])
            self.assertEqual(link.send(), receipts)
            receiver.request(dict(message, content="conflict", idempotency_key=f"{source.sid}:{first}"),
                             expected=409)
            receiver.restart()
            self.assertEqual(receiver.entries(), list(zip(receipts, ["event one", "event two"], strict=True)))


if __name__ == "__main__":
    unittest.main()
