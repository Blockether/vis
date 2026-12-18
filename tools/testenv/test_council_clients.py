"""Two CLI turns on a loopback turn-fixture gateway. No external provider."""
from concurrent.futures import ThreadPoolExecutor
from contextlib import contextmanager
from queue import Queue
import unittest

from provider import council_call, council_result
from test_gateways import TEXT, gateway


class Turn:
    """Drive a live CLI turn one tool at a time through the scripted provider."""
    def __init__(self, marker):
        self.marker = marker
        self.actions = Queue()
        self.results = Queue()
        self.step = 0
        self.extra_pings = []

    def respond(self, messages):
        ident = f"{self.marker}-{self.step}"
        results = {m["tool_call_id"]: m["content"] for m in messages if m["role"] == "tool"}
        users = [m["content"] for m in messages if m["role"] == "user"]
        current = users[users.index(self.marker) + 1:]
        # Watches consume both pings. A second delivery in model input is a duplicate.
        self.extra_pings.extend(text for text in current if text.startswith("Council ping"))
        # The fixture renders failed calls as user feedback rather than tool results.
        error = next((text for text in reversed(current) if "ApiError {" in text), None)
        self.results.put(results.get(ident, error) if self.step else None)
        action = self.actions.get(timeout=15)
        if action is None:
            return {"content": "Completed plan."}, "stop"
        self.step += 1
        return council_call(f"{self.marker}-{self.step}", *action)

    def request(self, name, **args):
        self.actions.put((name, args))
        return self.results.get(timeout=12)

    def call(self, name, **args):
        return council_result(self.request(name, **args))


class ClientsTest(unittest.TestCase):
    @contextmanager
    def connect(self, client, session):
        turn = Turn(f"client-{len(self.turns)}")
        self.turns.append(turn)
        with ThreadPoolExecutor(max_workers=1) as pool:
            pending = pool.submit(client.prompt, turn.marker, session=session)
            try:
                self.assertIsNone(turn.results.get(timeout=12))
                yield turn
            finally:
                turn.actions.put(None)
                result = pending.result(timeout=20)
                self.assertEqual(result["status"], "completed")
                self.assertEqual(result["session_id"], session)
                self.assertEqual(turn.extra_pings, [])

    def chat(self, body):
        messages = body["messages"]
        users = [str(m["content"]) for m in messages if m["role"] == "user"]
        for turn in reversed(self.turns):
            if turn.marker in users:
                return turn.respond(messages)
        return None

    def exchange(self, sender, reader, a, b):
        members = sender.call("council.members")
        self.assertEqual({m["session_id"] for m in members}, {a, b})
        watch = reader.call("council.changed")
        self.assertNotIn("value", watch)
        sent = sender.call("council.publish", content="Ready?", ping=[b], reply_required=True)
        self.assertEqual(sent["ping"], [b])
        wake = reader.call("task.wait", task_id=watch["id"])
        self.assertEqual(wake["state"], "done")
        self.assertEqual([(p["entry_id"], p["author_session_id"]) for p in wake["value"]["pings"]],
                         [(sent["entry_id"], a)])
        # Save a live page cursor before the reply exists.
        page = sender.call("council.read", after=sent["entry_id"])
        self.assertEqual(page["entries"], [])
        cursor = page["after"]
        reply_watch = sender.call("council.changed")
        self.assertNotIn("value", reply_watch)
        answer = reader.call("council.publish", content="Ready.", reply_to=sent["entry_id"])
        self.assertEqual(answer["ping"], [a])
        self.assertEqual(answer["reply_to"], sent["entry_id"])
        self.assertEqual(answer["thread_id"], sent["thread_id"])
        reply = sender.call("task.wait", task_id=reply_watch["id"])
        self.assertEqual(reply["state"], "done")
        self.assertEqual([(p["entry_id"], p["author_session_id"]) for p in reply["value"]["pings"]],
                         [(answer["entry_id"], b)])
        return sent, answer, cursor

    def test_live_council(self):
        self.turns = []
        with gateway(chat=self.chat) as client:
            a = client.prompt(TEXT)["session_id"]
            b = client.prompt(TEXT)["session_id"]
            other = client.project.parent / "other"
            other.mkdir()
            outsider = client.prompt(TEXT, cwd=other)["session_id"]
            with self.connect(client, a) as sender, self.connect(client, b) as reader:
                denied = sender.request("council.publish", content="Wrong group", ping=[outsider])
                self.assertIn('status: 409, kind: "invalid-recipient"', denied)
                sent, answer, cursor = self.exchange(sender, reader, a, b)
                pending = sender.call("council.publish", content="Before restart")
            with self.connect(client, outsider) as stranger:
                denied = stranger.request("council.read", group_id=sent["group_id"])
                self.assertIn('status: 404, kind: "group-not-found"', denied)
                self.assertEqual(stranger.call("council.read")["entries"], [])
            client.close()
            client.start()
            with self.connect(client, a) as sender, self.connect(client, b) as reader:
                for peer in (sender, reader):
                    page = peer.call("council.read", after=cursor, limit=1)
                    self.assertTrue(page["has_more"])
                    self.assertEqual([e["entry_id"] for e in page["entries"]], [answer["entry_id"]])
                    self.assertEqual(page["entries"][0]["reply_to"], sent["entry_id"])
                    tail = peer.call("council.read", after=page["after"])
                    self.assertFalse(tail["has_more"])
                    self.assertEqual([e["entry_id"] for e in tail["entries"]], [pending["entry_id"]])
                again, reply, _ = self.exchange(sender, reader, a, b)
                expected = [sent, answer, pending, again, reply]
                self.assertEqual(len({entry["entry_id"] for entry in expected}), 5)
                for peer in (sender, reader):
                    entries = peer.call("council.read")["entries"]
                    self.assertEqual([e["entry_id"] for e in entries], [e["entry_id"] for e in expected])
                    self.assertEqual([e["reply_to"] for e in entries if e.get("reply_to")],
                                     [sent["entry_id"], again["entry_id"]])


if __name__ == "__main__":
    unittest.main()
