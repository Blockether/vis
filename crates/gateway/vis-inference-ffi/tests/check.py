"""Check the same contract on Swift and ART without loading models on the host."""
import json
import sys

events = {}
progress = []
cancel_progress = []
live = []
for line in sys.stdin:
    if not line.strip():
        continue
    name, payload = line.strip().split(" ", 1)
    if name == "memory":
        print(payload)
    elif name == "cancel_progress":
        cancel_progress.append(int(payload))
    elif name == "progress":
        progress.append(int(payload))
    elif name == "live":
        live.append(json.loads(payload))
    else:
        event = events[name] = json.loads(payload)
        print(name, event.get("text", event))

assert events["missing"]["code"] == "models_missing"
assert events["corrupt"]["code"] == "model_corrupt"
assert events["status"]["asr_model_installed"] and events["status"]["vad_model_installed"]
assert events["open"]["event"] == "ready"
assert events["pcm16"] == events["pl"] == events["pcm"]
assert events["cancel"]["code"] == "cancelled"
assert cancel_progress == progress[:len(cancel_progress)]
assert 20 < cancel_progress[-1] < 99 and max(cancel_progress[:-1]) <= 20
assert events["silence"] == {"event": "result", "text": "", "words": [], "segments": []}
assert progress == sorted(progress) and progress[0] == 0 and progress[-1] == 100
assert any(20 < value < 100 for value in progress)
assert events["live_start"]["event"] == "ready"
assert events["live_busy"]["code"] == "busy"
assert events["live_closed"]["code"] == "invalid_arguments"
assert all(update["event"] == "dictation" for update in live)
previews = [update["preview"] for update in live if update["preview"]]
print("live", len(live), "updates,", len(set(previews)), "previews, last:", previews[-1])
assert len(set(previews)) > 5
assert any(update["speaking"] for update in live) and not live[-1]["speaking"]
assert live[-1]["ended"] and not live[0]["ended"]
assert live[-1]["text"] == events["live_result"]["text"]
for name in ("live_result", "pl", "auto", "tak", "long"):
    result = events[name]
    text = result["text"].lower()
    assert result["event"] == "result"
    if name == "tak":
        assert text.strip(".!?") == "tak"
    else:
        assert "dzień dobry" in text and "pogoda" in text
    assert " ".join(w["text"] for w in result["words"]) == result["text"]
    assert any("confidence" in w for w in result["words"])
    for items in (result["segments"], result["words"]):
        previous = 0
        for item in items:
            assert previous <= item["start_ms"] <= item["end_ms"]
            assert item["input_index"] == 0
            previous = item["start_ms"]
            if "confidence" in item:
                assert 0 <= item["confidence"] <= 1
        if name == "long":
            assert items[-1]["end_ms"] > 25000
print("Passed", progress)
