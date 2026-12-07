"""Plans for public writes that the read sweeps do not exercise."""
import base64
import struct

from local_assets import TRAINING_MODEL, decision_upload_spec
from provider import HOLD, QUEUED, TEXT
from scenarios import MISSING, SDK_KIND, SID, create, events, get, plan, post, step, submit


LEASE = {"x-vis-client-id": "${lease}"}


def isolated(steps, *, provider=False):
    return plan(steps, provider=provider, gated=True) | {
        "separate_home": True, "runtime_packages": provider,
    }


def lease(name):
    return post("/v1/clients", {"kind": SDK_KIND, "name": name},
                capture={"lease": "/client_id"}, expect=200)


def projects():
    path = "/v1/projects"
    row = path + "/${project}"
    return isolated([
        create()[0],
        post(path, {"name": ""}, expect=400),
        post(path, {"name": "Golden coverage"}, capture={"project": "/id"}, expect=201),
        step("PATCH", row, data={}, expect=400),
        step("PATCH", row, data={"name": "Golden project"}, expect=200),
        step("PATCH", row + "/sessions", data={"order": []}, expect=400),
        step("PATCH", row + "/sessions", data={"order": ["${session}"]}, expect=200),
        step("DELETE", row, auth=False, expect=401),
        step("DELETE", row, expect=204),
    ], provider=True)


def groups():
    path = "/v1/session-groups"
    row = path + "/${group}"
    data = {"name": "Golden group", "root": "${workspace}"}
    assign = SID + "/group"
    return isolated([
        create()[0],
        post(path, {"name": "Golden group"}, expect=400),
        post(path, data, capture={"group": "/id"}, expect=201),
        step("PATCH", row, data={}, expect=400),
        step("PATCH", row, data={"name": "Renamed group"}, expect=200),
        step("PUT", assign, data={"group_id": MISSING}, expect=404),
        step("PUT", assign, data={"group_id": "${group}"}, expect=200),
        step("DELETE", row, query="sessions=invalid", expect=400),
        step("DELETE", row, query="sessions=detach", expect=200),
    ], provider=True)


def sdk_state():
    root = "/v1/state/golden-cover"
    calls = [("PUT", "/count", {"value": 7}), ("POST", "/actions/update", {"values": {"ready": True}}),
             ("POST", "/actions/pop", {"key": "count", "default": 0}),
             ("DELETE", "/ready", None), ("POST", "/actions/clear", {})]
    return isolated([lease("golden-cover"), *[exchange for method, suffix, data in calls for exchange in (
        step(method, "/v1/state/other-owner" + suffix, data=data, headers=LEASE, expect=403),
        step(method, root + suffix, data=data, headers=LEASE, expect=200),
    )]])


def sdk_events():
    root = "/v1/events"
    subscriptions = root + "/subscriptions"
    row = subscriptions + "/${subscription}"
    topic = "golden-cover.signal"
    event = {"topic": topic, "scope": "global", "data": {"signal": "fixture"}}
    note = {"text": "Golden notification", "level": "info", "scope": "global"}
    return isolated([
        lease("golden-cover"),
        post(subscriptions, {}, headers=LEASE, expect=400),
        post(subscriptions, {"topic": topic, "scope": "global"}, headers=LEASE,
             capture={"subscription": "/subscription_id"}, expect=201),
        post(root, {**event, "topic": "vis.reserved"}, headers=LEASE, expect=403),
        post(root, event, headers=LEASE, expect=200),
        step("DELETE", subscriptions + "/" + MISSING, headers=LEASE, expect=404),
        step("DELETE", row, headers=LEASE, expect=200),
        post("/v1/notifications", note, expect=403),
        post("/v1/notifications", note, headers=LEASE, expect=200),
    ])


def admin():
    drain = "/v1/admin/drain"
    stop = "/v1/admin/stop"
    return isolated([
        post(drain, {"timeout_ms": -1}, expect=400),
        post(drain, {"timeout_ms": 10, "grace_ms": 10}, expect=200),
        post(stop, {}, auth=False, expect=401),
        post(stop, {}, expect=200),
    ])


def web_brand():
    brand = "/v1/web/brand"
    return isolated([
        step("PUT", brand, data={"name": 42}, expect=400),
        step("PUT", brand, data={"name": "Golden Vis"}, expect=200),
        step("DELETE", brand, auth=False, expect=401),
        step("DELETE", brand, expect=204),
        get(brand, expect=200),
    ])


def sdk_secrets():
    # The handle is deliberately absent. No plaintext or keychain is used.
    root = "/v1/secrets/vis-secret%3Agolden-cover-absent"
    return isolated([
        lease("golden-cover"),
        post(root + "/reveal", {}, expect=403),
        post(root + "/reveal", {}, headers=LEASE, expect=200),
        step("DELETE", root + "/cache", expect=403),
        step("DELETE", root + "/cache", headers=LEASE, expect=200),
    ])


def session_lifecycle():
    archive = "/v1/sessions/actions/archive"
    return isolated([
        create()[0],
        step("PATCH", SID, data={"title": ""}, expect=400),
        step("PATCH", SID, data={"title": "Golden renamed"}, expect=200),
        step("PUT", SID + "/read", data={"seen_answers": "invalid"}, expect=400),
        step("PUT", SID + "/read", data={"seen_answers": 0}, expect=200),
        post(archive, {}, expect=400),
        post(archive, {"ids": ["${session}"], "dry_run": True}, expect=200),
        post(SID + "/release", None, auth=False, expect=401),
        post(SID + "/release", None, expect=204),
        step("DELETE", SID, auth=False, expect=401),
        step("DELETE", SID, expect=204),
    ], provider=True)


def session_model():
    model = SID + "/model"
    return isolated([
        create()[0],
        step("PATCH", model, data={"provider": "no-such-provider", "model": "golden-chat"}, expect=400),
        step("PATCH", model, data={}, expect=200),
    ], provider=True)


def session_run():
    run = SID + "/run"
    return isolated([
        create()[0],
        post(run, {"code": ""}, expect=400),
        post(run, {"code": "print(6 * 7)"}, expect=200),
    ], provider=True)


def session_fork():
    forks = SID + "/forks"
    return isolated([
        *create(),
        post(forks, {}, expect=409),
        submit(TEXT, "text", "cover-fork-text"),
        events("text", "turn.completed", ("turn.failed", "turn.cancelled")),
        post(forks, {"through_turn_id": "${text}"}, expect=200),
    ], provider=True)


def file_reads():
    root = SID + "/fs/actions/"
    return isolated([
        create()[0], lease("golden-cover"),
        *[exchange for action, path in [("exists", "golden.txt"), ("read", "golden.txt"),
                                       ("stat", "golden.txt"), ("list", ".")]
          for exchange in (post(root + action, {"path": path}, expect=403),
                           post(root + action, {"path": path}, headers=LEASE, expect=200))],
    ], provider=True)


def queue():
    turn = SID + "/turns/${queued}"
    missing = f"/v1/sessions/{MISSING}"
    cancel = SID + "/cancel-current"
    return isolated([
        *create(),
        *[exchange for suffix in ("/drain-queue", "/resume-queue")
          for exchange in (post(missing + suffix, None, expect=404), post(SID + suffix, None, expect=200))],
        post(missing + "/queue/send-now", None, expect=404),
        submit(HOLD, "held", "cover-held"),
        events("held", "turn.progress", match={"progress": "provider-call"}),
        submit(QUEUED, "queued", "cover-queued"),
        step("PATCH", SID + "/turns/" + MISSING, data={"request": "Updated"}, expect=404),
        step("PATCH", turn, data={"request": "Updated"}, expect=200),
        post(SID + "/queue/send-now", None, expect=200),
        step("DELETE", SID + "/turns/${held}", expect=409),
        step("DELETE", turn, expect=200),
        post(cancel, {"idempotency_key": "another-key"}, expect=409),
        post(cancel, {"idempotency_key": "cover-held"}, expect=202),
        events("held", "turn.cancelled", ("turn.failed", "turn.completed")),
    ], provider=True)


def bash_input():
    root = SID + "/bash"
    row = root + "/${bash}"
    command = {"command": "read -r line; sleep 20", "is_jailed": True, "stdin": "tty"}
    return isolated([
        create()[0], lease("golden-cover"),
        post(root, command, expect=403),
        post(root, command, headers=LEASE, capture={"bash": "/id"}, expect=200),
        post(root + "/" + MISSING + "/input", {"text": "hello"}, headers=LEASE, expect=404),
        post(row + "/input", {"text": "hello\n"}, headers=LEASE, expect=200),
        post(root + "/" + MISSING + "/stop", {}, headers=LEASE, expect=404),
        post(row + "/stop", {}, headers=LEASE, expect=200),
    ], provider=True)


def web_launch():
    start = "/v1/web/launches"
    redeem = start + "/redeem"
    claim = {"code": "${web_launch_code}"}
    return isolated([
        post(start, None, auth=False, expect=401),
        post(start, None, capture={"web_launch_code": "/code"}, expect=200),
        post(redeem, claim, auth=False, expect=200),
        post(redeem, claim, auth=False, expect=404),
    ])


def app_rows():
    root = "/v1/apps"
    row = root + "/${app}"
    view = {"title": "Golden app", "nodes": [{"id": "status", "type": "status", "text": "Ready", "tone": "idle"}]}
    patch = {"ops": [{"op": "set", "node_id": "status", "text": "Updated"}]}
    watch = {"after": 0, "after_seq": 0}
    validated = {"request_id": MISSING, "errors": {}}
    calls = [("PATCH", row, patch), ("POST", row + "/validated", validated),
             ("DELETE", row + "/watch/${watch}", None), ("POST", row + "/close", {}), ("DELETE", row, None)]
    return isolated([
        lease("golden-cover"),
        post(root, view, headers=LEASE, capture={"app": "/view_id"}, expect=201),
        post(row + "/watch", watch, expect=403),
        post(row + "/watch", watch, headers=LEASE, capture={"watch": "/watch_id"}, expect=200),
        *[exchange for method, path, body in calls for exchange in (
            step(method, path, data=body, expect=403),
            step(method, path, data=body, headers=LEASE, expect=200),
        )],
    ])


def live_views():
    root = SID + "/views/live"
    row = root + "/${view}"
    view = {"title": "Golden live view", "placement": "attachment", "nodes": [
        {"id": "note", "type": "plaintext", "name": "note", "label": "Note", "is_required": False},
        {"id": "send", "type": "button", "label": "Send", "action": "submit", "is_disabled": False},
        {"id": "general", "type": "thread", "messages": []},
    ]}
    reply = {"node_id": "general", "body": "Golden reply"}
    submission = {"submission_id": "${submission}", "status": "delivered"}
    validated = {"request_id": MISSING, "errors": {}}
    watch = {"after": 0, "after_seq": 0}
    cases = [("DELETE", row + "/watch/${watch}", None), ("POST", row + "/reply", reply),
             ("POST", row + "/submission", submission), ("POST", row + "/validated", validated),
             ("POST", row + "/archive", None), ("DELETE", row, None)]
    return isolated([
        create()[0], lease("golden-cover"),
        post(root, view, headers=LEASE, capture={"view": "/view_id"}, expect=200),
        post(row + "/watch", watch, headers=LEASE, capture={"watch": "/watch_id"}, expect=200),
        post(SID + "/views/${view}/actions", {"action": "submit", "node_id": "send", "values": {"note": "Ready"},
                                                "idempotency_key": "cover-send"},
             capture={"submission": "/submission/id"}, expect=200),
        *[exchange for method, path, body in cases for exchange in (
            step(method, path, data=body, expect=403),
            step(method, path, data=body, headers=LEASE, expect=200),
        )],
    ], provider=True)


def session_apps():
    root = SID + "/apps"
    request = {"owner": "golden-cover", "envelope": {"op": "open", "view": {
        "title": "Golden session app", "placement": "attachment", "key": "cover",
        "nodes": [{"id": "go", "type": "button", "label": "Go"}],
    }}}
    return isolated([
        create()[0], post(root, {}, expect=400), post(root, request, expect=200),
    ], provider=True)


def audio_bytes(path, query, content, status, *, capture=None):
    request = post(path, None, query=query, headers={"content-type": "audio/wav"},
                   capture=capture, expect=status)
    request["request"]["body_base64"] = base64.b64encode(content).decode("ascii")
    return request


def silence_wav(rate):
    """One second of silent mono PCM with 16-bit samples."""
    data = bytes(rate * 2)
    return struct.pack("<4sI4s4sIHHIIHH4sI", b"RIFF", 36 + len(data), b"WAVE", b"fmt ", 16,
                       1, 1, rate, rate * 2, 2, 16, b"data", len(data)) + data


def speech_voices():
    root = "/v1/speech/voices"
    query = "engine=pocket-tts-local&name=Golden%20Clip&lang=en&text=Golden%20fixture"
    # Import does not run a model.
    wav = silence_wav(8000)
    row = root + "/${voice}"
    engine = "engine=pocket-tts-local"
    return isolated([
        audio_bytes(root, "engine=no-such-engine", b"bad", 400),
        audio_bytes(root, query, wav, 201, capture={"voice": "/voice/id"}),
        step("PATCH", row, query=engine, data={}, expect=400),
        step("PATCH", row, query=engine, data={"name": "Golden Edited"}, expect=200),
        step("DELETE", root + "/missing-clip", query=engine, expect=404),
        step("DELETE", row, query=engine, expect=200),
    ])


def media_jobs():
    root = f"/v1/sessions/{MISSING}"
    return isolated([
        create()[0],
        *[exchange for kind in ("speech", "voice") for exchange in (
            step("DELETE", f"/v1/{kind}/jobs/{MISSING}", auth=False, expect=401),
            step("DELETE", f"/v1/{kind}/jobs/{MISSING}", expect=200),
            step("DELETE", f"{root}/{kind}/jobs/{MISSING}", expect=404),
            step("DELETE", f"{SID}/{kind}/jobs/{MISSING}", expect=200),
        )],
    ], provider=True)


def media_refusals():
    root = f"/v1/sessions/{MISSING}"
    return isolated([
        *[post(path, {}, query="engine=no-such-engine", expect=400)
          for path in ("/v1/speech", "/v1/speech/model", "/v1/voice", "/v1/voice/model")],
        *[post(root + suffix, {}, expect=404) for suffix in ("/speech", "/voice", "/voice/live")],
        step("DELETE", root + "/voice/live/" + MISSING, expect=404),
    ])


def media_models():
    steps = [post(path, None, query=query, expect=200) for path, query in (
        ("/v1/speech/model", "engine=piper-local&voice_id=kristin"),
        ("/v1/voice/model", "engine=parakeet-local"),
    )]
    for exchange in steps:
        exchange["expect"]["/body/json/status"] = "ready"
    return isolated(steps) | {"model_assets": "batch"}


def media_local():
    text = "The local voice has a clear sound. " * 9
    wav = silence_wav(16000)
    return isolated([
        create()[0],
        *[exchange for prefix in ("/v1", SID) for exchange in (
            post(prefix + "/speech", {"text": text, "voice": "kristin"},
                 query="engine=piper-local", expect=202),
            audio_bytes(prefix + "/voice", "engine=parakeet-local", wav, 202),
        )],
    ], provider=True) | {"model_assets": "batch"}


def voice_live():
    uri = SID + "/voice/live"
    return isolated([
        create()[0],
        post(uri, {"schema": 1, "client_id": "${idempotency}", "language": "en",
                   "privacy": "local_speech", "muted": False},
             headers={"origin": "http://127.0.0.1"},
             capture={"voice": "/voice_session_id", "voice_media_ticket": "/ticket"}, expect=201),
        step("DELETE", uri + "/${voice}", expect=200),
    ], provider=True) | {"model_assets": "live"}


def decision_local():
    return isolated([
        post("/v1/systemone", {
            "model": "laya-typed-decisions", "precision": "int8", "state": "A clear blue sky.",
            "questions": {"weather": {"type": "choice", "instructions": "Describe the weather.",
                                      "criteria": ["sunny", "rainy"]}},
        }, expect=200),
    ]) | {"model_assets": "decisions"}


def decision_register():
    archive = decision_upload_spec()
    upload = post("/v1/decisions/models", None,
                  headers={"content-type": "application/zip", "x-content-sha256": archive["sha256"]},
                  capture={"model": "/model_ref"}, expect=201)
    upload["request"]["body_asset"] = "decision-archive"
    return isolated([
        upload,
        step("PUT", "/v1/decisions/aliases/golden", data={"model_ref": "${model}"}, expect=200),
    ]) | {"model_assets": "decision-register"}


def decision_training():
    jobs = "/v1/decisions/training/jobs"
    return isolated([
        post(jobs, {"model_id": TRAINING_MODEL, "train_data": "train.jsonl", "eval_data": "eval.jsonl",
                    "training_config": "config.json", "validation_policy": "policy.json"},
             capture={"job": "/job_id"}, expect=202),
        step("DELETE", jobs + "/${job}", expect=202),
    ]) | {"model_assets": "decision-training"}


def provider_management():
    root = "/v1/providers"
    row = root + "/ollama"
    return isolated([
        post(root, {"id": "no-such-preset"}, expect=404),
        post(root, {"id": "ollama", "base_url": "${loopback_provider_url}"}, expect=200),
        step("PATCH", "/v1/router", data={"role": "invalid"}, expect=400),
        step("PATCH", "/v1/router", data={"role": "fallback"}, expect=200),
        step("DELETE", row, auth=False, expect=401),
        step("DELETE", row, expect=200),
    ], provider=True) | {"runtime_packages": False}


def provider_credits():
    return isolated([post("/v1/providers/no-such-provider/reset-credits/consume",
                          {"account_id": "fixture", "idempotency_key": "cover-credit"}, expect=404)])


def settings():
    root = "/v1/settings"
    batch = {"scope": "global", "revision": "${revision}",
             "changes": [{"id": "audio_transcribe_attachments", "action": "value", "value": False}]}
    preview = root + "/sound_presets/preview"
    return isolated([
        post(root, {"id": "machine_name", "action": "value", "value": "Golden machine"}, expect=200),
        post(root, {"id": "no_such_setting", "action": "toggle"}, expect=404),
        get(root, capture={"revision": "/revision"}, expect=200),
        step("PATCH", root, data={}, expect=400),
        step("PATCH", root, data=batch, expect=200),
        post(preview, {}, expect=400),
        post(preview, {"slot": "finish", "value": ""}, expect=200),
    ])


def session_import():
    root = "/v1/sessions/actions/import"
    document = {"schema_version": "ATIF-v1.8", "agent": {"name": "fixture"}, "steps": [
        {"step_id": 1, "source": "user", "message": "Check the receipt", "timestamp": "2026-01-01T00:00:00Z"},
        {"step_id": 2, "source": "agent", "message": "Checked", "timestamp": "2026-01-01T00:00:01Z"},
    ]}
    return isolated([
        post(root, {"schema_version": "ATIF-v1.8", "steps": []}, expect=400),
        post(root, document, query="root=${workspace}&key=cover-atif", expect=201),
    ], provider=True)


def shell_tasks():
    shell = SID + "/bash"
    tasks = SID + "/tasks"
    root = SID + "/resources/stop"
    idle = {"command": "sleep 2; printf '%s' cover-task", "is_jailed": True}
    bg = {"command": "sleep 30", "is_jailed": True, "id": "cover-background"}
    return isolated([
        create()[0], lease("golden-cover"),
        post(shell, idle, headers=LEASE, capture={"task": "/id"}, expect=200),
        get(shell + "/${task}", query="wait_ms=3000", headers=LEASE, expect=200),
        post(tasks + "/" + MISSING + "/acknowledge", {}, expect=404),
        post(tasks + "/${task}/acknowledge", {}, expect=200),
        post(shell, {**bg, "id": "cancel-task"}, headers=LEASE, capture={"cancel": "/id"}, expect=200),
        post(tasks + "/" + MISSING + "/cancel", {}, expect=404),
        post(tasks + "/${cancel}/cancel", {}, expect=200),
        post(shell, bg, headers=LEASE, expect=200),
        post(root, {}, query="rid=cover-background", auth=False, expect=401),
        post(root, {}, query="rid=cover-background", expect=200),
    ], provider=True)


def decision_refusals():
    return isolated([
        post("/v1/decisions/models", {}, expect=400),
        step("PUT", "/v1/decisions/aliases/golden", data={}, expect=400),
        post("/v1/decisions/training/jobs", {}, expect=400),
        step("DELETE", "/v1/decisions/training/jobs/" + MISSING, expect=404),
        post("/v1/systemone", {"model": "no-such-model", "state": "fixture", "questions": {}}, expect=404),
    ])


def plans():
    return {f"cover-{fn.__name__.replace('_', '-')}": fn() for fn in (
        admin, app_rows, bash_input, decision_local, decision_refusals, decision_register, decision_training,
        file_reads, groups, live_views,
        media_jobs, media_local, media_models, media_refusals,
        projects, provider_credits, provider_management, queue, sdk_events, sdk_secrets,
        sdk_state, session_apps, session_fork, session_import, settings, shell_tasks,
        session_lifecycle, session_model, session_run, speech_voices, voice_live, web_brand, web_launch,
    )}
