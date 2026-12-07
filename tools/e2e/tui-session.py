"""Run a scripted session in the installed TUI without changing the client."""

import argparse
import io
import json
import os
from pathlib import Path
import re
from shlex import quote
import runpy
import sys
import tempfile
from types import SimpleNamespace
import time
import wave

MANAGED = runpy.run_path(str(Path(__file__).with_name("tui-managed.py")))
Case = MANAGED["Case"]
TEXT, TOOL, HOLD = (MANAGED[key] for key in ("TEXT", "TOOL", "HOLD"))
GREETING = "Hello from the scripted provider."
GREETING_PAINT = "Hello from the"
ATTACH = "Make the session attachment."
FOLD = "Fold the first settled turn."
GIST = "The fixture first replied with a greeting."
AFTER_FOLD = "Check the saved fold."
GOAL = "Check one blue card."
FILE = "tui-parity.txt"
VIEW = "Open the guest input view."
VIEW_TITLE = "Runtime proof name"
VIEW_SOURCE = json.loads(Path(__file__).with_name("runtime-package-proof.json").read_text())["input"]
CSI = re.compile(rb"\x1b\[[0-?]*[ -/]*[@-~]")


def screen(terminal, phrase):
    """Find text in real terminal output even when cursor moves split the painter's writes."""
    deadline = time.monotonic() + 60
    while time.monotonic() < deadline:
        terminal.drain()
        for replacement in (b"", b" "):
            if phrase.encode() in b" ".join(CSI.sub(replacement, terminal.log).split()):
                return
        time.sleep(0.06)
    raise AssertionError(f"TUI did not paint {phrase!r}.")


def chat(body):
    messages = body["messages"]
    user = next((json.dumps(row["content"]) for row in reversed(messages) if row["role"] == "user"), "")
    if GOAL in user:
        return {"content": "One card checked."}, "stop"
    if AFTER_FOLD in user:
        folded_input = json.dumps(messages, ensure_ascii=False)
        has_gist = f"# ⋯ folded t1/* · {GIST}" in folded_input
        same_history = GREETING in folded_input
        return {"content": "Saved fold checked." if has_gist and not same_history else "Saved fold missing."}, "stop"
    if ATTACH in user:
        code, proof = f"attach(b'parity attachment', filename={FILE!r})", "Attached the parity file."
    elif VIEW in user:
        code = VIEW_SOURCE
        proof = "Answered the guest view." if "Answer: Robin" in json.dumps(messages[-1]) else "Guest view answer missing."
    elif FOLD in user:
        code, proof = f"print(fold_session('t1', {GIST!r}))", "Folded the first turn."
        if messages[-1]["role"] == "tool":
            folded_input = json.dumps(messages, ensure_ascii=False)
            if f"# ⋯ folded t1/* · {GIST}" not in folded_input or GREETING in folded_input:
                proof = "Live fold missing."
    else:
        return None
    if messages[-1]["role"] == "tool":
        return {"content": proof}, "stop"
    return {"tool_calls": [{"index": 0, "id": "tui-proof", "type": "function", "function": {
        "name": "py3", "arguments": json.dumps({"code": code}),
    }}]}, "tool_calls"


def attachment_opener(case):
    """Record the file passed to the host opener without starting a viewer."""
    receipt = case.path / "opened-artifact"
    for name in ("open", "xdg-open"):
        command = case.path / "bin" / name
        command.write_text(f'#!/bin/sh\n[ "$#" -eq 1 ] || exit 1\n/bin/cat "$1" > {quote(str(receipt))}\n')
        command.chmod(0o755)
    case.env["PATH"] = f"{case.path / 'bin'}:{case.env['PATH']}"
    return receipt


def check_voice(case, args):
    """Use the local ASR engine and the unchanged TUI with a WAV recorder."""
    voice = runpy.run_path(str(Path(__file__).with_name("voice.py")))
    host = SimpleNamespace(home=case.state, url=f"http://127.0.0.1:{case.port}", env=case.env)
    wav = (args.asr_models / "voice-samples/kristin.wav").read_bytes()
    voice["check_tui"](host, case.path / "work", wav, "at an ordinary pace", args.tui)


def check_micro_voice(case, args):
    """The unchanged client must stop preparation and show the failure."""
    voice = runpy.run_path(str(Path(__file__).with_name("voice.py")))
    host = SimpleNamespace(home=case.state, url=f"http://127.0.0.1:{case.port}", env=case.env)
    audio = io.BytesIO()
    with wave.open(audio, "wb") as wav:
        wav.setparams((1, 2, 16000, 0, "NONE", "not compressed"))
        wav.writeframes(bytes(32000))
    with case.tui() as terminal:
        case.await_value(terminal, "/readyz", lambda row: row.get("pid"))
        features = case.gateway.send("/v1/capabilities")["features"]
        assert features["voice"]["enabled"] is False and features["speech"]["is_enabled"] is False
        assert features["voice"]["model"]["reason"] == "not-in-this-edition"
        voice["check_tui"](host, case.path / "work", audio.getvalue(),
                           "Speech is not in this edition of Vis.", args.tui, unavailable=True)
    case.stop()


def exercise(case, *, create_through_tui, expect_fold_gap, receipt, args):
    with case.tui() as terminal:
        health = case.await_value(terminal, "/readyz", lambda row: row.get("pid"))
        assert case.registry() == health["pid"]
        case.await_value(terminal, "/v1/admin/status", lambda row: row["client_leases"] > 0)
        case.gateway.send("/v1/clients", {"name": "tui-parity-keepalive", "pid": os.getpid()})
        if create_through_tui:
            assert case.gateway.send("/v1/sessions")["sessions"] == []
            terminal.prompt(TEXT)
            try:
                # The painter can leave unchanged letters in place between cursor moves.
                screen(terminal, GREETING_PAINT)
            except AssertionError:
                for row in case.gateway.send("/v1/sessions?channel=tui")["sessions"]:
                    turns = case.gateway.send(f"/v1/sessions/{row['id']}/turns")["turns"]
                    for turn in turns:
                        print(f"First turn in the gateway: {turn['status']}", flush=True)
                raise
            rows = case.gateway.send("/v1/sessions?channel=tui")["sessions"]
            assert len(rows) == 1, [row.get("status") for row in rows]
            sid = rows[0]["id"]
            print("TUI screen: created a new session and showed its text reply", flush=True)
        else:
            sid = case.gateway.send("/v1/sessions", {
                "root": str(case.path / "work"), "channel": "tui",
                "provider": "golden", "model": MANAGED["MODEL"],
            }, timeout=60)["id"]
    session = f"/v1/sessions/{sid}"
    turns = session + "/turns"
    with case.tui("--session-id", sid) as terminal:
        def turn(prompt, status, *, send=True):
            if send:
                terminal.prompt(prompt)
            def find(rows):
                return next((row for row in rows["turns"] if row["request"] == prompt and row["status"] == status), None)
            row = find(case.await_value(terminal, turns, find))
            return f"{turns}/{row['turn_id']}"

        text_turn = turn(TEXT, "completed", send=not create_through_tui)
        screen(terminal, GREETING_PAINT)
        blocks = case.gateway.send(text_turn)["content"]
        assert GREETING in json.dumps(blocks), blocks
        print("TUI screen: scripted text reply", flush=True)
        tool = turn(TOOL, "completed")
        screen(terminal, "The result is 42")
        form, = case.gateway.send(tool + "/trace")["iterations"][0]["forms"]
        assert form["stdout"].strip() == "42", form
        print("TUI screen: tool reply and trace", flush=True)
        held = turn(HOLD, "streaming")
        terminal.send(b"\x1b")
        case.await_value(terminal, held, lambda row: row["status"] == "cancelled")
        transcript = case.gateway.send(session + "/transcript")["turns"]
        cancelled, = (row for row in transcript if row["turn_id"] == held.rsplit("/", 1)[-1])
        assert cancelled["meta_summary"].split("  ·  ")[0] == "golden/golden-chat", cancelled
        print("TUI Escape: held turn cancelled; transcript kept its model", flush=True)
        terminal.prompt(f"/goal --budget 1 {GOAL}")
        case.await_value(terminal, session, lambda row: (row.get("goal") or {}).get("status") == "budget_limited")
        terminal.prompt("/goal --clear")
        case.await_value(terminal, session, lambda row: (row.get("goal") or {}).get("status") == "cleared")
        print("TUI composer: /goal budget and clear persisted", flush=True)
        attach = turn(ATTACH, "completed")
        iteration = case.gateway.send(attach + "/trace")["iterations"][0]
        artifact, = case.gateway.send(session + "/artifacts")["artifacts"]
        assert artifact["filename"] == FILE and artifact["turn_id"] == attach.rsplit("/", 1)[-1], artifact
        assert FILE in json.dumps(iteration["forms"]), iteration
        screen(terminal, "Attached the parity file")
        print("TUI screen: attachment reply; gateway trace and artifact agree", flush=True)
        terminal.log = b""
        terminal.send(b"\x18ai")
        screen(terminal, "Attachments")
        screen(terminal, FILE)
        terminal.send(b"o")

        def opened():
            terminal.drain()
            return receipt.is_file()

        MANAGED["until"]("TUI sends the attachment to the opener", opened)
        assert receipt.read_bytes() == b"parity attachment"
        print("TUI attachment inspector: opened the exact guest bytes", flush=True)
        if not expect_fold_gap:
            terminal.prompt(VIEW)
            inputs = session + "/views/input"
            def pending_view():
                terminal.drain()
                rows = case.gateway.send(inputs)["requests"]
                if rows:
                    return rows
                for row in case.gateway.send(turns)["turns"]:
                    if row["request"] == VIEW and row["status"] != "streaming":
                        trace = case.gateway.send(f"{turns}/{row['turn_id']}/trace")
                        raise AssertionError(f"Guest completed without opening a View: {trace['iterations']!r}")
                return None

            pending, = MANAGED["until"]("guest input View", pending_view)
            assert pending["title"] == VIEW_TITLE, pending
            screen(terminal, VIEW_TITLE)
            terminal.send(b"Robin\t\r")
            view = turn(VIEW, "completed", send=False)
            assert "Answered the guest view." in json.dumps(case.gateway.send(view)["content"])
            assert case.gateway.send(inputs) == {"requests": []}
            print("TUI guest View: submitted the answer and closed the request", flush=True)
        fold = turn(FOLD, "completed")
        trace = case.gateway.send(fold + "/trace")
        form, = trace["iterations"][0]["forms"]
        # A reported error does not prove a fold. A fold must change the next model input.
        fold_output = json.dumps(form)
        has_error = "NameError" in fold_output or "not defined" in fold_output
        print("TUI composer: fold failed in the guest" if has_error else "TUI composer: fold call returned", flush=True)
        if not expect_fold_gap:
            assert not has_error and f"folded t1 → {GIST}" in form["stdout"], form
            assert "Folded the first turn." in json.dumps(case.gateway.send(fold)["content"])
            assert GREETING in json.dumps(case.gateway.send(text_turn)["content"])
    if not expect_fold_gap:
        # Reconnect for a new turn: the saved fold must still change provider input.
        with case.tui("--session-id", sid) as terminal:
            terminal.prompt(AFTER_FOLD)
            complete = case.await_value(terminal, turns, lambda rows: any(
                row["request"] == AFTER_FOLD and row["status"] == "completed" for row in rows["turns"]
            ))
            row = next(row for row in complete["turns"] if row["request"] == AFTER_FOLD)
            assert "Saved fold checked." in json.dumps(case.gateway.send(f"{turns}/{row['turn_id']}")["content"])
        print("TUI: the provider received the fold gist in both turns; saved history stayed intact", flush=True)
    MANAGED["check_input"](case, sid, health["pid"])
    if args.asr_models:
        check_voice(case, args)
    case.stop()
    if expect_fold_gap:
        assert has_error, "This worker can now fold; add a provider-history assertion."
    else:
        assert not has_error, "The selected worker did not expose a fold operation."


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    MANAGED["add_client_args"](parser)
    parser.add_argument("--expect-fold-gap", action="store_true", help="Expect no guest fold operation in this release.")
    parser.add_argument("--api-session", action="store_true", help="Create the session over HTTP to isolate startup.")
    parser.add_argument("--asr-models", type=Path, help="Use staged local ASR models with the full binary on macOS.")
    parser.add_argument("--micro-voice-only", action="store_true", help="Check the edition refusal on macOS.")
    args = parser.parse_args()
    MANAGED["check_client_args"](parser, args)
    if args.micro_voice_only or args.asr_models:
        if sys.platform != "darwin":
            parser.error("The ASR fixture needs the macOS microphone guard.")
        if args.asr_models:
            args.asr_models = args.asr_models.resolve(strict=True)
    with tempfile.TemporaryDirectory(prefix="vg-tui-parity-", dir="/tmp") as work, MANAGED["provider"](chat=chat) as port:
        assert port != 7890
        case = Case(args, port, Path(work).resolve())
        config = case.state / "config.yml"
        config.write_text(f"default_provider: golden\ndefault_model: {MANAGED['MODEL']}\n" + config.read_text())
        try:
            if args.micro_voice_only:
                check_micro_voice(case, args)
                return
            receipt = attachment_opener(case)
            if args.asr_models:
                case.env["VIS_SPEECH_MODELS_DIR"] = str(args.asr_models)
            exercise(case, create_through_tui=not args.api_session, expect_fold_gap=args.expect_fold_gap,
                     receipt=receipt, args=args)
        finally:
            case.cleanup()


if __name__ == "__main__":
    main()
