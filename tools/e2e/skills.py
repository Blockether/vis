"""Check skills end to end: the prompt listing, `/skill:<name>`, the switches,
nested projects and package skills, with a real gateway and a scripted model."""

import argparse
import json
from pathlib import Path
import runpy
import subprocess
import statistics
import tempfile
import time
import urllib.request

LIVE = runpy.run_path(str(Path(__file__).with_name("live-providers.py")))

EXTENSION = "from blockether import vis\n\next = vis.Extension()\n"


def skill(name, description, body="Follow the steps."):
    return f"---\nname: {name}\ndescription: {description}\n---\n# {name}\n\n{body}\n"


def write(path, text):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text)


def project(session_root):
    """A Git root with its own skill and a nested project with a skill."""
    subprocess.run(["git", "init", "-q"], cwd=session_root, check=True)
    write(session_root / ".gitignore", "build/\napps/new/.agents/\n")
    write(session_root / ".agents/skills/root-review/SKILL.md",
          skill("root-review", "Use to review a change at the root."))
    write(session_root / "apps/web/package.json", "{}\n")
    write(session_root / "apps/web/.claude/skills/web-check/SKILL.md",
          skill("web-check", "Use to check the web app."))
    write(session_root / "apps/web/.claude/skills/web-check/scripts/check.sh", "true\n")
    # Git ignores this tree, so it is not a nested project.
    write(session_root / "build/gen/.agents/skills/generated/SKILL.md",
          skill("generated", "Must not show."))


def package(root, runtime):
    """An extension package that declares one skill."""
    package = root / "package"
    write(package / "extension.py", EXTENSION)
    write(package / "skills/browse/SKILL.md", skill("browse", "Use to browse a page."))
    write(package / "vis-extension.json", json.dumps({
        "name": "fixture-skills", "version": "1.0.0", "description": "Ship one skill.",
        "contract_version": 2, "implementations": {runtime: "extension.py"},
        "category": "tools", "alias": "fixtureskills", "tools": [],
        "skills": ["skills/browse"],
    }))
    return package


def recorder():
    bodies = []

    def reply(body):
        # A title request has no tools. Keep only the turn requests.
        if body.get("tools"):
            bodies.append(body)
        return {"content": "Done."}, "stop"
    return bodies, reply


def text_of(message):
    content = message.get("content", "")
    if isinstance(content, list):
        return "\n".join(part.get("text", "") for part in content if isinstance(part, dict))
    return str(content)


def run_turn(host, sid, request, bodies):
    before = len(bodies)
    base = f"/v1/sessions/{sid}/turns"
    tid = host.send(base, {"request": request})["turn_id"]
    row = host.await_value(f"{base}/{tid}", lambda v: v["status"] in {"completed", "failed"}, timeout=120)
    assert row["status"] == "completed", row
    assert len(bodies) > before, "The model got no request."
    body = bodies[-1]
    system = "\n".join(text_of(m) for m in body["messages"] if m.get("role") == "system")
    user = text_of([m for m in body["messages"] if m.get("role") == "user"][-1])
    return row, system, user


def prompt(host, sid):
    """The session prompt as text, and the time in ms that the gateway took to build it."""
    token = (host.home / "gateway.token").read_text().strip()
    headers = {"authorization": f"Bearer {token}", "accept": "application/json",
               "x-vis-client": "vis-tui", "x-vis-client-version": "0.9.2",
               "x-vis-protocol": "25", "x-vis-min-gateway-protocol": "25"}
    req = urllib.request.Request(f"{host.url}/v1/sessions/{sid}/prompt", headers=headers)
    client = urllib.request.build_opener(urllib.request.ProxyHandler({}))
    with client.open(req, timeout=60) as response:
        timing = response.headers["server-timing"]
        text = json.dumps(json.load(response), ensure_ascii=False)
    return text, float(timing.removeprefix("build;dur="))


def await_prompt(host, sid, pred, what):
    """The file watcher sees a change after a short time. Wait for it."""
    deadline = time.monotonic() + 10
    while True:
        text, _ = prompt(host, sid)
        if pred(text):
            return
        assert time.monotonic() < deadline, f"The prompt did not show {what}: {text}"
        time.sleep(0.05)


def check_prompt_cache(host, sid, session_root):
    """A warm prompt build takes less than 1 ms. A changed skill is in the next prompt."""
    builds = [prompt(host, sid)[1] for _ in range(30)]
    assert statistics.median(builds) < 1.0, f"Warm prompt builds (ms): {builds}"
    path = session_root / ".agents/skills/root-review/SKILL.md"
    path.write_text(skill("root-review", "Use to review a change at the root, step by step."))
    await_prompt(host, sid, lambda text: "review a change at the root, step by step." in text,
                 "the changed skill")
    path.write_text(skill("root-review", "Use to review a change at the root."))
    await_prompt(host, sid, lambda text: "step by step" not in text, "the restored skill")
    # An ignored skill directory still belongs to a project with an indexed file.
    nested = session_root / "apps/new"
    write(nested / "project.txt", "project")
    added = nested / ".agents/skills/added/SKILL.md"
    write(added, skill("added", "Found after the first scan."))
    await_prompt(host, sid, lambda text: "added [apps/new]" in text, "the new nested project")
    added.unlink()
    await_prompt(host, sid, lambda text: "added [apps/new]" not in text, "the removed nested skill")
    print(f"A warm prompt build takes {statistics.median(builds):.3f} ms. "
          "The prompt shows a changed skill.")


def slashes(host, sid):
    return {row["name"] for row in host.send(f"/v1/sessions/{sid}?include=slashes", timeout=60)["slashes"]["commands"]}


def check(host, args, root, session_root, bodies):
    installed = subprocess.run([args.binary, "--runtime", host.runtime_id, "extension", "install",
                                str(package(root, host.runtime_id)), "--trust", "--global"],
                               cwd=session_root, env=host.env, capture_output=True, text=True, timeout=120)
    assert installed.returncode == 0, (installed.stdout, installed.stderr)
    sid = host.send("/v1/sessions", {"root": str(session_root), "runtime_id": host.runtime_id})["id"]

    # 1. The prompt lists each skill. A nested project skill names its project.
    # Vis finds nested projects in the background. No request waits for it.
    await_prompt(host, sid, lambda text: "web-check [apps/web]" in text, "the nested skill")
    _, system, _ = run_turn(host, sid, "Say hello.", bodies)
    assert "Available skills." in system, system
    assert "  root-review — Use to review a change at the root." in system, system
    assert "  web-check [apps/web] — Use to check the web app." in system, system
    assert "  fixture-skills/browse — Use to browse a page." in system, system
    assert "generated" not in system, system
    print("The prompt lists the project, nested project and package skills.")
    check_prompt_cache(host, sid, session_root)

    # 2. The slash list has each skill, and /skill:<name> names it for the model.
    names = slashes(host, sid)
    for name in ("/skill:root-review", "/skill:web-check", "/skill:fixture-skills/browse"):
        assert name in names, names
    row, system, user = run_turn(host, sid, "/skill:web-check fix the build", bodies)
    assert user.startswith('Use the skill "web-check" for this task: call the bound `doc` function with "web-check"'), user
    assert f"belongs to the project at {session_root / 'apps/web'}." in user, user
    assert str(session_root / "apps/web/.claude/skills/web-check/scripts/check.sh") in user, user
    assert user.endswith("Task: fix the build"), user
    assert row.get("display_request") == "/skill:web-check fix the build", row
    # The turn of a nested project skill runs in that project, as the old Vis did.
    assert "  web-check — Use to check the web app." in system, system
    assert f"  root-review [{session_root}] — " in system, system
    _, system, user = run_turn(host, sid, "/skill:fixture-skills/browse", bodies)
    assert user.startswith('Use the skill "fixture-skills/browse"'), user
    # The next turn runs at the session root again.
    assert "  web-check [apps/web] — " in system, system
    print("/skill:<name> gives the model the skill, its project, its files and the task.")
    print("A nested project skill runs its turn in its project. The next turn is at the root.")

    # 3. The settings have a switch for each skill. A package skill is in its extension.
    catalog = host.send(f"/v1/settings?scope=session&target_id={sid}", timeout=120)
    groups = {group["id"]: [row["label"] for row in group["toggles"]] for group in catalog["groups"]}
    assert {"root-review", "web-check"} <= set(groups.get("tools", [])), groups
    assert "fixture-skills/browse" in groups.get("extension:fixture-skills", []), groups
    switch = next(row["id"] for group in catalog["groups"] for row in group["toggles"]
                  if row["label"] == "root-review")
    assert switch.startswith("skills_"), switch
    changed = host.send("/v1/settings", {"id": switch, "action": "value", "value": False,
                                         "scope": "session", "target_id": sid}, timeout=120)
    assert changed["own_value"] is False and changed["enabled"] is False, changed
    # A setting write makes the kept prompt old at once.
    assert "root-review" not in prompt(host, sid)[0], "The prompt kept a switched-off skill."

    # 4. A skill that is off is not in the prompt, the slash list or a request.
    _, system, _ = run_turn(host, sid, "Say hello again.", bodies)
    assert "root-review" not in system, system
    assert "  web-check [apps/web]" in system, system
    names = slashes(host, sid)
    assert "/skill:root-review" not in names and "/skill:web-check" in names, names
    try:
        host.send(f"/v1/sessions/{sid}/turns", {"request": "/skill:root-review"}, timeout=60)
    except RuntimeError as error:
        assert "HTTP 400" in str(error) and "skill-unavailable" in str(error), error
    else:
        raise AssertionError("A switched-off skill was accepted.")
    print("A switched-off skill leaves the prompt, the slash list and the requests.")

    # 5. doc and apropos in the session worker follow the switch.
    code = ("import json\nprint(json.dumps({'off': repr(await apropos('root-review')), "
            "'on': await doc('web-check'), 'pkg': await doc('fixture-skills/browse')}))")
    reply = host.send(f"/v1/sessions/{sid}/run", {"code": code}, timeout=120)
    assert not reply.get("is_error"), reply
    seen = json.loads(reply["result"].strip().splitlines()[-1])
    assert "skill root-review" not in seen["off"], seen
    assert seen["on"].startswith("skill web-check (") and "Follow the steps." in seen["on"], seen
    assert seen["pkg"].startswith("skill fixture-skills/browse ("), seen
    print("doc and apropos give only the skills that are on.")


def check_global_skill_review(host, root):
    """Each root sees only the currently approved global package."""
    def from_new_root(name):
        project_dir = root / name
        project_dir.mkdir()
        sid = host.send("/v1/sessions", {"root": str(project_dir), "runtime_id": host.runtime_id})["id"]
        return prompt(host, sid)[0]

    container = host.home / "extensions/.runtimes" / host.runtime_id / "fixture-skills"
    file = container / "1.0.0/skills/browse/SKILL.md"
    approved = file.read_bytes()
    assert "fixture-skills/browse" in from_new_root("approved")
    file.write_bytes(approved + b"\nChanged after review.\n")
    assert "fixture-skills/browse" not in from_new_root("edited")
    file.write_bytes(approved)
    assert "fixture-skills/browse" in from_new_root("restored")
    (container / ".disabled").touch()
    assert "fixture-skills/browse" not in from_new_root("disabled")
    print("New roots reject edited or disabled global package skills.")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--binary", type=Path, default=LIVE["BUILD"] / "release/vis")
    parser.add_argument("--packages", type=Path, help="A runtime store with the session package.")
    parser.add_argument("--resources", type=Path, help="The gateway jail resources.")
    args = parser.parse_args()
    args.binary = args.binary.resolve(strict=True)
    bodies, reply = recorder()
    with tempfile.TemporaryDirectory(prefix="vg-skills-") as temp, LIVE["provider"](chat=reply) as port:
        args.config = f"""providers:
  - id: script
    base_url: http://127.0.0.1:{port}/v1
    api_style: openai-compatible-chat
    api_key: loopback-fixture
    models:
      - name: script-chat
        is_tools_supported: true
"""
        root = Path(temp).resolve()
        session_root = root / "project"
        session_root.mkdir()
        project(session_root)
        with LIVE["gateway"](args, root / "state", root / "user") as host:
            check(host, args, root, session_root, bodies)
            check_global_skill_review(host, root)
    print("Skills work end to end.")


if __name__ == "__main__":
    main()
