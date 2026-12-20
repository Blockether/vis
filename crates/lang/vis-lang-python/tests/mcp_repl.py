"""Run with VIS_HOME pointing to a test install of Vis and vis-lang-python."""

import itertools
import json
import os
import shutil
import subprocess
import tempfile
import threading
from contextlib import contextmanager
from pathlib import Path


def session(client):
    ids = itertools.count(1)

    def send(**fields):
        print(json.dumps({"jsonrpc": "2.0", **fields}), file=client.stdin, flush=True)

    def call(method, **params):
        key = next(ids)
        send(id=key, method=method, params=params)
        for line in client.stdout:
            reply = json.loads(line)
            if reply.get("id") == key:
                assert "error" not in reply, reply
                return reply["result"]
        raise RuntimeError("MCP closed before replying")

    def run(code):
        result = call("tools/call", name="py3", arguments={"code": code})
        assert not result.get("isError"), result
        text = result["content"][0]["text"]
        print(text)
        return text

    call(
        "initialize",
        protocolVersion="2025-06-18",
        capabilities={},
        clientInfo={"name": "python-worker-test", "version": "1"},
    )
    send(method="notifications/initialized")
    assert any(t["name"] == "py3" for t in call("tools/list")["tools"])
    return run


def selection(directory, db):
    with client_at(directory, db) as client:
        run = session(client)
        run(r"""from pathlib import Path
source = Path('refresh_sample.py')
source.write_text('def answer(): return 1\n')
r = await py.run_tests(affected=True, coverage=True)
assert r['passed'] == 1 and r['is_passed'] and 'test_chain.py' in r['text'], r
assert (await py.read_coverage(report=r['coverage']['report']))['files']
Path('test_other.py').write_text('def test_other(): assert __import__("refresh_sample").answer() == 1')
r = await py.run_tests(affected=True)
assert r['passed'] == 2 and 'full project discovery' in r['text'], r
print('transitive affected selection and dynamic fallback')""")
        run(r"""aba = Path('test_aba.py')
aba.write_text('''from pathlib import Path
import time

def test_aba():
    p = Path("refresh_sample.py")
    original = p.read_bytes()
    try:
        p.write_bytes(b"transient = True")
        time.sleep(1)
        assert p.read_bytes() != original
    finally:
        p.write_bytes(original)
''')
before = await py.affected()
r = await py.run_tests(paths=[str(aba)])
assert r['passed'] == 1 and r.is_passed and r.freshness == 'changed' and 'changed during' in r['text'], r
changes = await py.watch_changes(revision=before['revision'], timeout=0.5)
assert changes['complete'] and 'refresh_sample.py' in changes['paths'], changes
assert changes['sequence'] > before['sequence'] and changes['revision'] != before['revision'], changes
aba.unlink()
print('ABA detected by pytest and change watcher')""")


def probe(client, peer, project):
    run, run_peer = session(client), session(peer)
    fixtures = Path(__file__).parent / "fixtures" / "parity.json"
    run("assert (await py.repl_status())['state'] == 'stopped'")
    run("assert (await py.repl_eval('1 + 1'))['value'] == '2'")
    for case in json.loads(fixtures.read_text(encoding="utf-8")):
        run(f"""actual = await py.{case["tool"]}(**{case["options"]!r})
expected = {case["result"]!r}
assert all(actual[key] == value for key, value in expected.items()), actual
assert isinstance(actual["text"], str) and actual["text"], actual
print(actual["text"])""")
    run(r'''from pathlib import Path
sample = Path('format file.py')
ignored = Path('ignored.py')
config = Path('ruff.toml')
config.write_text('[format]\nexclude = ["ignored.py"]\n')
sample.write_text('x=1\n')
ignored.write_text('x=2\n')
assert (await py.format(source=''))['source'] == ''
assert (await py.format(source='y=2', dry=True))['source'] == 'y = 2\n'
for options in ({}, {'paths': []}, {'paths': ''}, {'paths': ['format file.py', ' ']},
                {'paths': ['format file.py', 'missing.py']}, {'paths': [], 'source': ''},
                {'paths': 'format file.py', 'is_written': False},
                {'paths': 'format file.py', 'write': False}):
    try:
        await py.format(**options)
    except Exception:
        pass
    else:
        raise AssertionError(f'format accepted {options!r}')
    assert sample.read_text() == 'x=1\n'
r = await py.format(paths=[str(sample), str(ignored)], dry=True)
assert len(r['changed']) == 1 and not r['is_written'], r
assert r['lines_added'] == r['lines_removed'] == 1, r
assert sample.read_text() == 'x=1\n'
r = await py.format(paths=[str(sample), str(ignored)])
assert r['is_written'] and r['changed'] == [str(sample.resolve())], r
assert sample.read_text() == 'x = 1\n'
assert ignored.read_text() == 'x=2\n'
assert not (await py.format(paths=[str(sample)]))['is_written']
sample.unlink()
ignored.unlink()
config.unlink()''')
    run(r'''from pathlib import Path
config = Path('ruff.toml')
config.write_text('fix=true\nfix-only=true\n')
check_file = Path('check file.py')
source = 'import os\nvalue: int = "wrong"\n'
check_file.write_text(source)
r = await py.check(paths=str(check_file))
assert any(d['rule'] == 'F401' for d in r['diagnostics']), r
assert 'type check skipped' in r['chosen_by'] and 'type check skipped' in r['text'], r
if __import__('os').name != 'nt':
    checker = Path('.venv/bin/mypy')
    checker.write_text('#!/bin/sh\nprintf \'%s\\n\' \'{"file":"check file.py","line":2,"column":13,"severity":"error","message":"wrong type","code":"assignment"}\'\nexit 1\n')
    checker.chmod(0o755)
    r = await py.check(paths=str(check_file))
    assert r['chosen_by'] == 'ruff + mypy' and r['errors'] == 1 and r['warnings'] >= 1, r
    assert any(d['rule'] == 'assignment' for d in r['diagnostics']), r
    checker.unlink()
assert check_file.read_text() == source
check_file.unlink()
config.unlink()
print(r['text'])''')
    run("""from pathlib import Path
sample = Path('test_sample.py')
sample.write_text('def test_sample(): assert 1 == 2')
r = await py.run_tests(paths=[str(sample)])
assert r['failed'] == 1 and not r['is_passed'] and r['failures'], r
sample.write_text('def test_sample(): assert True')
r = await py.run_tests(paths=[str(sample)], coverage=True)
assert r['is_passed'] and r['passed'] == 1 and r['coverage'], (r['is_passed'], r['output'])
report = r['coverage']['report']
assert 'py.read_coverage' in r['text'] and not Path('coverage.json').exists(), r
raw = await py.read_coverage(report=report)
assert raw['files'], raw
again = await py.run_tests(paths=[str(sample)], coverage=True)
assert again['coverage']['report'] != report and (await py.read_coverage(report=report)) == raw, again
assert not (await py.run_tests(paths=['missing.py']))['is_passed']
assert not (await py.run_tests(keyword='no_such_test'))['is_passed']
plugin = Path('conftest.py')
plugin.write_text('def pytest_sessionfinish(session): session.exitstatus = 3')
r = await py.run_tests()
assert r['passed'] == 1 and not r['is_passed'], ('exit status', r['output'])
plugin.unlink()
mutator = Path('test_mutator.py')
mutator.write_text("def test_change(): open('changed.py', 'w').write('x = 1')")
r = await py.run_tests(paths=[str(mutator)])
assert r.is_passed and r.freshness == 'changed' and 'changed during' in r['text'], r
mutator.unlink()
Path('changed.py').unlink()
other = Path('test_other.py')
other.write_text('def test_other(): assert False')
r = await py.run_tests(affected=True)
assert r['passed'] == 1 and r['failed'] == 1 and 'full project discovery' in r['text'], r
other.unlink()
sample.unlink()
print('pytest failure, pass, coverage and affected fallback')""")
    handle = run("print(report)").strip()
    assert len(handle) == 16 and handle.isalnum(), handle
    run_peer(f"""for invalid in [{handle!r}, '../pyproject.toml']:
    try:
        await py.read_coverage(report=invalid)
    except Exception as exc:
        assert 'Unknown or expired' in str(exc), exc
    else:
        raise AssertionError('foreign or arbitrary report was readable')""")
    reports = Path(os.environ["VIS_HOME"]) / "extension-state"
    previous = set(reports.rglob("syntax-*.txt"))
    run("""from pathlib import Path
edited = Path('repair_me.py')
edited.write_text('x = (1 + 2')""")
    run("""assert edited.read_text() == 'x = (1 + 2)'
edited.write_text('x = *')""")
    (report,) = [
        path
        for path in reports.rglob("syntax-*.txt")
        if path not in previous and "repair_me.py" in path.read_text(encoding="utf-8")
    ]
    run("edited.unlink()")
    assert not report.exists(), "report survived removal of the broken file"
    run(f"""s = await py.repl_start()
assert s['is_running'] and s['state'] == 'ready' and s['directory'].endswith({project.name!r}), s
await py.repl_eval('kept = 40')
print(s['directory'])""")
    run("""from pathlib import Path
refresh_sample = Path('refresh_sample.py')
refresh_sample.write_text('def answer(): return 1\\n')
untracked = Path('untracked.txt')
untracked.touch()
snapshot = await py.affected()
assert isinstance(snapshot['sequence'], int) and snapshot['complete'] and snapshot['revision'], snapshot
assert {'refresh_sample.py', 'old_name.txt', 'new_name.txt', 'untracked.txt'} <= set(snapshot['paths']), snapshot
await py.repl_eval('import refresh_sample')""")
    run_peer("""assert (await py.repl_eval('import refresh_sample\\nrefresh_sample.answer()'))['value'] == '1'
assert 'kept' in (await py.repl_eval('kept'))['error']
assert 'refresh_sample.py' in (await py.affected())['paths']""")
    run("""refresh_sample.write_text('def answer(): return 2\\n')
refreshed = await py.repl_refresh()
assert not refreshed.get('error') and 'Reloaded refresh_sample' in refreshed['output'], refreshed
assert (await py.repl_eval('(kept, refresh_sample.answer())'))['value'] == '(40, 2)'
""")
    run_peer("""stale = await py.repl_eval('refresh_sample.answer()')
assert stale['value'] == '1' and 'refresh_sample.py' in stale['output'], stale
assert not (await py.repl_refresh()).get('error')
fresh = await py.repl_eval('refresh_sample.answer()')
assert fresh['value'] == '2' and 'refresh_sample.py' not in fresh.get('output', ''), fresh
assert 'kept' in (await py.repl_eval('kept'))['error']""")
    run("""unchanged = await py.repl_refresh()
assert not unchanged.get('error') and 'Reloaded' not in unchanged['output'], unchanged""")
    git("restore", "refresh_sample.py")
    run("""assert not (await py.repl_refresh()).get('error')
assert (await py.repl_eval('refresh_sample.answer()'))['value'] == '0'""")
    (project / "refresh_sample.py").write_text("def answer(): return 3\n")
    git("-c", "user.name=Vis Test", "-c", "user.email=test@example.com", "commit", "-qam", "change")
    run("""assert not (await py.repl_refresh()).get('error')
assert (await py.repl_eval('refresh_sample.answer()'))['value'] == '3'""")
    run("""refresh_sample.unlink()
refused = await py.repl_refresh()
assert 'missing' in refused['error'], refused
assert (await py.repl_eval('kept'))['value'] == '40'
print('gateway snapshot and in-place Python refresh')""")
    run("""import statistics, time
assert (await py.repl_start(cwd='.'))['is_running']
try:
    await py.repl_start(upgrade=True)
except Exception as exc:
    assert 'live REPL' in str(exc), exc
else:
    raise AssertionError('upgrade replaced a live interpreter')
times = []
for i in range(20):
    start = time.perf_counter()
    r = await py.repl_eval('kept + 2')
    times.append((time.perf_counter() - start) * 1000)
    assert r['value'] == '42', r
print('warm median ms', statistics.median(times))""")
    run("""r = await py.repl_eval('sum([kept, 2]')
assert r['repairs'] and r['value'] == '42' and r['code'].endswith(')'), r
r = await py.repl_eval('kept = 99; if')
assert r['error'] and not r['repairs'], r
r = await py.repl_eval('raise SyntaxError("boom")')
assert 'boom' in r['error'] and not r['repairs'], r
print('repair and parse refusal')""")
    run("""r = await py.repl_eval('while True: pass', timeout=0.3)
assert 'timed out' in r['error'], r
assert (await py.repl_eval('kept'))['value'] == '40'
s = await py.repl_stop()
assert not s['is_running'] and s['state'] == 'stopped'
assert (await py.repl_status())['state'] == 'stopped'
await py.check(source='value = 1')
assert (await py.repl_status())['state'] == 'stopped'
try:
    await py.repl_start(upgrade=True)
except Exception as exc:
    assert 'sync' in str(exc), exc
else:
    raise AssertionError('upgrade accepted without opt-in')
print('interrupted, kept state, stopped')""")


@contextmanager
def client_at(directory, db):
    with subprocess.Popen(
        ["vis-agent", "mcp", "serve", "--db", str(db)],
        cwd=directory,
        stdin=subprocess.PIPE,
        stdout=subprocess.PIPE,
        text=True,
        encoding="utf-8",
    ) as process:
        timeout = threading.Timer(120, process.kill)
        timeout.start()
        try:
            yield process
        finally:
            if process.stdin is not None:
                process.stdin.close()
            try:
                process.wait(timeout=10)
            except subprocess.TimeoutExpired:
                process.kill()
            timeout.cancel()


if __name__ == "__main__":
    db = Path(os.environ["VIS_HOME"]).resolve() / "probe.db"
    with tempfile.TemporaryDirectory(prefix="python worker ") as directory:
        root = Path(directory)
        (root / "pyproject.toml").touch()
        (root / "old_name.txt").write_text("rename me")
        (root / "refresh_sample.py").write_text("def answer(): return 0\n")

        def git(*args):
            subprocess.run(["git", "-C", directory, *args], check=True)

        git("init", "-q")
        git("add", "--", "pyproject.toml", "old_name.txt", "refresh_sample.py")
        git("-c", "user.name=Vis Test", "-c", "user.email=test@example.com", "commit", "-qm", "fixture")

        name = "ruff.exe" if os.name == "nt" else "ruff"
        dest = Path(directory) / ".venv" / ("Scripts" if os.name == "nt" else "bin")
        env = Path(directory) / ".venv"
        subprocess.run(["uv", "venv", "--python", "3.13", str(env)], check=True)
        python = dest / ("python.exe" if os.name == "nt" else "python")
        subprocess.run(
            ["uv", "pip", "install", "--python", str(python), "pytest", "coverage"],
            check=True,
        )
        executable = shutil.which(name)
        if not executable:
            raise SystemExit("Install ruff on PATH for the parity checks.")
        shutil.copy2(executable, dest / name)
        fixtures = {
            "bridge.py": "from refresh_sample import answer\n",
            "test_chain.py": "from bridge import answer\ndef test_answer(): assert answer() == 1\n",
            "test_other.py": "def test_other(): assert False\n",
        }
        for path, code in fixtures.items():
            (root / path).write_text(code)
        git("add", "--", *fixtures)
        git("-c", "user.name=Vis Test", "-c", "user.email=test@example.com", "commit", "-qm", "selection")
        selection(directory, db)
        git("restore", "refresh_sample.py")
        for path in fixtures:
            (root / path).unlink()
        git("mv", "old_name.txt", "new_name.txt")
        with client_at(directory, db) as client, client_at(directory, db) as peer:
            probe(client, peer, root)
