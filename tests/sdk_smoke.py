"""Run the workspace SDK against a vis binary built with turn-fixture.

Install crates/gateway/vis-python-runtime/sdk in a disposable virtual environment. From the repository
root run: python tests/sdk_smoke.py [path/to/vis]. The gateway needs a test
provider configuration to create sessions, but this test never contacts it.
"""
from __future__ import annotations

import os
import shutil
import socket
import sqlite3
import subprocess
import tempfile
import time
import urllib.request
import uuid
import sys
from pathlib import Path
from importlib.metadata import version

from blockether.vis import Client, Session

BIN = Path(sys.argv[1] if len(sys.argv) > 1 else 'target/debug/vis').resolve()
assert version('vis-agent') == '0.10.0'

def seed_offline_turn(db: Path, sid: str) -> str:
    # Fork requires stored history. Insert one settled fixture turn, never call a model.
    turn = str(uuid.uuid4())
    now = int(time.time() * 1000)
    with sqlite3.connect(db / "store.db", timeout=5) as conn:
        state, = conn.execute('select id from session_state where session_soul_id=?', (sid,)).fetchone()
        conn.execute('insert into session_turn_soul (id, session_state_id, position, created_at) values (?, ?, 1, ?)', (turn, state, now))
        conn.execute("insert into session_turn_state (id, session_turn_soul_id, version, status, created_at) values (?, ?, 0, 'done', ?)", (str(uuid.uuid4()), turn, now))
    return turn

def check(client: Client, project_dir: Path, db: Path | None, transport: str) -> None:
    with client:
        if transport == 'HTTP':
            catalog = Session.list_runtimes()
            assert any(row["available"] for row in catalog), catalog
            assert Session.list_runtimes() == catalog
            client.clear_runtime_cache()
            assert Session.list_runtimes() == catalog
        if db is None:
            # Read the file location for the fixture only; all SDK operations are public.
            db = Path(client._backend._engine._home.name) / 'sessions.sqlite'
        assert Session.list(include_empty=True)['sessions'] == []
        session = Session.create(root=str(project_dir), title=f'{transport} smoke')
        assert [s.id for s in Session.list(include_empty=True)['sessions']] == [session.id]
        tid = seed_offline_turn(db, session.id)
        fork = session.fork(through_turn_id=tid)
        assert fork.id != session.id
        data = fork.export()
        manifest = Session.snapshot_manifest(data)
        assert manifest['root_session_id'] == fork.id and manifest['counts']['turns'] == 1, manifest
        restored = Session.restore(data, root=str(project_dir), key='offline-smoke')
        assert Session.restore(data, root=str(project_dir), key='offline-smoke').id == restored.id
        for row in (restored, fork, session):
            row.delete()
        assert Session.list(include_empty=True)['sessions'] == []
    print(f'{transport}: list/create/fork/export/restore/delete passed', flush=True)

with tempfile.TemporaryDirectory(prefix='vg6-rest-sdk-') as folder:
    root = Path(folder)
    project_dir = root / 'project'
    project_dir.mkdir()
    os.environ.update(HOME=str(root), VIS_HOME=str(root / 'vis'), TMPDIR=str(root), VIS_NO_AUTO_INSTALL='1')
    tempfile.tempdir = str(root)
    if store := os.getenv("VIS_TEST_RUNTIME_STORE"):
        shutil.copytree(store, root / "vis" / "runtimes")
    for key in ('VIS_DB_PATH','VIS_RUNTIME_DIR','VIS_GATEWAY_URL','VIS_GATEWAY_TOKEN'):
        os.environ.pop(key, None)
    db = root / 'sessions.sqlite'
    with socket.socket() as sock:
        sock.bind(('127.0.0.1', 0))
        port = sock.getsockname()[1]
        assert port != 7890
    with socket.socket() as sock:
        sock.bind(('127.0.0.1', 0))
        fixture_port = sock.getsockname()[1]
        assert fixture_port not in (port, 7890)
        os.environ['VIS_TEST_PROVIDER_PORT'] = str(fixture_port)
    url = f'http://127.0.0.1:{port}'
    proc = subprocess.Popen([BIN, 'gateway', 'start', '--host', '127.0.0.1', '--port', str(port), '--db', db], cwd=project_dir, stdout=subprocess.DEVNULL, stderr=subprocess.PIPE)
    try:
        opener = urllib.request.build_opener(urllib.request.ProxyHandler({}))
        for _ in range(120):
            assert proc.poll() is None
            try:
                with opener.open(url + '/readyz', timeout=.5) as response:
                    assert response.status == 200
                break
            except OSError:
                time.sleep(.025)
        else:
            raise AssertionError('gateway never became ready')
        token = (root / 'vis' / 'gateway.token').read_text().strip()
        check(Client.gateway(url, name='offline-smoke', token=token, timeout=5), project_dir, db, 'HTTP')
    finally:
        if proc.poll() is None:
            proc.terminate()
        try:
            proc.wait(timeout=4)
        except subprocess.TimeoutExpired:
            proc.kill()
            proc.wait(timeout=4)
        if proc.returncode not in (0,-15):
            print(proc.stderr.read().decode(errors='replace'))
