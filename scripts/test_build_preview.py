"""Exercise the preview only in disposable workspaces."""

import os
import subprocess
import sys
import time
from contextlib import ExitStack, contextmanager
from pathlib import Path

import build_cleanup
import build_policy
import build_preview
import pytest
from build_preview import LOCKS, locked_manifest, preview, require


@pytest.fixture
def tree(tmp_path):
    root = tmp_path.resolve()
    (root / "Cargo.toml").write_text('[workspace]\nmembers = ["crates/gateway/*"]\n')
    package = root / "crates/gateway/vis-gateway-server"
    package.mkdir(parents=True)
    (package / "Cargo.toml").write_text('[package]\nname = "vis-gateway-server"\n')
    debug = root / "target/debug"
    cache = debug / "incremental" / "unit" / "session"
    cache.mkdir(parents=True)
    (debug.parent / "CACHEDIR.TAG").write_bytes(
        b"Signature: 8a477f597d28d172789f06886806bc55\n"
    )
    out = debug / "build/vis-gateway-server/0123456789abcdef/out"
    out.mkdir(parents=True)
    return root, cache, out


def put(path):
    path.write_bytes(os.urandom(16384))
    os.utime(path, ns=(1, 1))
    return path.stat().st_blocks * 512


@pytest.fixture
def candidate(tree, monkeypatch):
    if build_policy.sys.platform != "darwin":

        def portable(name, dest, *, src_dir_fd, dst_dir_fd):
            if dest in os.listdir(dst_dir_fd):
                raise FileExistsError
            os.rename(name, dest, src_dir_fd=src_dir_fd, dst_dir_fd=dst_dir_fd)

        monkeypatch.setattr(build_cleanup, "move", portable)
        monkeypatch.setattr(build_cleanup, "exclusive_move", portable)
        # Portable fixture tests simulate closed files. No such fallback in the CLI.
        monkeypatch.setattr(build_policy, "busy", lambda *args, **kwargs: set())
    root, _, out = tree
    for name in LOCKS:
        (root / "target/debug" / name).touch()
    fp = out.parent / "fingerprint"
    fp.mkdir()
    (fp / "test-lib-vis_gateway_server.json").write_text('{"target": 12}')
    binary = out / f"vis_gateway_server-{out.parent.name}"
    put(binary)
    binary.chmod(0o700)
    path = out / (binary.name + ".abc.123.rcgu.o")
    put(path)
    return root, path


def snapshot(root):
    # Opening files or listing directories can update atime without any write.
    result = {}
    for path in root.rglob("*"):
        s = path.lstat()
        result[path] = (
            s.st_dev,
            s.st_ino,
            s.st_mode,
            s.st_nlink,
            s.st_size,
            s.st_blocks,
            s.st_uid,
            s.st_gid,
            s.st_mtime_ns,
            s.st_ctime_ns,
        )
    return result


@pytest.fixture
def removal_trial(candidate):
    root, retained = candidate
    out = retained.parent
    removed = []
    paths = [
        out / retained.name.replace(".abc.", f".{suffix}.") for suffix in ("one", "two")
    ]
    for path in paths:
        put(path)
    plan = locked_manifest(root)
    selected = tuple(str(p.relative_to(root / "target")) for p in paths)
    spent = False

    def apply(selection):
        nonlocal spent
        require(not spent and selection == selected, "changed or spent selection")
        spent = True
        try:
            build_cleanup.execute(root, plan, selection, apply.report)
        finally:
            removed.extend(os.path.basename(p) for p in apply.report["removed"])

    apply.report = {}
    return root, out, root / build_cleanup.STAGE, selected, apply, removed


def test_all_batches_are_aggregate(candidate, monkeypatch):
    root, path = candidate
    for number in range(258):
        put(path.with_name(path.name.replace(".abc.", f".x{number}.")))
    plan = {}
    build_cleanup.run(root, plan)
    assert plan["eligible"] == 259 and "files" not in plan
    assert path.name not in str(plan)
    monkeypatch.setattr(build_cleanup, "BATCH_SIZE", 16)
    result = {}
    build_cleanup.run(root, result, apply=plan["manifest"])
    assert result["removed"] == 259 and result["batches"] == 17
    assert result["estimated_removed_bytes"] == plan["allocated_bytes"]
    assert path.name not in str(result) and not path.exists()
    empty = {}
    build_cleanup.run(root, empty)
    assert empty["eligible"] == 0 and "files" not in empty


def test_interrupt_stage_creation(candidate, monkeypatch):
    root, path = candidate
    plan = {}
    build_cleanup.run(root, plan)
    mkdir = os.mkdir

    def stop(*args, **kwargs):
        mkdir(*args, **kwargs)
        raise KeyboardInterrupt

    result = {}
    with monkeypatch.context() as patch:
        patch.setattr(os, "mkdir", stop)
        with pytest.raises(KeyboardInterrupt):
            build_cleanup.run(root, result, apply=plan["manifest"])
    assert result["stage_retained"] and path.exists()
    build_cleanup.recover(root, {})
    assert not (root / build_cleanup.STAGE).exists()


@pytest.mark.parametrize("operation", ["recover", "apply", "rollback"])
def test_moved_unit_preserves_stage(candidate, monkeypatch, operation):
    root, path = candidate
    stage = root / build_cleanup.STAGE
    expected = path.read_bytes()
    if operation == "recover":
        stage.mkdir(mode=0o700)
        os.link(path, stage / path.name)
    plan = {}
    build_cleanup.run(root, plan)
    scan = build_preview.inventory

    def replace(*args, **kwargs):
        result = scan(*args, **kwargs)
        if (stage / path.name).exists() and (operation != "recover" or replace.seen):
            path.parent.parent.rename(root / "moved")
            if operation == "rollback":
                raise OSError("abort")
        replace.seen = True
        return result

    replace.seen = False
    monkeypatch.setattr(build_preview, "inventory", replace)
    with pytest.raises(OSError):
        if operation == "recover":
            build_cleanup.recover(root, {})
        else:
            build_cleanup.run(root, {}, apply=plan["manifest"])
    assert (stage / path.name).read_bytes() == expected


def test_legacy_recovery(candidate):
    root, path = candidate
    stage = root / build_cleanup.STAGE
    stage.mkdir(mode=0o700)
    os.link(path, stage / path.name)
    expected = path.read_bytes()
    result = {}
    build_cleanup.recover(root, result)
    assert (
        not stage.exists()
        and path.read_bytes() == expected
        and path.stat().st_nlink == 1
    )
    assert result["recovered"] == 1


@pytest.mark.parametrize(
    "kind", ["single", "conflict", "extra", "symlink", "foreign", "binary", "lock"]
)
def test_ambiguous_stage_refused(candidate, kind):
    root, path = candidate
    stage = root / build_cleanup.STAGE
    stage.mkdir(mode=0o700)
    saved = stage / path.name
    if kind == "symlink":
        saved.symlink_to(path)
    else:
        os.link(path, saved)
        if kind == "single":
            path.unlink()
        if kind == "conflict":
            path.unlink()
            put(path)
        if kind == "extra":
            put(stage / "other")
        if kind == "foreign":
            path.rename(path.parent / "foreign")
            saved.rename(stage / "foreign")
        if kind == "binary":
            path.chmod(0o700)
        if kind == "lock":
            (root / "target/debug" / LOCKS[0]).unlink()
    before = snapshot(root)
    with pytest.raises(OSError):
        build_cleanup.recover(root, {})
    assert snapshot(root) == before


def test_cleanup_preview_and_apply(candidate):
    root, path = candidate
    before = snapshot(root)
    plan = {}
    build_cleanup.run(root, plan)
    assert before == snapshot(root) and not plan["allowed"]
    assert plan["allocated_bytes"] == path.stat().st_blocks * 512
    assert plan["eligible"] == 1
    result = {}
    build_cleanup.run(root, result, apply=plan["manifest"])
    assert not path.exists() and result["removed"] == 1
    assert result["estimated_removed_bytes"] == plan["allocated_bytes"]
    with pytest.raises(OSError):
        build_cleanup.run(root, {}, apply=plan["manifest"])


def test_manifest_binds_unselected_outputs(candidate):
    root, path = candidate
    plan = {}
    build_cleanup.run(root, plan)
    put(path.parent / "foreign")
    with pytest.raises(OSError, match="mismatch"):
        build_cleanup.run(root, {}, apply=plan["manifest"])
    assert path.exists()


def test_move_never_replaces(candidate):
    root, path = candidate
    if build_policy.sys.platform != "darwin":
        pytest.skip("Darwin exclusive rename")
    dest = path.parent / "occupied"
    put(dest)
    before = snapshot(root)
    with build_preview.opened(None, path.parent) as fd, pytest.raises(FileExistsError):
        build_cleanup.move(path.name, dest.name, src_dir_fd=fd, dst_dir_fd=fd)
    assert snapshot(root) == before


@pytest.mark.parametrize("digest", ["", "bad", "0" * 63, "0" * 64, "0" * 65])
def test_invalid_manifest(candidate, digest):
    root, _ = candidate
    before = snapshot(root)
    with pytest.raises(OSError, match="manifest mismatch"):
        build_cleanup.run(root, {}, apply=digest)
    assert snapshot(root) == before


def test_stale_plan_before_execution(removal_trial):
    root, _, _, selected, apply, removed = removal_trial
    (root / "target" / selected[1]).write_bytes(b"changed after preview")
    with pytest.raises(OSError, match="stale plan"):
        apply(selected)
    assert not removed and apply.report["estimated_removed_bytes"] == 0


@pytest.mark.parametrize("offset", [-1, 0, 1])
def test_age_boundary(candidate, monkeypatch, offset):
    root, path = candidate
    now = time.time_ns()
    modified = now - build_policy.MIN_AGE_NS + offset
    os.utime(path, ns=(modified, modified))
    monkeypatch.setattr(time, "time_ns", lambda: now)
    report = locked_manifest(root)
    assert report["count"] == int(offset < 0)
    if offset >= 0:
        assert list(report["skipped"].values()) == ["age"]


mac_probe = pytest.mark.skipif(
    build_policy.sys.platform != "darwin", reason="macOS lsof probe"
)


@mac_probe
def test_open_before_manifest(candidate):
    root, path = candidate
    with path.open("rb"):
        report = locked_manifest(root)
    assert not report["files"] and list(report["skipped"].values()) == ["open"]


@mac_probe
def test_termination_restores_batch(candidate):
    root, path = candidate
    expected = path.read_bytes()
    program = """
import os, signal, sys
from pathlib import Path
sys.path.insert(0,sys.argv[1])
import build_cleanup as cleanup
root=Path.cwd()
assert root==Path(sys.argv[2])
signal.signal(signal.SIGTERM,cleanup.interrupt)
plan={}
cleanup.run(root,plan)
move=cleanup.move
def stop(*args,**kwargs):
    move(*args,**kwargs)
    os.kill(os.getpid(),signal.SIGTERM)
cleanup.move=stop
result={}
try:
    cleanup.run(root,result,apply=plan['manifest'])
except KeyboardInterrupt:
    assert result['removed']==0 and not result['stage_retained']
else:
    raise AssertionError('missing interrupt')
"""
    subprocess.run(
        [
            sys.executable,
            "-IB",
            "-c",
            program,
            str(Path(build_cleanup.__file__).parent),
            str(root),
        ],
        cwd=root,
        timeout=30,
        check=True,
    )
    assert path.read_bytes() == expected and path.stat().st_nlink == 1
    assert not (root / build_cleanup.STAGE).exists()


@mac_probe
def test_open_after_manifest(removal_trial):
    root, _, _, selected, apply, removed = removal_trial
    with (
        (root / "target" / selected[0]).open("rb"),
        pytest.raises(OSError, match="now open"),
    ):
        apply(selected)
    assert not removed


@mac_probe
def test_missing_control(candidate, monkeypatch):
    root, _ = candidate

    def empty(*args, **kwargs):
        return build_policy.subprocess.CompletedProcess([], 1, b"", b"")

    monkeypatch.setattr(build_policy.subprocess, "run", empty)
    with pytest.raises(OSError, match="control"):
        locked_manifest(root)


def test_unknown_platform_refuses(monkeypatch):
    monkeypatch.setattr(build_policy.sys, "platform", "unsupported")
    with pytest.raises(OSError, match="not validated"):
        build_policy.busy([], None, 0)


def test_selective_trial(removal_trial):
    root, out, stage, selected, apply, removed = removal_trial
    before = snapshot(root)
    apply(selected)
    assert removed == [os.path.basename(name) for name in selected]
    assert list(apply.report["skipped"].values()) == ["outside batch"]
    assert apply.report["measured_reclaimed_bytes"] is None
    after = snapshot(root)
    assert before.keys() - after.keys() == {root / "target" / name for name in selected}
    assert not stage.exists()
    assert all(
        value == before[path]
        for path, value in after.items()
        if path not in (out, stage)
    )
    with pytest.raises(OSError, match="spent selection"):
        apply(selected)


@pytest.mark.parametrize(
    "change",
    ["selection", "contents", "hardlink", "symlink", "busy", "stage", "marker"],
)
def test_trial_rejects_before_removal(removal_trial, change):
    root, _, stage, selected, apply, removed = removal_trial
    path = root / "target" / selected[1]
    with ExitStack() as stack:
        if change == "selection":
            selected = (*selected, "../Cargo.toml")
        elif change == "contents":
            path.write_bytes(b"new")
        elif change == "hardlink":
            os.link(path, root / "outside")
        elif change == "symlink":
            path.rename(root / "outside")
            path.symlink_to(root / "outside")
        elif change == "busy":
            debug = stack.enter_context(build_preview.profile(root))
            stack.enter_context(build_preview.cargo_locks(debug))
        elif change == "stage":
            stage.mkdir()
            put(stage / "unexpected")
        else:
            (root / "target/CACHEDIR.TAG").write_bytes(b"invalid")
        before = snapshot(root)
        with pytest.raises(OSError):
            apply(selected)
        assert not removed and before == snapshot(root)


@pytest.mark.parametrize("collision", [False, True])
def test_trial_source_swap(removal_trial, monkeypatch, collision):
    root, out, stage, selected, apply, removed = removal_trial
    original = build_cleanup.move

    def swap(name, *args, **kwargs):
        os.rename(out / name, root / "saved")
        (out / name).write_bytes(b"replacement")
        original(name, *args, **kwargs)
        if collision:
            (out / name).write_bytes(b"newer")

    with monkeypatch.context() as patch:
        patch.setattr(build_cleanup, "move", swap)
        reason = "retained in stage" if collision else "wrong staged inode"
        with pytest.raises(OSError, match=reason):
            apply(selected)
    assert not removed and (root / "saved").exists()
    name = os.path.basename(selected[0])
    if collision:
        assert (out / name).read_bytes() == b"newer"
        assert (stage / name).read_bytes() == b"replacement"
    else:
        assert (out / name).read_bytes() == b"replacement"
        assert not stage.exists()


@pytest.mark.parametrize("recorded", [False, True])
def test_interrupted_accounting(removal_trial, monkeypatch, recorded):
    _, _, _, selected, apply, removed = removal_trial
    tracking = build_policy.track_batch

    class Interrupted(list):
        interrupted = False

        def append(self, value):
            if self.interrupted:
                return super().append(value)
            self.interrupted = True
            if recorded:
                super().append(value)
            raise KeyboardInterrupt

    @contextmanager
    def inject(plan, selection, report):
        with tracking(plan, selection, report):
            report["removed"] = Interrupted()
            yield report["removed"]

    monkeypatch.setattr(build_policy, "track_batch", inject)
    with pytest.raises(KeyboardInterrupt):
        apply(selected)
    assert removed == [os.path.basename(selected[0])]
    assert selected[0] not in apply.report["skipped"]


@pytest.mark.parametrize("after", ["rename", "unlink"])
def test_interrupt_after_move(removal_trial, monkeypatch, after):
    root, _, stage, selected, apply, removed = removal_trial
    owner, attr = (build_cleanup, "move") if after == "rename" else (os, after)
    original = getattr(owner, attr)

    def interrupt(*args, **kwargs):
        original(*args, **kwargs)
        raise KeyboardInterrupt

    with monkeypatch.context() as patch:
        patch.setattr(owner, attr, interrupt)
        with pytest.raises(KeyboardInterrupt):
            apply(selected)
    assert apply.report["failure"] == "KeyboardInterrupt"
    assert (root / "target" / selected[1]).exists()
    if after == "rename":
        assert not removed and (root / "target" / selected[0]).exists()
        assert not stage.exists()
    else:
        assert removed == [os.path.basename(selected[0])]


def test_rollback_does_not_unlink_replacement(removal_trial, monkeypatch):
    _, out, stage, selected, apply, removed = removal_trial
    name = os.path.basename(selected[0])
    original = (out / name).read_bytes()

    def reject(paths, *args):
        if paths[0][0].parent == stage:
            (out / name).write_bytes(b"new")
            raise OSError("abort")

    monkeypatch.setattr(build_policy, "check_objects", reject)
    with pytest.raises(OSError, match="retained in stage"):
        apply(selected)
    assert not removed and (out / name).read_bytes() == b"new"
    assert (stage / name).read_bytes() == original
    assert (out / os.path.basename(selected[1])).exists()


def test_changed_during_stage_probe(removal_trial, monkeypatch):
    root, out, stage, selected, apply, removed = removal_trial
    probe = build_policy.check_objects

    def change(paths, *args):
        probe(paths, *args)
        if paths[0][0].parent == stage:
            put(out / "another-output")

    monkeypatch.setattr(build_policy, "check_objects", change)
    with pytest.raises(OSError):
        apply(selected)
    assert not removed and all((root / "target" / name).exists() for name in selected)
    assert not stage.exists()


def test_trial_partial_failure(removal_trial, monkeypatch):
    root, out, stage, selected, apply, removed = removal_trial
    original = os.unlink

    def fail_second(name, **kwargs):
        if apply.report["removed"]:
            raise PermissionError("injected failure")
        original(name, **kwargs)

    with monkeypatch.context() as patch:
        patch.setattr(os, "unlink", fail_second)
        with pytest.raises(PermissionError, match="injected failure"):
            apply(selected)
    assert removed == [os.path.basename(selected[0])]
    assert apply.report["failure"] and selected[1] in apply.report["skipped"]
    assert (out / os.path.basename(selected[1])).exists()
    assert not stage.exists() and "stage_directory" not in apply.report
    with pytest.raises(OSError, match="spent selection"):
        apply(selected)
    with build_preview.profile(root) as debug, build_preview.cargo_locks(debug):
        pass


def test_manifest_narrow_and_read_only(candidate):
    root, path = candidate
    out = path.parent
    other = out / path.name.replace(".abc.", ".xyz.")
    put(other)
    executable = out / path.name.replace(".abc.", ".def.")
    put(executable)
    assert locked_manifest(root)["count"] == 3
    os.link(other, root / "elsewhere")
    assert locked_manifest(root)["count"] == 2
    executable.chmod(0o700)
    put(out / "foreign.rcgu.o")
    put(root / "target/debug/vis-agent")
    before = snapshot(root)
    report = locked_manifest(root)
    assert report["allowed"] is False and report["count"] == 1
    (row,) = report["files"]
    assert row["path"] == str(path.relative_to(root / "target"))
    assert row["inode"] == path.stat().st_ino and row["links"] == 1
    assert report["allocated_bytes"] == path.stat().st_blocks * 512
    assert before == snapshot(root)


@pytest.mark.parametrize(
    "change", ["write", "link", "rename", "new", "lock", "marker", "fingerprint"]
)
def test_manifest_race(candidate, monkeypatch, change):
    root, path = candidate
    scan = build_preview.inventory
    calls = 0

    def race(*args):
        nonlocal calls
        result = scan(*args)
        calls += 1
        if calls == 1:
            if change == "write":
                path.write_bytes(b"changed")
            elif change == "link":
                os.link(path, root / "elsewhere")
            elif change == "rename":
                path.rename(root / "old")
                path.write_bytes((root / "old").read_bytes())
            elif change == "new":
                put(path.parent / "other.o")
            elif change == "lock":
                lock = root / "target/debug" / LOCKS[0]
                lock.rename(root / "old")
                lock.touch()
            elif change == "marker":
                (root / "target/CACHEDIR.TAG").write_bytes(b"changed")
            else:
                (
                    path.parent.parent / "fingerprint/test-lib-vis_gateway_server.json"
                ).write_text('{"target": 1234}')
        return result

    monkeypatch.setattr(build_preview, "inventory", race)
    with pytest.raises(OSError):
        locked_manifest(root)
    assert calls >= 1


def test_manifest_busy_and_timeout_release(candidate):
    root, _ = candidate
    with build_preview.profile(root) as debug, build_preview.cargo_locks(debug):
        with pytest.raises(BlockingIOError):
            locked_manifest(root)
    with pytest.raises(TimeoutError):
        locked_manifest(root, timeout=0)
    assert locked_manifest(root)["count"] == 1


@pytest.mark.parametrize("bad", ["symlink", "ambiguous", "invalid", "missing"])
def test_manifest_invalid_evidence(candidate, bad):
    root, path = candidate
    fp = path.parent.parent / "fingerprint"
    evidence = fp / "test-lib-vis_gateway_server.json"
    if bad == "symlink":
        (path.parent / "link").symlink_to(path)
    elif bad == "ambiguous":
        (fp / "other.json").touch()
    elif bad == "invalid":
        evidence.write_bytes(b"not JSON")
    else:
        fp.rename(root / "missing")
    with pytest.raises(OSError):
        locked_manifest(root)


def test_counts_only_last_links_and_never_touches_files(tree):
    root, cache, out = tree
    inc = put(cache / "query-cache.bin")
    obj = put(out / "server.a.rcgu.o")
    shared = put(cache / "b.o")
    os.link(cache / "b.o", out / "server.b.rcgu.o")
    os.link(cache / "b.o", cache / "other.o")
    external = put(cache / "c.o")
    os.link(cache / "c.o", root / "outside")
    for path in (
        cache / "x.lock",
        out / "vis",
        out / "x.o",
        root / "target/debug/vis-agent",
    ):
        put(path)
    executable = cache / "exec.o"
    put(executable)
    executable.chmod(0o700)
    before = snapshot(root)
    result = preview(root)
    assert result["allowed"] is False
    assert result["incremental_only"] == inc
    assert result["objects_only"] == obj
    assert result["shared"] == shared
    assert result["external_links"] == external
    assert result["combined"] == inc + obj + shared
    assert snapshot(root) == before


@pytest.mark.parametrize(
    "name",
    [
        "Cargo.toml",
        "target/CACHEDIR.TAG",
        "crates/gateway/vis-gateway-server/Cargo.toml",
    ],
)
def test_missing_or_invalid_identity(tree, name):
    root, _, _ = tree
    path = root / name
    path.unlink()
    with pytest.raises(OSError):
        preview(root)
    path.write_bytes(b"not a marker")
    with pytest.raises(OSError):
        preview(root)


@pytest.mark.parametrize(
    "name",
    [
        "target",
        "target/debug",
        "target/CACHEDIR.TAG",
        "target/debug/incremental",
        "Cargo.toml",
    ],
)
def test_no_symlinks(tree, name):
    root, _, _ = tree
    path = root / name
    path.rename(root / "original")
    path.symlink_to(root / "original")
    with pytest.raises(OSError):
        preview(root)


def test_special_file_and_nested_link(tree):
    root, cache, out = tree
    os.mkfifo(cache / "pipe.bin")
    with pytest.raises(OSError):
        preview(root)
    (cache / "pipe.bin").unlink()
    (out / "alias.rcgu.o").symlink_to(root / "Cargo.toml")
    with pytest.raises(OSError):
        preview(root)


def test_ancestor_swap_before_open(tree, monkeypatch):
    root, _, _ = tree
    parent = root / "parent"
    parent.mkdir()
    repo = parent / "repo"
    repo.mkdir()
    for name in ("Cargo.toml", "crates", "target"):
        (root / name).rename(repo / name)
    original = os.open

    def swap(name, *args, **kwargs):
        if name in (repo, "parent"):
            parent.rename(root / "moved")
            parent.symlink_to(root / "moved")
        return original(name, *args, **kwargs)

    with monkeypatch.context() as patch:
        patch.setattr(os, "open", swap)
        with pytest.raises(OSError):
            preview(repo)
    assert parent.is_symlink()


def test_swap_during_walk(tree, monkeypatch):
    root, cache, _ = tree
    original = os.scandir

    def swap(fd):
        if os.path.samestat(os.fstat(fd), cache.stat()):
            cache.rename(root / "old")
            cache.mkdir()
        return original(fd)

    with monkeypatch.context() as patch:
        patch.setattr(os, "scandir", swap)
        with pytest.raises(OSError):
            preview(root)


def test_deadline_and_unreadable(tree, monkeypatch):
    root, _, _ = tree
    with pytest.raises(TimeoutError):
        preview(root, timeout=0)

    def deny(fd):
        raise PermissionError

    with monkeypatch.context() as patch:
        patch.setattr(os, "scandir", deny)
        with pytest.raises(PermissionError):
            preview(root)
