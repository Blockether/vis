"""Exercise the preview only in disposable workspaces."""

import os
import time
from contextlib import ExitStack, contextmanager

import build_policy
import build_preview
import pytest
from build_preview import LOCKS, locked_manifest, opened, preview, require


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
    """One-shot experiment. Only unlink files created here, never a caller's paths."""
    root, retained = candidate
    out = retained.parent
    stage = root / "private-stage"
    stage.mkdir(mode=0o700)
    removed = []
    with ExitStack() as stack:
        # Retain the actual inodes until the trial ends, even after unlink.
        owned = {}
        for suffix in ("one", "two"):
            path = out / retained.name.replace(".abc.", f".{suffix}.")
            with path.open("xb") as handle:
                handle.write(os.urandom(4096))
            os.utime(path, ns=(1, 1))
            owned[path.name] = None
        plan = locked_manifest(root)
        for name in owned:
            owned[name] = stack.enter_context((out / name).open("rb")).fileno()
        key = out.parent.name
        expected = {
            name: build_preview.identity(os.fstat(fd)) for name, fd in owned.items()
        }
        selected = tuple(
            str((out / name).relative_to(root / "target")) for name in owned
        )
        require(
            set(selected) <= {row["path"] for row in plan["files"]}, "missing candidate"
        )
        stage_fd = stack.enter_context(opened(None, stage, ancestor=True))
        output = stack.enter_context(opened(None, out, ancestor=True))
        spent = False

        def fake_publish(notice, *, ping):
            assert ping == "all" and "2 vis-gateway-server" in notice
            return 42

        def apply(selection, publish=fake_publish):
            nonlocal spent
            require(not spent and selection == selected, "changed or spent selection")
            spent = True
            try:
                with build_policy.announced(
                    plan, selection, publish, apply.report
                ) as deleted:
                    execute(deleted)
            finally:
                removed.extend(os.path.basename(p) for p in apply.report["removed"])

        apply.report = {}

        def execute(deleted):
            with (
                build_preview.profile(root) as debug,
                build_preview.cargo_locks(debug) as verify,
            ):
                with (
                    opened(debug, "build") as build,
                    opened(build, build_preview.SERVER) as server,
                ):
                    run(server, verify, deleted)

        def run(server, verify, deleted):
            deadline = time.monotonic() + 10
            before, _ = build_preview.inventory(server, deadline)
            require(
                build_preview.inventory_digest(before) == plan["inventory_sha256"],
                "stale plan",
            )
            with (
                opened(server, key) as unit,
                opened(unit, "out", ancestor=True) as current,
            ):
                require(
                    os.path.samestat(os.fstat(output), os.fstat(current)),
                    "changed output",
                )
                for name, fd in owned.items():
                    # Intentionally rescan for each of the two synthetic files.
                    require(
                        build_preview.inventory(server, deadline)[0] == before,
                        "changed inventory",
                    )
                    require(not os.listdir(stage_fd), "occupied stage")
                    source = os.stat(name, dir_fd=output, follow_symlinks=False)
                    require(
                        build_preview.identity(source) == expected[name],
                        "changed source",
                    )
                    lock, lock_fd = verify()
                    control = root / "target/debug" / lock, lock_fd
                    build_policy.check_object(out / name, source, fd, control, deadline)
                    require(
                        build_preview.identity(
                            os.stat(name, dir_fd=output, follow_symlinks=False)
                        )
                        == expected[name],
                        "changed during probe",
                    )
                    verify()
                    relative = str((out / name).relative_to(root / "target"))
                    try:
                        os.rename(name, name, src_dir_fd=output, dst_dir_fd=stage_fd)
                        staged = os.stat(name, dir_fd=stage_fd, follow_symlinks=False)
                        require(
                            os.path.samestat(staged, os.fstat(fd)), "wrong staged inode"
                        )
                        require(
                            build_preview.identity(staged)[3:] == expected[name][3:],
                            "changed staged file",
                        )
                        build_policy.check_object(
                            stage / name, staged, fd, control, deadline
                        )
                        require(
                            build_preview.identity(
                                os.stat(name, dir_fd=stage_fd, follow_symlinks=False)
                            )
                            == build_preview.identity(staged),
                            "changed during probe",
                        )
                        verify()
                        os.unlink(name, dir_fd=stage_fd)
                        deleted.append(relative)
                    except BaseException:
                        if not os.listdir(stage_fd):
                            # Interrupted after unlink or before rename.
                            if os.fstat(fd).st_nlink == 0 and relative not in deleted:
                                deleted.append(relative)
                            raise
                        apply.report["stage"] = name
                        # Restore without replacing a concurrent writer's entry.
                        # A failed restore leaves the object in private staging.
                        try:
                            os.link(
                                name,
                                name,
                                src_dir_fd=stage_fd,
                                dst_dir_fd=output,
                                follow_symlinks=False,
                            )
                        except OSError as error:
                            raise OSError(f"{name} retained in stage") from error
                        # Never unlink a second time on the error path.
                        raise
                    require(os.fstat(fd).st_nlink == 0, "unexpected surviving link")
                    del before[key, "out", name]
                    before[key, "out"] = build_preview.identity(os.fstat(output))
                require(
                    build_preview.inventory(server, deadline)[0] == before,
                    "unexpected change",
                )

        yield root, out, stage, selected, apply, removed


@pytest.mark.parametrize("receipt", [None, False, True, 0, -1])
def test_failed_publication(removal_trial, receipt):
    root, _, _, selected, apply, removed = removal_trial
    before = snapshot(root)
    with pytest.raises(OSError, match="publication failed"):
        apply(selected, lambda notice, ping: receipt)
    assert snapshot(root) == before and not removed
    assert apply.report["failure"] and apply.report["estimated_removed_bytes"] == 0


def test_publication_precedes_validation(removal_trial):
    root, _, _, selected, apply, removed = removal_trial

    def publish(notice, *, ping):
        assert ping == "all" and "manifest SHA256" in notice
        (root / "target" / selected[1]).write_bytes(b"changed during announcement")
        return 9

    with pytest.raises(OSError, match="stale plan"):
        apply(selected, publish)
    assert not removed and apply.report["entry"] == 9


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
    assert apply.report["entry"] == 42 and not apply.report["skipped"]
    assert apply.report["measured_reclaimed_bytes"] is None
    after = snapshot(root)
    assert before.keys() - after.keys() == {root / "target" / name for name in selected}
    assert not list(stage.iterdir())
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
    original = os.rename

    def swap(name, *args, **kwargs):
        original(out / name, root / "saved")
        (out / name).write_bytes(b"replacement")
        original(name, *args, **kwargs)
        if collision:
            (out / name).write_bytes(b"newer")

    with monkeypatch.context() as patch:
        patch.setattr(os, "rename", swap)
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
        assert (stage / name).samefile(out / name)


@pytest.mark.parametrize("recorded", [False, True])
def test_interrupted_accounting(removal_trial, monkeypatch, recorded):
    _, _, _, selected, apply, removed = removal_trial
    announce = build_policy.announced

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
    def inject(plan, selection, publish, report):
        with announce(plan, selection, publish, report):
            report["removed"] = Interrupted()
            yield report["removed"]

    monkeypatch.setattr(build_policy, "announced", inject)
    with pytest.raises(KeyboardInterrupt):
        apply(selected)
    assert removed == [os.path.basename(selected[0])]
    assert selected[0] not in apply.report["skipped"]


@pytest.mark.parametrize("after", ["rename", "unlink"])
def test_interrupt_after_move(removal_trial, monkeypatch, after):
    root, _, stage, selected, apply, removed = removal_trial
    original = getattr(os, after)

    def interrupt(*args, **kwargs):
        original(*args, **kwargs)
        raise KeyboardInterrupt

    with monkeypatch.context() as patch:
        patch.setattr(os, after, interrupt)
        with pytest.raises(KeyboardInterrupt):
            apply(selected)
    assert apply.report["failure"] == "KeyboardInterrupt"
    assert (root / "target" / selected[1]).exists()
    if after == "rename":
        assert not removed and (root / "target" / selected[0]).exists()
        assert list(stage.iterdir())
    else:
        assert removed == [os.path.basename(selected[0])]


def test_rollback_does_not_unlink_replacement(removal_trial, monkeypatch):
    _, out, stage, selected, apply, _ = removal_trial
    original = os.link

    def replace(name, *args, **kwargs):
        original(name, *args, **kwargs)
        (stage / name).rename(stage / "saved")
        (stage / name).write_bytes(b"new")

    def reject(path, *args):
        if path.parent == stage:
            raise OSError("abort")

    with monkeypatch.context() as patch:
        patch.setattr(os, "link", replace)
        patch.setattr(build_policy, "check_object", reject)
        with pytest.raises(OSError, match="abort"):
            apply(selected)
    name = os.path.basename(selected[0])
    assert (stage / name).read_bytes() == b"new"
    assert (out / name).samefile(stage / "saved")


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
    assert (stage / os.path.basename(selected[1])).exists()
    assert apply.report["stage"] == os.path.basename(selected[1])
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
