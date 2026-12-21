"""Exercise the preview only in disposable workspaces."""

import os

import build_preview
import pytest
from build_preview import LOCKS, locked_manifest, preview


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
    return path.stat().st_blocks * 512


@pytest.fixture
def candidate(tree):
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
