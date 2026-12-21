"""Exercise the preview only in disposable workspaces."""

import os

import pytest
from build_preview import preview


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
    before = {p: p.lstat() for p in root.rglob("*")}
    result = preview(root)
    assert result["allowed"] is False
    assert result["incremental_only"] == inc
    assert result["objects_only"] == obj
    assert result["shared"] == shared
    assert result["external_links"] == external
    assert result["combined"] == inc + obj + shared
    assert {p: p.lstat() for p in root.rglob("*")} == before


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
