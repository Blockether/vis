"""Probe Cargo's advisory locks on disposable data only. Never authorize cleanup."""

import os
import shutil
import signal
import subprocess
import time
from contextlib import ExitStack, contextmanager
from pathlib import Path

import pytest
from build_preview import opened, require

fcntl = pytest.importorskip("fcntl")
LOCKS = (".cargo-build-lock", ".cargo-lock", ".cargo-artifact-lock")


@contextmanager
def hold(debug):
    """Try the complete lock set without creating files or waiting for writers."""
    require(debug.is_absolute() and ".." not in debug.parts, "invalid path")
    with ExitStack() as stack:
        parent = None
        chain = []
        for part in debug.parts:
            ancestor = parent
            parent = stack.enter_context(opened(parent, part, ancestor=True))
            chain.append((ancestor, part, parent))
        held = {}
        for name in LOCKS:
            fd = stack.enter_context(opened(parent, name, False))
            info = os.fstat(fd)
            require(info.st_nlink == 1 and not info.st_size, "ambiguous lock")
            fcntl.flock(fd, fcntl.LOCK_EX | fcntl.LOCK_NB)
            held[name] = info

        def verify():
            for ancestor, part, child in chain:
                current = os.stat(part, dir_fd=ancestor, follow_symlinks=False)
                require(os.path.samestat(current, os.fstat(child)), "moved profile")
            for name, info in held.items():
                now = os.stat(name, dir_fd=parent, follow_symlinks=False)
                require(
                    os.path.samestat(info, now) and now.st_nlink == 1, "replaced lock"
                )

        verify()
        yield verify
        verify()


@pytest.fixture
def locks(tmp_path):
    debug = tmp_path.resolve() / "debug"
    debug.mkdir()
    for name in LOCKS:
        (debug / name).touch()
    return debug


@pytest.mark.parametrize("name", LOCKS)
def test_busy_releases_partial_set(locks, name):
    with (locks / name).open("rb") as busy:
        fcntl.flock(busy, fcntl.LOCK_EX | fcntl.LOCK_NB)
        with pytest.raises(BlockingIOError), hold(locks):
            pytest.fail("entered while busy")
    with hold(locks):
        with pytest.raises(BlockingIOError), hold(locks):
            pytest.fail("second holder entered")


@pytest.mark.parametrize("kind", ["missing", "symlink", "hardlink", "fifo"])
def test_ambiguous_lock(locks, kind):
    path = locks / LOCKS[-1]
    path.rename(locks / "original")
    if kind == "symlink":
        path.symlink_to(locks / "original")
    elif kind == "hardlink":
        os.link(locks / "original", path)
    elif kind == "fifo":
        os.mkfifo(path)
    with pytest.raises(OSError), hold(locks):
        pytest.fail("accepted ambiguous state")
    if kind == "missing":
        assert not path.exists()


def test_replacement_during_hold(locks):
    with pytest.raises(OSError), hold(locks) as verify:
        path = locks / LOCKS[0]
        path.rename(locks / "old")
        path.touch()
        verify()
        pytest.fail("missed replacement")


def test_profile_redirect_to_original(locks):
    with hold(locks) as verify:
        original = locks.with_name("moved")
        locks.rename(original)
        locks.symlink_to(original)
        try:
            with pytest.raises(OSError):
                verify()
        finally:
            locks.unlink()
            original.rename(locks)


def test_writer_ignoring_locks_is_not_excluded(locks):
    with hold(locks):
        # A writer need not consult Cargo. These locks are not a maintenance gate.
        (locks / "direct-write").write_bytes(b"outside Cargo")


BUILD_SCRIPT = """
fn main() {
    println!("cargo::rerun-if-changed=input");
    std::fs::write("entered", "yes").unwrap();
    for _ in 0..500 {
        if std::path::Path::new("resume").exists() { return; }
        std::thread::sleep(std::time::Duration::from_millis(20));
    }
    panic!("test did not release build script");
}
"""


def exited(child):
    # Keep the group leader's PID reserved until cleanup, even if Cargo exits first.
    return (
        os.waitid(os.P_PID, child.pid, os.WEXITED | os.WNOHANG | os.WNOWAIT) is not None
    )


def wait_for(child, ready, log):
    deadline = time.monotonic() + 20
    while not ready():
        if (exited(child) or time.monotonic() >= deadline) and not ready():
            pytest.fail(log.read_text()[-800:])
        time.sleep(0.02)


@pytest.mark.parametrize("args", [("check",), ("build",), ("test", "--no-run")])
def test_real_cargo(tmp_path, args):
    """Start Cargo before and during the hold, using an unrelated offline crate."""
    if os.environ.get("VIS_TEST_CARGO_LOCKS") != "1":
        pytest.skip("opt in with VIS_TEST_CARGO_LOCKS=1 and pinned Cargo on PATH")
    cargo = shutil.which("cargo")
    if not cargo:
        pytest.skip("Cargo not on PATH")
    root = tmp_path.resolve()
    # Cargo discovers config from cwd, not --manifest-path. Trust only the
    # system root and a fresh CARGO_HOME, not the temporary path's ancestors.
    system = Path("/")
    if (
        system.stat().st_uid
        or system.stat().st_mode & 0o022
        or os.path.lexists("/.cargo")
    ):
        pytest.skip("requires a trusted system root without Cargo configuration")
    options = [
        "--offline",
        "--manifest-path",
        str(root / "Cargo.toml"),
        "--target-dir",
        str(root / "target"),
    ]
    env = {
        "PATH": os.environ["PATH"],
        "HOME": str(root),
        "CARGO_HOME": str(root / "home"),
        "RUSTUP_HOME": os.environ.get("RUSTUP_HOME", str(Path.home() / ".rustup")),
        "RUSTUP_TOOLCHAIN": "1.100.1",
        "LC_ALL": "C",
    }
    version = subprocess.run(
        [cargo, "-V"], env=env, cwd=system, capture_output=True, timeout=10
    )
    if not version.stdout.startswith(b"cargo 1.100.1 "):
        pytest.skip("requires installed Cargo 1.100.1")
    (root / "Cargo.toml").write_text(
        '[package]\nname="probe"\nversion="0.1.0"\nedition="2024"\n[workspace]\n'
    )
    (root / "src").mkdir()
    (root / "src/lib.rs").touch()
    (root / "build.rs").write_text(BUILD_SCRIPT)
    (root / "input").touch()
    entered = root / "entered"
    resume = root / "resume"
    debug = root / "target/debug"
    log = root / "cargo.log"
    # A config added after setup must not be read, even at the project root.
    (root / ".cargo").mkdir()
    (root / ".cargo/config.toml").write_text("invalid TOML [")
    cmd = [cargo, *args, *options]
    with log.open("wb") as output:

        @contextmanager
        def start(stream, command=cmd):
            child = subprocess.Popen(
                command,
                cwd=system,
                env=env,
                stderr=stream,
                stdout=stream,
                start_new_session=True,
            )
            try:
                yield child
            finally:
                try:
                    os.killpg(child.pid, signal.SIGKILL)
                except ProcessLookupError:
                    pass
                except PermissionError:
                    # Darwin can deny signals to a zombie-only group. After
                    # reaping the leader only probe for survivors; never signal.
                    if not exited(child):
                        raise
                    child.wait(timeout=5)
                    with pytest.raises(ProcessLookupError):
                        os.killpg(child.pid, 0)
                finally:
                    child.wait(timeout=5)

        with start(output) as first:
            try:
                wait_for(first, entered.exists, log)
                with pytest.raises(BlockingIOError), hold(debug):
                    pytest.fail("did not reject active Cargo")
            finally:
                resume.touch()
            wait_for(first, lambda: exited(first), log)
        assert first.returncode == 0, log.read_text()
        if args == ("check",):
            # A check-only tree may lack the artifact lock. Never invent it.
            if not (debug / LOCKS[-1]).exists():
                with pytest.raises(FileNotFoundError), hold(debug):
                    pytest.fail("entered without artifact lock")
                assert not (debug / LOCKS[-1]).exists()
                with start(output, [cargo, "build", *options]) as warm:
                    wait_for(warm, lambda: exited(warm), log)
                assert warm.returncode == 0, log.read_text()
        entered.rename(root / "first")
        (root / "input").write_text("changed")
        log = root / "contender.log"
        with log.open("xb") as contender, ExitStack() as children:
            with hold(debug) as verify:
                second = children.enter_context(start(contender))
                wait_for(
                    second,
                    lambda: (
                        "Blocking waiting for file lock on build directory"
                        in log.read_text()
                    ),
                    log,
                )
                verify()
                assert not entered.exists() and not exited(second)
            wait_for(second, lambda: exited(second), log)
        assert second.returncode == 0, log.read_text()
        assert entered.exists()
