"""Synthetic tests only. Never change the shared Cargo target."""

import os
from unittest.mock import Mock

import pytest
from build_space import GIB, measure, notification, pressure, summary


@pytest.mark.parametrize("limit,level", [(40, 1), (60, 2), (80, 3), (100, 4)])
def test_size_boundary(limit, level):
    for delta in (-1, 0, 1):
        assert pressure(limit * GIB + delta, None) == (level - (delta < 0), 0)


@pytest.mark.parametrize("limit,level,above", [(40, 2, 0), (20, 3, 2), (10, 4, 3)])
def test_free_boundary(limit, level, above):
    assert pressure(None, limit * GIB - 1) == (0, level)
    assert pressure(None, limit * GIB) == (0, level)
    assert pressure(None, limit * GIB + 1) == (0, above)


def test_missing_or_unreadable(tmp_path, monkeypatch):
    missing = measure(tmp_path)
    assert missing["target_bytes"] is None
    assert missing["volume_path"] == str(tmp_path)
    assert "FileNotFoundError" in missing["issues"][0]
    (tmp_path / "target").mkdir()
    with monkeypatch.context() as patch:
        patch.setattr(os, "scandir", Mock(side_effect=PermissionError))
        denied = measure(tmp_path)
    assert "PermissionError" in denied["issues"]
    assert denied["level"] != "normal"
    assert "Partial" in summary(denied)


def test_snapshot_and_links(tmp_path):
    target = tmp_path / "target"
    build = target / "debug" / "build"
    build.mkdir(parents=True)
    artifact = build / "binary"
    artifact.write_bytes(os.urandom(16384))
    os.link(artifact, build / "alias")
    (target / "loop").symlink_to(target)
    paths = [target, *target.rglob("*")]
    before = {p: p.lstat() for p in paths}
    result = measure(tmp_path)
    assert not result["issues"]
    assert result["target_bytes"] == sum(
        {s.st_ino: s.st_blocks * 512 for s in before.values()}.values()
    )
    assert (
        result["directories_bytes"]["target/debug/build"]
        == (build.stat().st_blocks + artifact.stat().st_blocks) * 512
    )
    assert {p: p.lstat() for p in [target, *target.rglob("*")]} == before


def test_target_symlink(tmp_path):
    (tmp_path / "target").symlink_to(tmp_path)
    result = measure(tmp_path)
    assert result["issues"] and result["target_bytes"] is None


def test_concurrent_removal(tmp_path, monkeypatch):
    folder = tmp_path / "target" / "changing"
    folder.mkdir(parents=True)
    original = os.open

    def race(name, *args, **kwargs):
        if name == "changing":
            folder.rmdir()
        return original(name, *args, **kwargs)

    with monkeypatch.context() as patch:
        patch.setattr(os, "open", race)
        result = measure(tmp_path)
    assert "FileNotFoundError" in result["issues"]
    assert result["available_bytes"] is not None


@pytest.mark.parametrize("elapsed,partial", [(9, False), (30, True)])
def test_default_scan_budget(tmp_path, monkeypatch, elapsed, partial):
    target = tmp_path / "target"
    target.mkdir()
    artifact = target / "artifact"
    artifact.write_bytes(b"x" * 16384)
    with monkeypatch.context() as patch:
        patch.setattr("build_space.time.monotonic", Mock(side_effect=[0, elapsed]))
        report = measure(tmp_path)
    assert ("scan timed out" in report["issues"]) == partial
    assert report["available_bytes"] is not None
    if not partial:
        blocks = target.stat().st_blocks + artifact.stat().st_blocks
        assert report["target_bytes"] == blocks * 512


def test_timeout_and_unavailable_volume(tmp_path, monkeypatch):
    (tmp_path / "target" / "debug").mkdir(parents=True)
    monkeypatch.setattr(os, "statvfs", Mock(side_effect=OSError))
    report = measure(tmp_path, timeout=0)
    assert report["level"] == "incomplete"
    assert report["issues"] == ["free space unknown", "scan timed out"]
    assert report["available_bytes"] is None


def test_pressure_transitions(tmp_path, monkeypatch):
    (tmp_path / "target").mkdir()
    disk = Mock(f_bavail=100, f_frsize=GIB)
    monkeypatch.setattr(os, "statvfs", lambda _: disk)
    state = Mock()
    saved = {}
    state.get = saved.get
    state.set = saved.__setitem__
    for free, silent in [
        (100, True),
        (39, False),
        (35, True),
        (8, False),
        (90, False),
        (91, True),
    ]:
        disk.f_bavail = free
        report = measure(tmp_path)
        if free == 8:
            assert report["level"] == "consider pausing heavy builds"
        assert notification(report, state).startswith("[SILENT]") == silent
