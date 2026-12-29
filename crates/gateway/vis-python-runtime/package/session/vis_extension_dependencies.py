"""Prepare private dependency artifacts for an installed extension."""

from __future__ import annotations

import csv
import os
import platform
import re
import shutil
import subprocess
import sys
import sysconfig
import tempfile
from importlib.util import find_spec
from pathlib import Path, PurePosixPath
from urllib.parse import urlsplit

TYPE_CHECKING = False
if TYPE_CHECKING:
    from blockether.vis import _types_generated as _types

MAX_SOURCE = 1024 * 1024
LOCK = "requirements.lock"
WHEELS = "wheelhouse"
INDEX = "wheel-index"
LOCK_ROW = re.compile(
    r"[A-Za-z0-9][A-Za-z0-9_.-]*==[A-Za-z0-9][A-Za-z0-9._+!-]*"
    r"(?:[ \t]+--hash=sha256:[a-f0-9]{64})+",
    re.ASCII,
)


class Fault(Exception):
    def __init__(self, code: str, message: str) -> None:
        super().__init__(message)
        self.code = code


def existing(path: str | Path) -> Path:
    """Resolve a path that must exist, also in a Windows LPAC jail."""
    path = Path(path)
    try:
        return path.resolve(strict=True)
    except PermissionError:
        # LPAC refuses the final path of a handle, also in a granted root.
        resolved = path.resolve()
        if not resolved.exists():
            raise FileNotFoundError(2, "The path does not exist.", str(path)) from None
        return resolved


def index_url(file: Path) -> str:
    if file.is_symlink() or not file.is_file():
        raise Fault(
            "invalid-index", f"Use a regular {INDEX} file inside the extension."
        )
    with file.open("rb") as stream:
        data = stream.read(4097)
    try:
        url = data.decode("ascii").strip()
        parts = urlsplit(url)
        if (
            len(data) <= 4096
            and re.fullmatch(r"https://[A-Za-z0-9._~:/%+\-]+/", url)
            and parts.hostname
            and parts.port != 0
        ):
            return url
    except ValueError:
        pass
    raise Fault(
        "invalid-index", f"Put one HTTPS index URL without credentials in {INDEX}."
    )


def dependency_inputs(root: str | Path) -> tuple[list[str], list[str], str | None]:
    root = existing(root)
    lock = root / LOCK
    wheels = root / WHEELS
    index = root / INDEX
    remote = os.path.lexists(index)
    local = os.path.lexists(wheels)
    if not os.path.lexists(lock) and not local and not remote:
        return [], [], None
    if lock.is_symlink() or not lock.is_file() or local == remote:
        raise Fault(
            "invalid-lock",
            f"Supply {LOCK} with either {WHEELS}/ or {INDEX}, without links.",
        )
    with lock.open("rb") as stream:
        data = stream.read(MAX_SOURCE + 1)
    if len(data) > MAX_SOURCE:
        raise Fault("invalid-lock", f"Reduce {LOCK} to 1 MiB or less.")
    try:
        text = data.decode("utf-8").replace("\r\n", "\n").replace("\\\n", "")
    except UnicodeError as error:
        raise Fault("invalid-lock", f"Save {LOCK} as UTF-8.") from error
    rows = [
        line.strip()
        for line in text.splitlines()
        if line.strip() and not line.lstrip().startswith("#")
    ]
    if not rows or any(not LOCK_ROW.fullmatch(row) for row in rows):
        raise Fault(
            "invalid-lock", f"Use only name==version and SHA-256 hashes in {LOCK}."
        )
    if remote:
        return [LOCK, INDEX], rows, index_url(index)
    if wheels.is_symlink() or not wheels.is_dir():
        raise Fault("invalid-lock", f"Use a regular {WHEELS}/ directory without links.")
    # Admit only flat wheel inputs; the host checks their size and copies them.
    paths = [LOCK]
    for wheel in wheels.iterdir():
        if len(paths) >= 4095:
            raise Fault("invalid-lock", f"Use at most 4094 wheels in {WHEELS}/.")
        if wheel.is_symlink() or not wheel.is_file() or wheel.suffix != ".whl":
            raise Fault("invalid-lock", f"Add only regular .whl files to {WHEELS}/.")
        paths.append(f"{WHEELS}/{wheel.name}")
    if len(paths) == 1:
        raise Fault("invalid-lock", f"Add the locked wheels to {WHEELS}/.")
    return sorted(paths), rows, None


def dependency_site() -> str:
    """Keep wheels tied to the ABI, OS and architecture that their pip selected."""
    version = sys.version_info
    abi = f"cp{version.major}{version.minor}"
    if sysconfig.get_config_var("Py_GIL_DISABLED"):
        abi += "t"
    # On Windows, machine() can report the host arch for emulated Python.
    host = (
        sysconfig.get_platform()
        if os.name == "nt"
        else f"{sys.platform}-{platform.machine()}"
    )
    host = re.sub(r"[^a-z0-9._-]", "-", host.lower())
    return f"deps-{abi}-{host}"


def prune_records(site: Path, dropped: list[str]) -> None:
    """Keep hashes only for what the import artifact ships."""
    removed = {path.removeprefix(site.name + "/") for path in dropped}
    for record in site.glob("*.dist-info/RECORD"):
        if not record.is_file():
            continue
        with record.open(encoding="utf-8", newline="") as stream:
            rows = list(csv.reader(stream))
        kept = []
        for row in rows:
            # pip records wrappers relative to its temporary site directory,
            # for example ../../bin/tool or ../../Scripts/tool.exe.
            if row:
                parts = PurePosixPath(row[0]).parts
                root = next((part for part in parts if part != ".."), None)
                if root in ("bin", "Scripts") or row[0] in removed:
                    continue
            kept.append(row)
        if kept != rows:
            with record.open("w", encoding="utf-8", newline="") as stream:
                csv.writer(stream, lineterminator="\n").writerows(kept)


def prepare_dependencies(
    request: _types.RuntimeProtocolPrepareRequest,
) -> _types.RuntimeProtocolPrepareReply:
    snapshot = existing(request["snapshot"])
    _, rows, index = dependency_inputs(snapshot)
    if not rows:
        return {"ok": True, "prepared": {}, "artifacts": []}
    site = dependency_site()
    target = existing(request["out_dir"]) / site
    cache = existing(request["cache_dir"])
    dropped: list[str] = []
    with tempfile.TemporaryDirectory(dir=cache) as work:
        # Do not read user configuration, inherited index settings or a shared cache.
        environment = {
            key: os.environ[key]
            for key in ("SYSTEMROOT", "WINDIR")
            if key in os.environ
        }
        environment.update(
            TMPDIR=work,
            TEMP=work,
            TMP=work,
            HOME=work,
            USERPROFILE=work,
            PIP_CONFIG_FILE=os.devnull,
        )
        if index:
            proxy = os.environ.get("HTTPS_PROXY")
            ca = os.environ.get("SSL_CERT_FILE")
            if not proxy or not ca:
                raise Fault(
                    "wheel-network",
                    "The install policy did not grant proxy or CA access. Supply a local wheelhouse.",
                )
            environment["HTTPS_PROXY"] = proxy
            sources = ["--index-url", index, "--cert", ca]
        else:
            sources = ["--no-index", "--find-links", str(snapshot / WHEELS)]
        if find_spec("pip") is None:
            raise Fault(
                "pip-missing",
                "Install pip for the selected Python (for example, python3-pip).",
            )
        lock = Path(work) / "requirements.txt"
        lock.write_text("\n".join(rows) + "\n", encoding="utf-8")
        target.mkdir()
        try:
            subprocess.run(
                [
                    sys.executable,
                    "-I",
                    "-B",
                    "-m",
                    "pip",
                    "--disable-pip-version-check",
                    "install",
                    *sources,
                    "--no-input",
                    "--no-cache-dir",
                    "--no-compile",
                    "--retries",
                    "0",
                    "--only-binary=:all:",
                    "--require-hashes",
                    "--no-deps",
                    "--ignore-installed",
                    "--requirement",
                    str(lock),
                    "--target",
                    str(target),
                ],
                env=environment,
                cwd=work,
                stdin=subprocess.DEVNULL,
                stdout=sys.stderr,
                check=True,
                timeout=90,
            )
            # pip can generate command wrappers with the install interpreter path.
            # This artifact supplies imports, not executables or site hooks.
            for name in ("bin", "Scripts"):
                scripts = target / name
                if scripts.is_dir() and not scripts.is_symlink():
                    shutil.rmtree(scripts)
            for path in target.rglob("*"):
                name = path.name.lower()
                if path.is_symlink() or name.endswith(".egg-link"):
                    raise Fault(
                        "invalid-wheel", "Use wheels without links or .egg-link files."
                    )
                if name.endswith(".pth") and path.is_file():
                    path.unlink()
                    dropped.append(path.relative_to(target.parent).as_posix())
            prune_records(target, dropped)
        except (OSError, subprocess.SubprocessError) as error:
            if index:
                raise Fault(
                    "wheel-install",
                    "Could not install locked wheels. Check the index, install network policy, CA, "
                    "and wheel hashes. Or supply a local wheelhouse.",
                ) from error
            raise Fault(
                "wheel-install",
                "Supply compatible wheels with the hashes in requirements.lock.",
            ) from error
    result: _types.RuntimeProtocolPrepareReply = {
        "ok": True,
        "prepared": {"site": site},
        "artifacts": [site],
    }
    if dropped:
        result["dropped_files"] = sorted(dropped)
    return result


def activate_dependencies(request: _types.RuntimeProtocolBindRequest) -> None:
    prepared = request.get("prepared", {})
    root = existing(request["package_dir"])
    if prepared == {} and not (root / LOCK).exists():
        return
    name = dependency_site()
    if prepared != {"site": name}:
        raise Fault("invalid-artifact", "Prepare the extension package again.")
    site = root / name
    if site.is_symlink() or not site.is_dir():
        raise Fault("invalid-artifact", "Restore the prepared dependency artifact.")
    # The worker keeps all admitted import roots until it stops.
    sys.path.insert(0, str(site))
