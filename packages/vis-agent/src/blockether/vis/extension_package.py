"""Extension manifest validation and trusted source installation APIs.

For building, distributing and installing packages, use the
[extension package guide](https://vis.blockether.com/extension-packages.html).
"""

from __future__ import annotations

import contextvars
import fcntl
import hashlib
import json
import os
import re
import shutil
import stat
import subprocess
import sys
import tempfile
import time
import tomllib
import uuid
from collections.abc import Iterable, Mapping
from email.message import Message
from http.client import HTTPException
from os import PathLike
from pathlib import Path
from typing import IO, TYPE_CHECKING, Literal, NotRequired, TypedDict, cast
from urllib.error import HTTPError, URLError
from urllib.parse import unquote, urlsplit
from urllib.request import HTTPRedirectHandler, Request, build_opener

try:
    from packaging.requirements import Requirement
    from packaging.specifiers import SpecifierSet
    from packaging.utils import canonicalize_name
    from packaging.version import Version
except ImportError:  # The engine's Python can lack packaging; pip vendors a copy.
    if TYPE_CHECKING:  # Type checkers see only the declared packaging dependency.
        raise
    from pip._vendor.packaging.requirements import Requirement
    from pip._vendor.packaging.specifiers import SpecifierSet
    from pip._vendor.packaging.utils import canonicalize_name
    from pip._vendor.packaging.version import Version

if TYPE_CHECKING:
    from ._types_generated import JSONValue

CATALOG = "https://vis.blockether.com"
CATEGORIES = ("tools", "providers", "workflows")
_Runtime = Literal["python", "babashka"]
_CONTRACT_FILE = "vis-extension.json"
LATEST = "latest"
# A sync can fetch several packages; a second start waits for it this long.
LOCK_WAIT_S = 300
MAX_METADATA = 128 * 1024
# The milliseconds of the slow steps of the package that one `sync` call handles now.
_steps: contextvars.ContextVar[dict[str, int] | None] = contextvars.ContextVar(
    "extension_package_steps", default=None
)
# The lock file of one `sync` call, its descriptor and the package that the call handles now.
_working: contextvars.ContextVar[tuple[Path, int, str] | None] = contextvars.ContextVar(
    "extension_package_working", default=None
)
# The `current` link that `sync` changed for the package that it handles now: the link
# target before and after. Empty when the link did not change.
_activation: contextvars.ContextVar[dict[str, str | None] | None] = (
    contextvars.ContextVar("extension_package_activation", default=None)
)
# The note of a lock file. The file is in the project folder: a reader repeats no other text.
_WORK = re.compile(r"[a-z0-9]+(?:-[a-z0-9]+)* (?:source|catalog|git)")
_EXCLUDED = {".git", ".venv", "venv", "__pycache__", "node_modules", ".DS_Store"}
# `.env*` holds secrets. `.venv-*` is an environment that Vis prepares for one interpreter.
_EXCLUDED_PREFIXES = (".env", ".venv-")


class _SkillMetadata(TypedDict):
    path: str
    settings: bool


class _Implementation(TypedDict):
    entry: str
    ns: NotRequired[str]


class _PackageIdentity(TypedDict):
    name: str
    version: str
    description: str
    category: str


class _SourceMetadata(_PackageIdentity):
    requires_python: str
    dependencies: list[str]
    source_paths: list[str]
    skills: list[_SkillMetadata]
    repository: NotRequired[str]


class _CatalogRelease(TypedDict):
    repository_url: str
    subdirectory: NotRequired[str]
    revision: str
    version: str
    name: str
    release_tag: NotRequired[str | None]
    prerelease: NotRequired[bool]


class _Receipt(TypedDict):
    name: str
    version: str
    repository_url: str
    subdirectory: str
    revision: str
    release_tag: NotRequired[str | None]
    previous: NotRequired[str | None]


class _VersionList(TypedDict):
    repository_url: str
    subdirectory: str
    installed: str | None
    latest: str | None
    update_available: bool
    releases: list[_CatalogRelease]


class _InstallResult(TypedDict):
    name: str
    repository: str | None
    subdirectory: str
    version: str
    path: NotRequired[str]
    mode: Literal["github", "source"]
    revision: str | None
    next: str
    declaration: NotRequired[dict[str, str]]
    implementation: NotRequired[_Implementation]
    save_state: NotRequired[_SaveState]


class _SyncedInstall(_InstallResult):
    status: str


class _SyncSpec(TypedDict):
    source: str
    subdirectory: str
    version: str | None
    revision: str | None


class _SyncRecord(TypedDict):
    spec: _SyncSpec
    target: str
    result: _InstallResult
    transaction: NotRequired[str]


class _SaveState(TypedDict):
    previous: _SyncRecord | None
    previous_target: str | None
    installed: NotRequired[_SyncRecord]


class _SavedRollback(TypedDict):
    name: str
    status: Literal["restored", "removed"]


class _PruneRow(TypedDict):
    name: str
    status: Literal["pruned", "would-prune", "failed"]
    version: NotRequired[str]
    path: NotRequired[str]
    bytes: NotRequired[int]
    error: NotRequired[str]


class _PrunedSnapshot(TypedDict):
    name: str
    status: Literal["pruned", "would-prune"]
    version: str
    path: str


class _SyncRow(TypedDict):
    name: str
    status: str
    timing: NotRequired[dict[str, int]]
    version: NotRequired[str]
    path: NotRequired[str]
    error: NotRequired[str]
    repository: NotRequired[str | None]
    subdirectory: NotRequired[str]
    mode: NotRequired[Literal["github", "source"]]
    revision: NotRequired[str | None]
    next: NotRequired[str]


def _relative(value: object) -> str:
    if not isinstance(value, str) or not value or "\\" in value or ":" in value:
        raise ValueError("Project paths must be relative portable paths")
    if len(value) > 512 or any(ord(c) < 32 or ord(c) == 127 for c in value):
        raise ValueError("Project paths are too long or contain control characters")
    if any(
        p in {"", ".", ".."} or p in _EXCLUDED or p.startswith(_EXCLUDED_PREFIXES)
        for p in value.split("/")
    ):
        raise ValueError("Project contains an unsafe or excluded path")
    return value


def _skill(entry: object) -> _SkillMetadata:
    """Normalize a skills entry: a directory, or a table with path and settings."""
    if isinstance(entry, str):
        return {"path": _relative(entry), "settings": True}
    if (
        not isinstance(entry, dict)
        or "path" not in entry
        or set(entry) - {"path", "settings"}
    ):
        raise ValueError("A skills table needs path and accepts only path and settings")
    settings = entry.get("settings", True)
    if not isinstance(settings, bool):
        raise ValueError("skills settings must be true or false")
    return {"path": _relative(entry["path"]), "settings": settings}


def project_subdirectory(value: object = "") -> str:
    """An empty value or dot selects the repository root. Otherwise, use a portable path."""
    return "" if value in ("", ".") else _relative(value)


def github_repository(value: object) -> str:
    """Accept a GitHub owner/repository slug or HTTPS repository URL, without credentials."""
    if not isinstance(value, str) or any(c.isspace() or ord(c) < 32 for c in value):
        raise ValueError("Use a GitHub owner/repository slug or HTTPS repository URL")
    parts = urlsplit(
        value if value.startswith("https://") else "https://github.com/" + value
    )
    path = parts.path.rstrip("/").removesuffix(".git")
    if (
        parts.scheme != "https"
        or parts.netloc != "github.com"
        or parts.query
        or parts.fragment
        or not re.fullmatch(
            r"/[A-Za-z0-9][A-Za-z0-9-]{0,38}/[A-Za-z0-9_.-]{1,100}", path
        )
        or path.rsplit("/", 1)[-1] in {".", ".."}
    ):
        raise ValueError(
            "Use a GitHub owner/repository slug or HTTPS repository URL; set the project folder separately"
        )
    return "https://github.com" + path.lower()


def github_source(value: object, subdirectory: object = None) -> tuple[str, str]:
    """Split one catalog identifier into a repository URL and its project folder.

    Accepts `owner/repository`, the Extension Center listing path
    `owner/repository/folder`, an HTTPS GitHub repository URL with an optional folder,
    and a listing URL such as
    `https://vis.blockether.com/extensions/owner/repository/folder`. If `subdirectory`
    is empty, the identifier sets the folder. If both name a folder, the two folders
    must agree.
    """
    if not isinstance(value, str):
        raise ValueError("Use a GitHub owner/repository slug or HTTPS repository URL")
    listing = CATALOG + "/extensions/"
    text = value
    if text.startswith(listing):
        text = "/".join(unquote(part) for part in text[len(listing) :].split("/"))
    prefix = "https://github.com/"
    if text.startswith("https://") and not text.startswith(prefix):
        github_repository(text)
    segments = (
        (text[len(prefix) :] if text.startswith(prefix) else text)
        .rstrip("/")
        .split("/")
    )
    repository = github_repository(prefix + "/".join(segments[:2]))
    folder = project_subdirectory("/".join(segments[2:]))
    if subdirectory:
        selected = project_subdirectory(subdirectory)
        if folder and selected != folder:
            raise ValueError(
                "Name the project folder once: in the source or with --subdirectory"
            )
        return repository, selected
    return repository, folder


def manifest_metadata(
    text: str, vis_version: str | None = None, python_version: str | None = None
) -> _SourceMetadata:
    """Parse and validate manifest metadata without importing publisher code.

    Args:
        text: Contents of `pyproject.toml`, at most 128 KiB when UTF-8 encoded.
        vis_version: If supplied, require the declared `vis-agent` dependency to
            accept this version.
        python_version: If supplied, check the `requires-python` constraint.

    Returns:
        A metadata dictionary containing normalized name and version, description,
        category, Python requirement, dependencies, source paths and skills. Each skill
        is a `path` and a `settings` flag; False keeps the skill out of settings.

    Raises:
        ValueError: Required metadata, dependency constraints or portable paths
            are invalid, or a supplied runtime version is incompatible.
    """
    if len(text.encode()) > MAX_METADATA:
        raise ValueError("pyproject.toml exceeds 128 KiB")
    try:
        data = tomllib.loads(text)
        project = data["project"]
        vis = data["tool"]["vis"]
        name = project["name"]
        version = project["version"]
        description = project["description"]
        dependencies = project["dependencies"]
        requires_python = project["requires-python"]
        category = vis["category"]
        if not re.fullmatch(r"[A-Za-z0-9](?:[A-Za-z0-9._-]{0,98}[A-Za-z0-9])?", name):
            raise ValueError("Invalid package name")
        version = str(Version(version))
        if len(version) > 80:
            raise ValueError("Package version is too long")
        if not isinstance(description, str) or not 1 <= len(description) <= 240:
            raise ValueError("Description must contain 1–240 characters")
        if not isinstance(requires_python, str) or not requires_python:
            raise ValueError("Declare requires-python")
        python_spec = SpecifierSet(requires_python)
        if python_version and not python_spec.contains(python_version):
            raise ValueError("Package requires a different Python version")
        if not isinstance(dependencies, list) or len(dependencies) > 128:
            raise ValueError("dependencies must be a list of at most 128 requirements")
        requirements = [Requirement(item) for item in dependencies]
        sdk = [r for r in requirements if canonicalize_name(r.name) == "vis-agent"]
        if not sdk or any(r.url or r.marker or r.extras for r in sdk):
            raise ValueError("Declare an unconditional vis-agent version requirement")
        if vis_version and any(not r.specifier.contains(vis_version) for r in sdk):
            raise ValueError(
                "Package requires a different Vis version; update Vis first"
            )
        if category not in CATEGORIES:
            raise ValueError("category must be providers, tools or workflows")
        if set(vis) - {"category", "source_paths", "skills"}:
            raise ValueError("tool.vis accepts category, source_paths and skills")
        paths = vis.get("source_paths", [])
        if not isinstance(paths, list) or len(paths) > 16:
            raise ValueError("source_paths must be a list of at most 16 directories")
        paths = [_relative(p) for p in paths]
        skills = vis.get("skills", [])
        if not isinstance(skills, list) or len(skills) > 64:
            raise ValueError("skills must be a list of at most 64 skill directories")
        skills = [_skill(entry) for entry in skills]
        if len({skill["path"] for skill in skills}) != len(skills):
            raise ValueError("skills must not repeat a directory")
        return {
            "name": canonicalize_name(name),
            "version": version,
            "description": description,
            "category": category,
            "requires_python": requires_python,
            "dependencies": dependencies,
            "source_paths": paths,
            "skills": skills,
        }
    except (KeyError, TypeError, AttributeError) as exc:
        raise ValueError(
            "Declare project name, version, description, requires-python, dependencies and tool.vis.category"
        ) from exc


def inspect_source(
    directory: str | PathLike[str],
    vis_version: str | None = None,
    python_version: str | None = None,
) -> _SourceMetadata:
    """Inspect a local project without importing or executing its Python code.

    Args:
        directory: Existing folder containing `pyproject.toml` and `extension.py`.
        vis_version: Optional Vis version to check against its SDK requirement.
        python_version: Optional Python version to check for compatibility.

    Returns:
        Validated metadata, including source information. Managed installations
        keep their GitHub identity. They do not become anonymous local paths.

    Raises:
        OSError: A path is missing or unreadable.
        ValueError: The manifest or project layout is invalid or incompatible.
    """
    directory = Path(directory).resolve(strict=True)
    for name in ("pyproject.toml", "extension.py"):
        file = directory / name
        if not file.is_file():
            raise ValueError(f"Project needs {name} in the selected folder")
        if not file.resolve().is_relative_to(directory):
            raise ValueError(f"{name} must stay inside the project")
    metadata = manifest_metadata(
        (directory / "pyproject.toml").read_text(encoding="utf-8"),
        vis_version,
        python_version,
    )
    for path in metadata["source_paths"]:
        resolved = (directory / path).resolve(strict=True)
        if not resolved.is_relative_to(directory) or not resolved.is_dir():
            raise ValueError("source_paths must be directories inside the project")
    _inspect_skills(directory, metadata["skills"])
    container = directory.parent
    if container.name == metadata["name"] and directory.name == metadata["version"]:
        active = container / "current"
        if active.is_symlink() and active.resolve() == directory:
            _, record = _managed(container.parent, metadata["name"])
            metadata["repository"] = github_repository(record["repository_url"])[
                len("https://github.com/") :
            ].lower()
    return metadata


def _inspect_skills(directory: Path, skills: list[_SkillMetadata]) -> None:
    if len({entry["path"] for entry in skills}) != len(skills):
        raise ValueError("skills must not repeat a directory")
    for path in (entry["path"] for entry in skills):
        skill = directory / path
        if not skill.is_dir() or not (skill / "SKILL.md").is_file():
            raise ValueError(
                f"skills entry {path!r} needs a directory containing SKILL.md"
            )
        for resource in [skill, *skill.rglob("*")]:
            if not resource.resolve().is_relative_to(directory):
                raise ValueError(
                    "skills and their resources must stay inside the project"
                )
            _relative(resource.relative_to(directory).as_posix())


def _runtime_id(runtime: str) -> _Runtime:
    if runtime not in ("python", "babashka"):
        raise ValueError("Runtime must be python or babashka")
    return cast(_Runtime, runtime)


def _project_file(directory: Path, name: str) -> Path:
    file = directory / name
    if not file.resolve().is_relative_to(directory) or not file.is_file():
        raise ValueError(f"Project needs a regular file inside the project at {name}")
    return file


def _select_implementation(
    directory: Path, runtime: _Runtime
) -> tuple[_Implementation, dict | None]:
    file = directory / _CONTRACT_FILE
    if runtime == "python" and not os.path.lexists(file):
        # Extensions made before the shared contract can still run in Python.
        _project_file(directory, "extension.py")
        return {"entry": "extension.py"}, None
    _project_file(directory, _CONTRACT_FILE)
    with file.open("rb") as source:
        data = source.read(MAX_METADATA + 1)
    if len(data) > MAX_METADATA:
        raise ValueError(f"{_CONTRACT_FILE} exceeds 128 KiB")
    try:
        contract = json.loads(data.decode("utf-8"))
    except (ValueError, RecursionError) as exc:
        raise ValueError(f"{_CONTRACT_FILE} is not valid UTF-8 JSON") from exc
    from blockether.vis._contracts import problems

    try:
        errors = problems("extension", None, contract)
    except RecursionError as exc:
        raise ValueError(f"{_CONTRACT_FILE} has too many nested values") from exc
    if errors:
        raise ValueError(f"Invalid {_CONTRACT_FILE}: {errors[0]}")
    implementation = contract["implementations"][runtime]
    _project_file(directory, implementation["entry"])
    return implementation, contract


def select_implementation(
    directory: str | PathLike[str], runtime: str
) -> _Implementation:
    """Return the entry for one runtime without loading it or its dependencies."""
    implementation, _ = _select_implementation(
        Path(directory).resolve(strict=True), _runtime_id(runtime)
    )
    return implementation


def _inspect_install_source(
    source: Path, runtime: _Runtime | None, vis_version: str | None, python_version: str
) -> tuple[_PackageIdentity, _Implementation | None]:
    if runtime is None:
        return inspect_source(source, vis_version, python_version), None
    implementation, contract = _select_implementation(source, runtime)
    if contract is not None:
        _inspect_skills(source, [_skill(skill) for skill in contract.get("skills", [])])
    if runtime == "python":
        metadata = inspect_source(source, vis_version, python_version)
        if contract is not None and any(
            contract[key] != metadata[key]
            for key in ("name", "version", "description", "category")
        ):
            raise ValueError(f"{_CONTRACT_FILE} metadata must match pyproject.toml")
        return metadata, implementation
    assert contract is not None  # Only legacy Python packages can omit the contract.
    return {
        "name": contract["name"],
        "version": _version(contract["version"]),
        "description": contract["description"],
        "category": contract["category"],
    }, implementation


def _step(name: str, started: float) -> None:
    """Add the time since `started` to step `name` of the package that `sync` handles."""
    steps = _steps.get()
    if steps is not None:
        steps[name] = steps.get(name, 0) + round((time.monotonic() - started) * 1000)


def _note(lock: Path, fd: int, text: str) -> None:
    """Replace the text of the lock file that `fd` holds.

    A lock path that is a link, or a file with a second name, gets no text: the write
    would change a file that is not the lock.
    """
    try:
        status = os.fstat(fd)
        if (
            stat.S_ISREG(status.st_mode)
            and status.st_nlink == 1
            and os.path.samestat(status, os.lstat(lock))
        ):
            os.ftruncate(fd, 0)
            os.pwrite(fd, text.encode(), 0)
    except OSError:  # The note is advisory: an operation never fails for it.
        pass


def _report(step: str) -> None:
    """Write the package and the step that `sync` starts into the lock file that it holds.

    A sync or a load that waits for this one reads there what it waits for.
    """
    working = _working.get()
    if working is not None:
        lock, fd, name = working
        _note(lock, fd, f"{name} {step}")


def _git(*args: str | PathLike[str]) -> str:
    _report("git")
    started = time.monotonic()
    env = {
        **os.environ,
        "GIT_CONFIG_NOSYSTEM": "1",
        "GIT_CONFIG_GLOBAL": os.devnull,
        "GIT_TERMINAL_PROMPT": "0",
        "GIT_CONFIG_COUNT": "0",
    }
    # Do not inherit caller repository/worktree routing or external transport overrides.
    for key in (
        "GIT_DIR",
        "GIT_WORK_TREE",
        "GIT_INDEX_FILE",
        "GIT_OBJECT_DIRECTORY",
        "GIT_ALTERNATE_OBJECT_DIRECTORIES",
        "GIT_SSH",
        "GIT_SSH_COMMAND",
        "GIT_CONFIG_PARAMETERS",
    ):
        env.pop(key, None)
    try:
        return subprocess.run(
            [
                "git",
                "-c",
                "core.hooksPath=" + os.devnull,
                "-c",
                "credential.helper=",
                "-c",
                "protocol.file.allow=never",
                "-c",
                "protocol.ext.allow=never",
                *map(str, args),
            ],
            env=env,
            stdin=subprocess.DEVNULL,
            capture_output=True,
            text=True,
            check=True,
            timeout=120,
        ).stdout.strip()
    except FileNotFoundError as exc:
        raise ValueError("Install Git and make it available on PATH") from exc
    except subprocess.TimeoutExpired as exc:
        raise ValueError(
            "Could not fetch the GitHub repository or revision (no answer in 120 seconds);"
            " check the URL and connection"
        ) from exc
    except subprocess.CalledProcessError as exc:
        raise ValueError(
            f"Could not fetch the GitHub repository or revision (git exit {exc.returncode});"
            " check the URL and connection"
        ) from exc
    finally:
        _step("git_ms", started)
        _report("source")


def _checkout(repository: str, directory: Path, revision: str | None) -> str:
    _git("init", "--quiet", directory)
    _git(
        "-C",
        directory,
        "fetch",
        "--quiet",
        "--depth=1",
        "--",
        repository,
        revision or "HEAD",
    )
    _git("-C", directory, "checkout", "--quiet", "--detach", "FETCH_HEAD")
    actual = _git("-C", directory, "rev-parse", "HEAD")
    if revision and actual != revision:
        raise ValueError("Fetched revision does not match the reviewed commit")
    return actual


def _shared_source(
    cache: str | PathLike[str] | None,
    repository: str,
    subdirectory: str,
    revision: str | None,
) -> Path | None:
    """The folder of one fetched commit in the source cache of `sync`, or None.

    A full commit SHA names fixed bytes, so another project reuses the fetch without Git.
    """
    if not cache or revision is None or not re.fullmatch(r"[0-9a-f]{40}", revision):
        return None
    key = hashlib.sha256(
        "\n".join((repository.lower(), subdirectory, revision)).encode()
    ).hexdigest()[:32]
    return Path(cache).expanduser().resolve() / key


def _keep_source(cache: Path, selected: Path) -> None:
    """Copy a fetched folder into the source cache. The cache is optional: errors are ignored."""
    try:
        cache.parent.mkdir(parents=True, exist_ok=True)
        with tempfile.TemporaryDirectory(prefix=".staging-", dir=cache.parent) as stage:
            prepared = Path(stage) / "source"
            _copy_project(selected, prepared)
            os.rename(prepared, cache)
    except (OSError, ValueError):
        pass


def _release_record(
    cache: str | PathLike[str], repository: str, subdirectory: str, version: str
) -> Path:
    key = hashlib.sha256(
        "\n".join((repository.lower(), subdirectory, version)).encode()
    ).hexdigest()
    return Path(cache).expanduser() / "releases" / f"{key}.json"


def _cached_release(
    path: Path, name: str, repository: str, subdirectory: str, version: str
) -> _CatalogRelease | None:
    """Read the approved release, or use the live catalog if the record is not valid."""
    try:
        if path.is_symlink() or not path.is_file():
            return None
        with path.open("rb") as record:
            data = record.read(MAX_METADATA + 1)
        if len(data) > MAX_METADATA:
            return None
        release = json.loads(data)
        if (
            isinstance(release, dict)
            and release.get("name") == name
            and isinstance(release.get("version"), str)
            and Version(release["version"]) == Version(version)
            and github_repository(release.get("repository_url")) == repository
            and project_subdirectory(release.get("subdirectory", "")) == subdirectory
            and isinstance(release.get("revision"), str)
            and re.fullmatch(r"[0-9a-f]{40}", release["revision"])
        ):
            return cast(_CatalogRelease, release)
    except (OSError, ValueError, RecursionError):
        pass
    return None


def _keep_release(path: Path, release: _CatalogRelease) -> None:
    """Save the release after admission. A cache write failure does not affect sync."""
    try:
        path.parent.mkdir(parents=True, exist_ok=True)
        with tempfile.TemporaryDirectory(prefix=".staging-", dir=path.parent) as stage:
            prepared = Path(stage) / path.name
            prepared.write_text(json.dumps(release), encoding="utf-8")
            os.replace(prepared, path)
    except OSError:
        pass


def _copy_project(
    source: Path, destination: Path, omit: frozenset[str] = frozenset()
) -> None:
    def excluded(directory: str, names: Iterable[str]) -> set[str]:
        return {
            name
            for name in names
            if name in _EXCLUDED
            or name.startswith(_EXCLUDED_PREFIXES)
            or (Path(directory) / name).relative_to(source).as_posix() in omit
        }

    count, size = 0, 0
    for base, directories, files in os.walk(source):
        directories[:] = [
            p for p in directories if p not in excluded(base, directories)
        ]
        for name in [*directories, *files]:
            if name in excluded(base, [name]):
                continue
            path = Path(base) / name
            _relative(path.relative_to(source).as_posix())
            if path.is_symlink():
                raise ValueError(
                    "GitHub projects cannot contain symlinks; keep source inside the project"
                )
            count += 1
            if path.is_file():
                size += path.stat().st_size
            if count > 4096 or size > 64 * 1024 * 1024:
                raise ValueError("Selected project exceeds 4096 entries or 64 MiB")
    shutil.copytree(source, destination, ignore=excluded)


class _NoRedirect(HTTPRedirectHandler):
    def redirect_request(
        self,
        req: Request,
        fp: IO[bytes],
        code: int,
        msg: str,
        headers: Message,
        newurl: str,
    ) -> None:
        return None


def _catalog_identity(repository: str, subdirectory: str) -> str:
    return hashlib.sha256(
        (repository.lower() + "\n" + subdirectory).encode()
    ).hexdigest()[:24]


def _catalog(repository: str, subdirectory: str) -> JSONValue:
    request = Request(
        CATALOG + "/api/extensions/" + _catalog_identity(repository, subdirectory),
        headers={"Accept": "application/json", "User-Agent": "Vis-Extension-Installer"},
    )
    _report("catalog")
    started = time.monotonic()
    try:
        with build_opener(_NoRedirect()).open(request, timeout=20) as response:
            body = response.read(4 * 1024 * 1024 + 1)
        if len(body) > 4 * 1024 * 1024:
            raise ValueError("Catalog response is too large")
        return json.loads(body)
    except HTTPError as exc:
        if exc.code == 404:
            raise ValueError(
                "No approved releases for this repository and project folder"
            ) from exc
        raise ValueError(
            f"Extension Center is unavailable (HTTP {exc.code}); no code was changed"
        ) from exc
    except (
        URLError,
        TimeoutError,
        OSError,
        HTTPException,
        json.JSONDecodeError,
    ) as exc:
        # The message of a network error can hold a path or a proxy address: name its kind only.
        reason = getattr(exc, "reason", None)
        cause = reason if isinstance(reason, Exception) else exc
        number = getattr(cause, "errno", None)
        kind = type(cause).__name__ + (f" {number}" if isinstance(number, int) else "")
        raise ValueError(
            f"Extension Center is unavailable ({kind}); no code was changed"
        ) from exc
    finally:
        _step("catalog_ms", started)
        _report("source")


def _count_download(repository: str, subdirectory: str) -> None:
    """Count one fetched approved release in Extension Center; failures never affect it.

    The request repeats only the catalog identifier that release selection already sent.
    Set `DO_NOT_TRACK` to skip it.
    """
    if os.environ.get("DO_NOT_TRACK", "").strip().lower() not in ("", "0", "false"):
        return
    request = Request(
        CATALOG
        + "/api/extensions/"
        + _catalog_identity(repository, subdirectory)
        + "/downloads",
        data=b"",
        headers={"User-Agent": "Vis-Extension-Installer"},
        method="POST",
    )
    try:
        with build_opener(_NoRedirect()).open(request, timeout=5):
            pass
    except (OSError, HTTPException):
        pass


def _releases(
    repository: str | PathLike[str], subdirectory: str
) -> list[_CatalogRelease]:
    data = _catalog(os.fspath(repository), subdirectory)
    rows = data.get("releases") if isinstance(data, dict) else None
    if not isinstance(rows, list):
        raise ValueError("Invalid release metadata from Extension Center")
    releases = []
    versions = set()
    for item in rows:
        revision = item.get("revision") if isinstance(item, dict) else None
        version_text = item.get("version") if isinstance(item, dict) else None
        if (
            not isinstance(item, dict)
            or github_repository(item.get("repository_url")).lower()
            != os.fspath(repository).lower()
            or project_subdirectory(item.get("subdirectory", "")) != subdirectory
            or not isinstance(revision, str)
            or not re.fullmatch(r"[0-9a-f]{40}", revision)
            or not isinstance(version_text, str)
        ):
            raise ValueError("Invalid release metadata from Extension Center")
        version = Version(version_text)
        if version in versions:
            raise ValueError("Catalog contains ambiguous package versions")
        versions.add(version)
        releases.append(cast(_CatalogRelease, item))
    return sorted(releases, key=lambda item: Version(item["version"]), reverse=True)


def _select(
    releases: Iterable[_CatalogRelease], version: str | None = None
) -> _CatalogRelease:
    if version is not None:
        wanted = Version(version)
        selected = next(
            (item for item in releases if Version(item["version"]) == wanted), None
        )
    else:
        selected = next(
            (
                item
                for item in releases
                if not item.get("prerelease")
                and not Version(item["version"]).is_prerelease
                and not Version(item["version"]).is_devrelease
            ),
            None,
        )
    if selected is None:
        raise ValueError(
            "Requested version is not approved in Extension Center"
            if version
            else "No approved stable release; select a prerelease explicitly with --version"
        )
    return selected


def _name(name: object) -> str:
    if not isinstance(name, str) or not re.fullmatch(r"[a-z0-9]+(?:-[a-z0-9]+)*", name):
        raise ValueError("Use the normalized installed extension name")
    return name


def _destination(directory: Path, name: str) -> Path:
    container = directory / _name(name)
    if container.is_symlink() or (container.exists() and not container.is_dir()):
        raise ValueError(
            "Installed packages require a name/version directory; no files replaced"
        )
    if (container / "extension.py").exists():
        raise FileExistsError(
            "Unmanaged package directory already exists; no files replaced"
        )
    return container / "current"


def _runtime_directory(directory: Path, runtime: _Runtime) -> Path:
    if runtime == "python":
        return directory
    runtimes = directory / ".runtimes"
    selected = runtimes / runtime
    if runtimes.is_symlink() or selected.is_symlink():
        raise ValueError("Runtime install directories must not be symlinks")
    return selected


def install_pointer(directory: str | PathLike[str], name: str, runtime: str) -> Path:
    """Return the active link path. Python keeps the existing install layout."""
    return _destination(
        _runtime_directory(
            Path(directory).expanduser().resolve(), _runtime_id(runtime)
        ),
        name,
    )


def _version(value: object) -> str:
    if not isinstance(value, str) or len(value) > 80 or str(Version(value)) != value:
        raise ValueError("Invalid installed package version")
    return value


def _receipt(snapshot: Path, name: str) -> _Receipt:
    path = snapshot / "receipt.json"
    if snapshot.is_symlink() or path.is_symlink() or path.stat().st_size > MAX_METADATA:
        raise ValueError("Invalid installed package receipt")
    record = json.loads(path.read_text(encoding="utf-8"))
    if (
        not isinstance(record, dict)
        or record.get("name") != name
        or _version(record.get("version")) != snapshot.name
        or not isinstance(record.get("revision"), str)
        or not re.fullmatch(r"[0-9a-f]{40}", record["revision"])
        or not isinstance(record.get("repository_url"), str)
        or not isinstance(record.get("subdirectory"), str)
    ):
        raise ValueError("Invalid installed package receipt")
    return cast(_Receipt, record)


def _managed(directory: Path, name: str) -> tuple[Path, _Receipt]:
    destination = _destination(directory, name)
    if not destination.is_symlink():
        raise ValueError("Update and rollback require a managed GitHub install")
    snapshot = destination.parent / _version(os.readlink(destination))
    if snapshot.is_symlink():
        raise ValueError("Update and rollback never replace local source links")
    return snapshot, _receipt(snapshot, name)


def _prepare_directory(directory: Path) -> None:
    directory.mkdir(parents=True, exist_ok=True)
    ignore = directory / ".gitignore"
    if ignore.is_symlink():
        raise ValueError("Extension ignore rules must not be a symlink")
    rules = "# Installed packages and private installer state.\n/*/\n/.*\n"
    existing = ignore.read_text(encoding="utf-8") if ignore.exists() else ""
    if not existing.endswith(rules):
        with ignore.open("a", encoding="utf-8") as output:
            output.write(
                ("\n" if existing and not existing.endswith("\n") else "") + rules
            )


def _installed_repository(
    directory: str | PathLike[str],
    repository: str,
    subdirectory: str | None = None,
    required: bool = True,
) -> tuple[Path, _Receipt] | tuple[None, None]:
    """Resolve active managed receipts by repository and folder, never by package basename."""
    directory = Path(directory).expanduser().resolve()
    matches = []
    for container in directory.glob("*"):
        if (
            not container.is_dir()
            or container.is_symlink()
            or container.name.startswith(".")
        ):
            continue
        destination = container / "current"
        if not destination.is_symlink():
            continue
        snapshot = container / _version(os.readlink(destination))
        if snapshot.is_symlink():
            continue
        snapshot, record = _managed(directory, container.name)
        if github_repository(record.get("repository_url")) == repository and (
            subdirectory is None
            or project_subdirectory(record.get("subdirectory", "")) == subdirectory
        ):
            matches.append((snapshot, record))
    if len(matches) > 1:
        raise ValueError(
            "Multiple installed extensions from this repository; choose --subdirectory"
        )
    if matches:
        return matches[0]
    if required:
        raise ValueError(
            "No managed GitHub installation for this repository and folder in the selected scope; "
            "local source links and unmanaged directories are never replaced"
        )
    return None, None


def versions(
    source: str,
    subdirectory: str | None = None,
    directory: str | PathLike[str] | None = None,
) -> _VersionList:
    """List approved releases for a catalog identifier, including the installed version.

    A source may name its project folder, as `owner/repository/folder` or the
    matching GitHub or Extension Center URL. With no folder, use the sole installed
    project from this repository in the selected scope, or the repository root when
    it is not installed.
    """
    repository, folder = github_source(source, subdirectory)
    if subdirectory is None and not folder:
        folder = None
    installed = None
    if directory is not None:
        _, installed = _installed_repository(
            directory, repository, folder, required=False
        )
    if folder is None:
        folder = installed["subdirectory"] if installed else ""
    releases = _releases(repository, folder)
    try:
        latest = _select(releases)["version"]
    except ValueError:
        latest = None
    return {
        "repository_url": repository,
        "subdirectory": folder,
        "installed": installed["version"] if installed else None,
        "latest": latest,
        "update_available": bool(
            installed and latest and Version(latest) > Version(installed["version"])
        ),
        "releases": releases,
    }


def _trust(trust: bool) -> None:
    if not trust:
        raise ValueError(
            "Extensions and build backends run with your permissions; review the source and pass --trust"
        )


def _acquire(lock: Path) -> int:
    """Lock one extension operation. Wait for a running holder, not for a crashed one.

    The kernel drops an advisory lock when its process exits, so a file that a crash left
    does not block. The holder deletes the file before it releases the lock. A waiter that
    then locks the deleted file opens the path again.
    """
    deadline = time.monotonic() + LOCK_WAIT_S
    while True:
        fd = os.open(lock, os.O_RDWR | os.O_CREAT, 0o600)
        try:
            while True:
                try:
                    fcntl.flock(fd, fcntl.LOCK_EX | fcntl.LOCK_NB)
                    break
                except BlockingIOError:
                    if time.monotonic() >= deadline:
                        # A sync writes its package and step into its lock file.
                        try:
                            work = os.pread(fd, 201, 0).decode(errors="replace")
                        except OSError:
                            work = ""
                        if len(work) > 200 or not _WORK.fullmatch(work):
                            work = ""
                        raise TimeoutError(
                            f"{lock} is still held by another extension operation"
                            + (f" ({work})" if work else "")
                            + f" after {LOCK_WAIT_S} seconds"
                        ) from None
                    time.sleep(0.05)
            try:
                same = os.path.samestat(os.fstat(fd), os.stat(lock))
            except FileNotFoundError:
                same = False
            if same:
                # A crashed sync can leave its note: it does not describe this holder.
                _note(lock, fd, "")
                return fd
        except BaseException:
            os.close(fd)
            raise
        os.close(fd)


def _release(lock: Path, fd: int) -> None:
    lock.unlink(missing_ok=True)
    os.close(fd)


def _admit(
    source: str | PathLike[str],
    directory: str | PathLike[str],
    subdirectory: str,
    revision: str | None,
    vis_version: str | None,
    release: _CatalogRelease | _Receipt | None = None,
    replacing: str | None = None,
    expected: str | None = None,
    expected_name: str | None = None,
    expected_target: str | None = None,
    sync_records: Mapping[str, _SyncRecord] | None = None,
    source_cache: str | PathLike[str] | None = None,
    runtime: _Runtime | None = None,
) -> _InstallResult:
    path = Path(source).expanduser()
    if path.is_file() and path.name == "pyproject.toml":
        if subdirectory:
            raise ValueError(
                "Select a directory with --subdirectory, or a pyproject.toml file, not both"
            )
        path = path.parent
    repository = None if path.is_dir() else github_repository(source)
    if not repository and revision:
        raise ValueError(
            "revision applies only to a GitHub repository, not a local directory"
        )
    directory = Path(directory).expanduser().resolve()
    _prepare_directory(directory)
    python_version = ".".join(map(str, sys.version_info[:3]))
    with tempfile.TemporaryDirectory(prefix=".staging-", dir=directory) as temporary:
        stage = Path(temporary)
        cached = None
        shared = fetched = None
        if repository:
            if release:
                candidate = _destination(directory, release["name"]).parent / _version(
                    str(Version(release["version"]))
                )
                if candidate.exists() and not candidate.is_symlink():
                    receipt = _receipt(candidate, release["name"])
                    if (
                        receipt["revision"] != revision
                        or receipt["repository_url"] != repository
                        or receipt["subdirectory"] != subdirectory
                    ):
                        raise ValueError(
                            "An installed name/version cannot change its source or revision"
                        )
                    cached = candidate
            shared = _shared_source(source_cache, repository, subdirectory, revision)
            if cached is None and shared is not None and shared.is_dir():
                fetched = shared
            elif cached is None:
                path = stage / "repository"
                revision = _checkout(repository, path, revision)
                shared = _shared_source(
                    source_cache, repository, subdirectory, revision
                )
        selected = cached or fetched or (path / subdirectory).resolve(strict=True)
        if (
            cached is None
            and fetched is None
            and not selected.is_relative_to(path.resolve())
        ):
            raise ValueError("Selected folder must stay inside the repository")
        metadata, implementation = _inspect_install_source(
            selected.resolve(), runtime, vis_version, python_version
        )
        if expected_name is not None and metadata["name"] != expected_name:
            raise ValueError("Configured name does not match the package manifest")
        if release and (
            metadata["version"] != str(Version(release["version"]))
            or metadata["name"] != release["name"]
        ):
            raise ValueError("Fetched manifest does not match the approved release")
        if replacing and metadata["name"] != replacing:
            raise ValueError("An update cannot change the installed extension name")
        destination = _destination(directory, metadata["name"])
        snapshot = destination.parent / metadata["version"]
        lock = directory / ("." + metadata["name"] + ".install-lock")
        fd = _acquire(lock)
        try:
            previous = None
            save_state: _SaveState | None = None
            exists = os.path.lexists(destination)
            # The link before this operation changes a file, for a caller that undoes it.
            before = _link_target(destination)
            before_version = (
                os.readlink(destination) if destination.is_symlink() else None
            )
            if sync_records is not None:
                current = sync_records.get(metadata["name"])
                if current is None and len(sync_records) >= 128:
                    raise ValueError(
                        "extensions may contain at most 128 named packages"
                    )
                same_manual = False
                if exists and current is None and destination.is_symlink():
                    if repository:
                        try:
                            _, receipt = _managed(directory, metadata["name"])
                            same_manual = (
                                github_repository(receipt.get("repository_url"))
                                == repository
                                and project_subdirectory(
                                    receipt.get("subdirectory", "")
                                )
                                == subdirectory
                                and receipt["revision"] == revision
                            )
                        except (OSError, ValueError):
                            same_manual = False
                    else:
                        same_manual = destination.resolve() == selected
                if exists and not _sync_owned(destination, current) and not same_manual:
                    raise ValueError(
                        "Existing extension is not owned by sync or does not match this source; no files replaced. "
                        "Preserve the existing installation or remove its current link before retrying --save"
                    )
                save_state = {
                    "previous": current,
                    "previous_target": str(destination.resolve()) if exists else None,
                }
                if exists:
                    expected_target = save_state["previous_target"]
            if expected_target is not None:
                if (
                    not destination.is_symlink()
                    or str(destination.resolve()) != expected_target
                ):
                    raise ValueError(
                        "Installation changed during preparation; retry the operation"
                    )
            elif replacing:
                active, _ = _managed(directory, replacing)
                if active.name != expected:
                    raise ValueError(
                        "Installation changed during preparation; retry the operation"
                    )
            elif exists:
                raise FileExistsError(
                    "Extension already exists; use extension update or rollback explicitly"
                )
            if (
                exists
                and destination.exists()
                and destination.resolve().parent == destination.parent
            ):
                previous = _version(os.readlink(destination))
            destination.parent.mkdir(parents=True, exist_ok=True)
            pointer = stage / "active"
            pointer.symlink_to(snapshot.name, target_is_directory=True)
            created = False
            saved_receipt = None
            saved_link = None
            try:
                if repository:
                    record = {
                        "name": metadata["name"],
                        "version": metadata["version"],
                        "repository_url": repository,
                        "subdirectory": subdirectory,
                        "revision": revision,
                        "release_tag": release.get("release_tag") if release else None,
                        "previous": previous,
                    }
                    if os.path.lexists(snapshot):
                        installed = _receipt(snapshot, metadata["name"])
                        if any(
                            installed.get(key) != record[key]
                            for key in (
                                "name",
                                "version",
                                "repository_url",
                                "subdirectory",
                                "revision",
                            )
                        ):
                            raise ValueError(
                                "An installed name/version cannot change its source or revision"
                            )
                        _inspect_install_source(
                            snapshot, runtime, vis_version, python_version
                        )
                        if previous == snapshot.name:
                            record["previous"] = installed.get("previous")
                        backup = stage / "receipt-backup.json"
                        backup.write_bytes((snapshot / "receipt.json").read_bytes())
                        prepared_receipt = stage / "receipt.json"
                        prepared_receipt.write_text(
                            json.dumps(record), encoding="utf-8"
                        )
                        os.replace(prepared_receipt, snapshot / "receipt.json")
                        saved_receipt = backup
                    else:
                        prepared = stage / "prepared"
                        # Keep a complete cached source, but never activate the other entry.
                        omit = (
                            frozenset({"babashka/bb.edn"})
                            if runtime == "python"
                            and (selected / _CONTRACT_FILE).is_file()
                            else frozenset({"extension.py", "pyproject.toml"})
                            if runtime == "babashka"
                            else frozenset()
                        )
                        _copy_project(selected, prepared, omit)
                        if (prepared / "receipt.json").exists():
                            raise ValueError(
                                "receipt.json is reserved for the installed package receipt"
                            )
                        (prepared / "receipt.json").write_text(
                            json.dumps(record), encoding="utf-8"
                        )
                        prepared.rename(snapshot)
                        created = True
                else:
                    if os.path.lexists(snapshot):
                        if not snapshot.is_symlink():
                            raise ValueError(
                                "An installed name/version cannot change its source or revision"
                            )
                        if snapshot.resolve() != selected:
                            if expected_target is None:
                                raise ValueError(
                                    "Existing version links another source; no files replaced"
                                )
                            backup = stage / "source-backup"
                            backup.symlink_to(
                                os.readlink(snapshot), target_is_directory=True
                            )
                            link = stage / "source"
                            link.symlink_to(selected, target_is_directory=True)
                            os.replace(link, snapshot)
                            saved_link = backup
                    else:
                        snapshot.symlink_to(selected, target_is_directory=True)
                        created = True
                os.replace(pointer, destination)
                activation = _activation.get()
                if activation is not None:
                    activation.update(
                        previous=before,
                        version=before_version,
                        target=_link_target(destination),
                    )
            except BaseException:
                if saved_receipt is not None:
                    os.replace(saved_receipt, snapshot / "receipt.json")
                if saved_link is not None:
                    os.replace(saved_link, snapshot)
                if created:
                    if snapshot.is_symlink():
                        snapshot.unlink()
                    else:
                        shutil.rmtree(snapshot)
                if not any(destination.parent.iterdir()):
                    destination.parent.rmdir()
                raise
        finally:
            _release(lock, fd)
        if shared is not None and cached is None and fetched is None:
            _keep_source(shared, selected)
    if release and cached is None and fetched is None:
        assert repository is not None  # Releases are only for GitHub installs.
        _count_download(repository, subdirectory)
    result: _InstallResult = {
        "name": metadata["name"],
        "repository": repository.removeprefix("https://github.com/")
        if repository
        else None,
        "subdirectory": subdirectory,
        "version": metadata["version"],
        "path": str(snapshot),
        "mode": "github" if repository else "source",
        "revision": revision,
        "next": "Start Vis or /reload to prepare dependencies and load the extension",
    }
    if implementation is not None:
        result["implementation"] = implementation
    if sync_records is not None:
        assert save_state is not None  # A sync-owned install saves its previous state.
        result["save_state"] = save_state
    return result


def install(
    source: str | PathLike[str],
    directory: str | PathLike[str],
    trust: bool = False,
    subdirectory: str = "",
    revision: str | None = None,
    vis_version: str | None = None,
    version: str | None = None,
    save: bool = False,
    runtime: str | None = None,
) -> _InstallResult:
    """Install an approved version, an explicit SHA, or a linked local project.

    Without a selector, install uses the latest approved stable release, never a moving
    branch. A GitHub source can include its project folder, as `owner/repository/folder`.
    Release selection does not import publisher code. Dependencies are prepared on reload.

    When the caller supplies a runtime, install selects its entry without loading
    any extension code. A Babashka install has its own pointer and source snapshot.
    An omitted runtime keeps the legacy Python install API for existing callers.

    Save admits the source as sync-owned and returns its declaration and a rollback token.
    The host writes the configuration and then discards the token on success.
    """
    _trust(trust)
    selected_runtime = _runtime_id(runtime) if runtime is not None else None
    if selected_runtime == "babashka":
        if save:
            raise ValueError("Babashka install does not yet support --save")
        directory = _runtime_directory(
            Path(directory).expanduser().resolve(), selected_runtime
        )
    subdirectory = project_subdirectory(subdirectory)
    if revision is not None and (
        not isinstance(revision, str) or not re.fullmatch(r"[0-9a-f]{40}", revision)
    ):
        raise ValueError("revision must be a full, lowercase Git commit SHA")
    if revision and version is not None:
        raise ValueError("Choose --version or --revision, not both")
    path = Path(source).expanduser()
    local = path.is_dir() or (path.is_file() and path.name == "pyproject.toml")
    try:
        repository, folder = github_source(source, subdirectory)
    except ValueError:
        if not local:
            raise
    else:
        # An existing local project keeps priority, unless a release selector
        # makes the catalog identifier explicit.
        if not (local and folder and version is None and revision is None):
            source, subdirectory, local = repository, folder, False
    release = None
    if local and version is not None:
        raise ValueError(
            "version applies only to a GitHub repository, not a local directory"
        )
    if not local and not revision:
        release = _select(_releases(source, subdirectory), version)
        revision = release["revision"]
    if save:
        return _install_saved(
            source,
            directory,
            subdirectory,
            revision,
            vis_version,
            release,
            selected_runtime,
        )
    return _admit(
        source,
        directory,
        subdirectory,
        revision,
        vis_version,
        release,
        runtime=selected_runtime,
    )


def _replace_managed(
    directory: Path,
    active: Path,
    current: _Receipt,
    release: _CatalogRelease | _Receipt,
    vis_version: str | None,
) -> _InstallResult:
    """Activate a managed version and keep its sync ownership in the same operation."""
    name = current["name"]
    lock = directory / ".sync-lock"
    fd = _acquire(lock)
    try:
        records = _sync_records(directory)
        owned = records.get(name)
        destination = _destination(directory, name)
        if owned is not None and not _sync_owned(destination, owned):
            raise ValueError(
                "Existing extension was changed externally; no files replaced"
            )
        spec = _sync_spec(owned["spec"]) if owned is not None else None
        previous_target = str(active)
        snapshot = destination.parent / release["version"]
        receipt_path = snapshot / "receipt.json"
        previous_receipt = receipt_path.read_bytes() if receipt_path.is_file() else None
        result = _admit(
            current["repository_url"],
            directory,
            current["subdirectory"],
            release["revision"],
            vis_version,
            release,
            name,
            active.name,
        )
        if spec is None:
            return result
        assert "path" in result  # Admission always installs a path.
        # Configuration pins remain authoritative on the next reconciliation.
        if spec["revision"] is not None:
            spec["revision"] = result["revision"]
        elif spec["version"] not in (None, LATEST):
            spec["version"] = result["version"]
        try:
            _save_sync_records(
                directory,
                {
                    **records,
                    name: {"spec": spec, "target": result["path"], "result": result},
                },
            )
        except BaseException:
            _restore_saved_link(directory, name, result["path"], previous_target)
            if previous_receipt is not None:
                receipt_path.write_bytes(previous_receipt)
            raise
        return result
    finally:
        _release(lock, fd)


def update(
    source: str,
    directory: str | PathLike[str],
    trust: bool = False,
    version: str | None = None,
    vis_version: str | None = None,
    subdirectory: str | None = None,
) -> _InstallResult:
    """Update a managed repository slug or URL. Name a folder if several are installed."""
    _trust(trust)
    directory = Path(directory).expanduser().resolve()
    repository, folder = github_source(source, subdirectory)
    if subdirectory is None and not folder:
        folder = None
    active, current = _installed_repository(directory, repository, folder)
    assert active is not None and current is not None  # A required lookup raises.
    name = current["name"]
    release = _select(
        _releases(current["repository_url"], current["subdirectory"]), version
    )
    older = Version(release["version"]) < Version(current["version"])
    if older and version is not None:
        raise ValueError(
            "Selected release is older; use extension rollback --version explicitly"
        )
    if older or release["revision"] == current["revision"]:
        return {
            "name": name,
            "repository": repository.removeprefix("https://github.com/"),
            "subdirectory": current["subdirectory"],
            "version": current["version"],
            "mode": "github",
            "revision": current["revision"],
            "next": "No newer approved stable release; no changes made"
            if older
            else "Already installed; no changes made",
        }
    if Version(release["version"]) == Version(current["version"]):
        raise ValueError("A published version cannot change its approved commit")
    return _replace_managed(directory, active, current, release, vis_version)


def rollback(
    source: str,
    directory: str | PathLike[str],
    trust: bool = False,
    version: str | None = None,
    vis_version: str | None = None,
    subdirectory: str | None = None,
) -> _InstallResult:
    """Restore a managed repository slug or URL's previous pinned source or an older release.

    Versions still on disk are validated and activated again, and local edits stay.
    Missing versions are fetched at their pinned revision. Dependencies are resolved on
    /reload.
    """
    _trust(trust)
    directory = Path(directory).expanduser().resolve()
    repository, folder = github_source(source, subdirectory)
    if subdirectory is None and not folder:
        folder = None
    active, current = _installed_repository(directory, repository, folder)
    assert active is not None and current is not None  # A required lookup raises.
    if version is not None:
        release = _select(
            _releases(current["repository_url"], current["subdirectory"]), version
        )
        if Version(release["version"]) >= Version(current["version"]):
            raise ValueError(
                "Rollback version must be older than the installed version"
            )
    else:
        previous = current.get("previous")
        if previous is None:
            raise ValueError(
                "No previous installation; choose an approved older --version"
            )
        release = _receipt(active.parent / _version(previous), current["name"])
        if (
            release.get("repository_url") != current["repository_url"]
            or release.get("subdirectory") != current["subdirectory"]
            or release.get("name") != current["name"]
            or not re.fullmatch(r"[0-9a-f]{40}", release.get("revision", ""))
        ):
            raise ValueError("Invalid previous package receipt")
    return _replace_managed(directory, active, current, release, vis_version)


def _sync_spec(spec: object) -> _SyncSpec:
    if not isinstance(spec, dict) or set(spec) - {
        "source",
        "subdirectory",
        "version",
        "revision",
    }:
        raise ValueError("Invalid extension declaration")
    source = spec.get("source")
    if not isinstance(source, str) or not source or any(ord(c) < 32 for c in source):
        raise ValueError("Extension source must be a nonempty path or GitHub URL")
    remote = "://" in source
    if remote:
        source, folder = github_source(source, spec.get("subdirectory", ""))
    else:
        source = str(Path(source).expanduser().resolve())
        folder = project_subdirectory(spec.get("subdirectory", ""))
    version, revision = spec.get("version"), spec.get("revision")
    if version is not None:
        if not isinstance(version, str):
            raise ValueError("version must be a string")
        if version.strip().lower() == LATEST:
            version = LATEST
        else:
            version = str(Version(version))
    if revision is not None and (
        not isinstance(revision, str) or not re.fullmatch(r"[0-9a-f]{40}", revision)
    ):
        raise ValueError("revision must be a full, lowercase Git commit SHA")
    if version is not None and revision is not None:
        raise ValueError("Choose version or revision, not both")
    if not remote and (version is not None or revision is not None):
        raise ValueError("version and revision apply only to GitHub repositories")
    return {
        "source": source,
        "subdirectory": folder,
        "version": version,
        "revision": revision,
    }


def _tracks_latest(spec: _SyncSpec) -> bool:
    return spec["version"] == LATEST


def _sync_records(directory: Path) -> dict[str, _SyncRecord]:
    path = directory / ".sync.json"
    if not path.exists():
        return {}
    if path.is_symlink() or path.stat().st_size > 1024 * 1024:
        raise ValueError("Invalid extension sync receipt")
    records = json.loads(path.read_text(encoding="utf-8"))
    if not isinstance(records, dict) or len(records) > 128:
        raise ValueError("Invalid extension sync receipt")
    for name, record in records.items():
        _name(name)
        if (
            not isinstance(record, dict)
            or not isinstance(record.get("target"), str)
            or not isinstance(record.get("result"), dict)
            or not isinstance(record.get("spec"), dict)
        ):
            raise ValueError("Invalid extension sync receipt")
    return records


def _save_sync_records(directory: Path, records: Mapping[str, _SyncRecord]) -> None:
    with tempfile.NamedTemporaryFile(
        mode="w", encoding="utf-8", dir=directory, prefix=".sync-", delete=False
    ) as output:
        temporary = Path(output.name)
        json.dump(records, output, sort_keys=True)
    try:
        os.replace(temporary, directory / ".sync.json")
    finally:
        temporary.unlink(missing_ok=True)


def _link_target(destination: Path) -> str | None:
    return str(destination.resolve()) if os.path.lexists(destination) else None


def _sync_owned(destination: Path, record: _SyncRecord | None) -> bool:
    return (
        record is not None
        and destination.is_symlink()
        and str(destination.resolve()) == record["target"]
    )


def _relocated(destination: Path, record: _SyncRecord | None) -> _SyncRecord | None:
    """Return the record of an unchanged GitHub snapshot that moved with its project.

    A copied project keeps the relative `current` link and the snapshot receipt, but the
    record still names the old absolute path. Anything else stays unowned (#352).
    """
    if (
        record is None
        or not destination.is_symlink()
        or _sync_owned(destination, record)
    ):
        return None
    result, recorded, link = (
        record["result"],
        Path(record["target"]),
        os.readlink(destination),
    )
    if (
        result.get("mode") != "github"
        or link != recorded.name
        or recorded.parent.name != destination.parent.name
    ):
        return None
    try:
        snapshot, receipt = _managed(destination.parent.parent, destination.parent.name)
    except (OSError, ValueError):
        return None
    if (
        receipt["revision"] != result.get("revision")
        or receipt["version"] != result.get("version")
        or receipt.get("subdirectory") != result.get("subdirectory")
        or receipt.get("repository_url", "").removeprefix("https://github.com/")
        != result.get("repository")
    ):
        return None
    return {
        **record,
        "target": str(destination.resolve()),
        "result": {**result, "path": str(snapshot)},
    }


def _restore_saved_link(
    directory: Path,
    name: str,
    expected: str | None,
    target: str | Path | None,
    version: str | None = None,
) -> None:
    destination = _destination(directory, name)
    lock = directory / ("." + name + ".install-lock")
    fd = _acquire(lock)
    try:
        if (
            expected is None
            and os.path.lexists(destination)
            or expected is not None
            and (not destination.is_symlink() or str(destination.resolve()) != expected)
        ):
            raise ValueError(
                "Installation changed; refusing to roll back another operation"
            )
        if target is None:
            destination.unlink()
        else:
            target = Path(target)
            with tempfile.TemporaryDirectory(
                prefix=".save-rollback-", dir=directory
            ) as temporary:
                stage = Path(temporary)
                if target.parent == destination.parent:
                    version = _version(target.name)
                else:
                    # A caller that knows the version names it: the folder can be gone.
                    version = (
                        _version(version)
                        if version
                        else inspect_source(target)["version"]
                    )
                    snapshot = destination.parent / version
                    if snapshot.exists() and not snapshot.is_symlink():
                        raise ValueError(
                            "Existing version is not a source link; no files replaced"
                        )
                    link = stage / "source"
                    link.symlink_to(target, target_is_directory=True)
                    os.replace(link, snapshot)
                pointer = stage / "active"
                pointer.symlink_to(version, target_is_directory=True)
                os.replace(pointer, destination)
    finally:
        _release(lock, fd)


def _install_saved(
    source: str | PathLike[str],
    directory: str | PathLike[str],
    subdirectory: str,
    revision: str | None,
    vis_version: str | None,
    release: _CatalogRelease | None,
    runtime: _Runtime | None = None,
) -> _InstallResult:
    path = Path(source).expanduser()
    local = path.is_dir() or (path.is_file() and path.name == "pyproject.toml")
    declaration = {
        "source": str((path.parent if path.is_file() else path).resolve())
        if local
        else github_repository(source)
    }
    if not local:
        if release:
            declaration["version"] = str(Version(release["version"]))
        else:
            assert revision is not None  # A remote install has a release or a revision.
            declaration["revision"] = revision
    if subdirectory:
        declaration["subdirectory"] = subdirectory
    spec = _sync_spec(declaration)
    directory = Path(directory).expanduser().resolve()
    directory.mkdir(parents=True, exist_ok=True)
    lock = directory / ".sync-lock"
    fd = _acquire(lock)
    try:
        records = _sync_records(directory)
        result = _admit(
            source,
            directory,
            subdirectory,
            revision,
            vis_version,
            release,
            sync_records=records,
            runtime=runtime,
        )
        name = result["name"]
        save_state = result.pop("save_state")
        record: _SyncRecord = {
            "spec": spec,
            "transaction": uuid.uuid4().hex,
            "target": str(_destination(directory, name).resolve()),
            "result": result,
        }
        try:
            _save_sync_records(directory, {**records, name: record})
        except BaseException:
            _restore_saved_link(
                directory, name, record["target"], save_state["previous_target"]
            )
            raise
        return cast(
            _InstallResult,
            {
                **result,
                "declaration": declaration,
                "save_state": {**save_state, "installed": record},
            },
        )
    finally:
        _release(lock, fd)


def rollback_saved_install(
    directory: str | PathLike[str], name: str, save_state: _SaveState
) -> _SavedRollback:
    """Undo this saved admission after configuration failed, never a later installation.

    The host returns the opaque token from install(save=True). Source checkouts and Git
    snapshots stay on disk. Unrelated sync records and externally changed links are not
    removed.
    """
    name = _name(name)
    directory = Path(directory).expanduser().resolve()
    lock = directory / ".sync-lock"
    fd = _acquire(lock)
    try:
        records = _sync_records(directory)
        current = records.get(name)
        if (
            current is None
            or "installed" not in save_state
            or current != save_state["installed"]
        ):
            raise ValueError(
                "Installation changed; refusing to roll back another operation"
            )
        previous = save_state["previous"]
        previous_target = save_state["previous_target"]
        _restore_saved_link(directory, name, current["target"], previous_target)
        restored = dict(records)
        if previous is None:
            del restored[name]
        else:
            restored[name] = previous
        try:
            _save_sync_records(directory, restored)
        except BaseException:
            _restore_saved_link(directory, name, previous_target, current["target"])
            raise
        return {"name": name, "status": "restored" if previous_target else "removed"}
    finally:
        _release(lock, fd)


# --prune keeps this many inactive snapshots of each package, newest first: one for a
# rollback and for a gateway that still runs the replaced version (#444).
PRUNE_KEEP = 1
# A live Vis process holds an OS lock on this file in each snapshot that it serves.
# Engine `paths/claim-dir!` writes it; `paths/with-claim-lock` serializes on the scope lock.
_CLAIM_FILE = ".vis-live"
_CLAIMS_LOCK = ".vis-claims.lock"
_PRUNE_PREFIX = ".prune-"


def _claimed(snapshot: Path) -> bool:
    """True while a live process claims `snapshot`. A claim that cannot be tested is held."""
    path = snapshot / _CLAIM_FILE
    if not os.path.lexists(path):
        return False
    try:
        fd = os.open(path, os.O_RDWR | os.O_NOFOLLOW)
    except OSError:
        return True
    try:
        fcntl.lockf(fd, fcntl.LOCK_EX | fcntl.LOCK_NB)
    except OSError:
        return True
    finally:
        os.close(fd)
    return False


def _sweep_pruned(directory: Path) -> None:
    """Remove snapshots that an interrupted prune already moved out of their packages."""
    for leftover in directory.glob(_PRUNE_PREFIX + "*"):
        if leftover.is_dir() and not leftover.is_symlink():
            shutil.rmtree(leftover)


def _prune_snapshots(
    directory: Path, name: str, dry_run: bool, removing: bool = False
) -> list[_PrunedSnapshot]:
    """Remove inactive managed snapshots of one package and report each one.

    Keep the active snapshot and PRUNE_KEEP others: its rollback target first, then the
    newest by version order. Local source links, unmanaged entries and claimed snapshots stay. A
    removal first moves the snapshot out of its package, so an interrupted run leaves no
    partial version; the next prune deletes what it moved.
    """
    container = directory / _name(name)
    if not container.is_dir() or container.is_symlink():
        return []
    destination = container / "current"
    active = (
        None if removing or not destination.is_symlink() else os.readlink(destination)
    )
    snapshots = {}
    for entry in container.iterdir():
        if entry.name == "current" or entry.is_symlink() or not entry.is_dir():
            continue
        try:
            snapshots[entry.name] = _receipt(entry, name)
        except (OSError, ValueError):
            continue
    previous = snapshots.get(active, {}).get("previous")
    inactive = sorted((v for v in snapshots if v != active), key=Version, reverse=True)
    kept = [v for v in inactive if v == previous]
    kept += [v for v in inactive if v != previous][: max(0, PRUNE_KEEP - len(kept))]
    results = []
    for version in (v for v in inactive if v not in kept):
        snapshot = container / version
        row = {"name": name, "version": version, "path": str(snapshot)}
        if dry_run:
            if not _claimed(snapshot):
                results.append({**row, "status": "would-prune"})
            continue
        lock = directory / ("." + name + ".install-lock")
        fd = _acquire(lock)
        try:
            claims = os.open(directory / _CLAIMS_LOCK, os.O_RDWR | os.O_CREAT, 0o600)
            try:
                fcntl.lockf(claims, fcntl.LOCK_EX)
                if _claimed(snapshot):
                    continue
                holder = Path(tempfile.mkdtemp(prefix=_PRUNE_PREFIX, dir=directory))
                os.rename(snapshot, holder / version)
            finally:
                os.close(claims)
        finally:
            _release(lock, fd)
        shutil.rmtree(holder)
        results.append({**row, "status": "pruned"})
    return results


def _tree_bytes(path: str | Path) -> int:
    """The bytes of the files under `path`. Links are not followed."""
    total = 0
    for root, _, files in os.walk(path):
        for file in files:
            try:
                total += os.lstat(os.path.join(root, file)).st_size
            except OSError:
                pass
    return total


def prune(directory: str | PathLike[str], dry_run: bool = False) -> list[_PruneRow]:
    """Remove old snapshots of each package in one scope and report each one.

    The gateway janitor runs this for the global scope and for each known project every
    few days (#509). It keeps what `sync --prune` keeps for a package: the active
    snapshot, its rollback target, local source links, unmanaged entries and claimed
    snapshots. It reads no YAML and changes no declarations, links or records. A row of a
    removed snapshot also gives its `bytes`. A package that fails gives a `failed` row,
    and the other packages continue.
    """
    directory = Path(directory)
    if not directory.is_dir():
        return []
    lock = directory / ".sync-lock"
    fd = None if dry_run else _acquire(lock)
    try:
        if not dry_run:
            _sweep_pruned(directory)
        results = []
        for container in sorted(directory.iterdir()):
            name = container.name
            if not re.fullmatch(r"[a-z0-9]+(?:-[a-z0-9]+)*", name):
                continue
            try:
                planned = _prune_snapshots(directory, name, True)
                sizes = {row["version"]: _tree_bytes(row["path"]) for row in planned}
                if planned and not dry_run:
                    planned = _prune_snapshots(directory, name, False)
                for row in planned:
                    results.append({**row, "bytes": sizes.get(row["version"], 0)})
            except (ValueError, OSError) as error:
                results.append(
                    {"name": name, "status": "failed", "error": str(error)[:1024]}
                )
        return results
    finally:
        if fd is not None:
            _release(lock, fd)


def _sync_one(
    name: str,
    spec: _SyncSpec,
    directory: Path,
    current: _SyncRecord | None,
    refresh: bool,
    vis_version: str | None,
    frozen: bool = False,
    source_cache: str | PathLike[str] | None = None,
) -> _SyncedInstall:
    destination = _destination(directory, name)
    exists = os.path.lexists(destination)
    tracking = _tracks_latest(spec)
    if exists and not _sync_owned(destination, current):
        raise ValueError(
            "Existing extension is not owned by sync or was changed externally; no files replaced. "
            f"Keep any local edits, remove {destination.parent} and run sync again"
        )
    # A link that sync owns and whose directory is gone holds nothing: install again.
    if exists:
        assert current is not None  # An existing link must be owned by sync.
    missing = exists and not destination.exists()
    if missing and not spec["source"].startswith("https://"):
        folder = Path(spec["source"]) / spec["subdirectory"]
        if not folder.exists():
            raise ValueError(
                f"The source folder {folder} is missing."
                " Restore it or change `source`, then run sync again"
            )
    if (
        exists
        and not missing
        and current is not None
        and current["spec"] == spec
        and not refresh
        and (frozen or not tracking)
    ):
        metadata = inspect_source(
            destination, vis_version, ".".join(map(str, sys.version_info[:3]))
        )
        if metadata["name"] != name:
            raise ValueError("Configured name does not match the package manifest")
        if metadata["version"] == os.readlink(destination):
            return {**current["result"], "status": "cached"}
        if current["result"]["mode"] != "source":
            raise ValueError(
                "Installed manifest no longer matches its version directory"
            )
    source, folder = spec["source"], spec["subdirectory"]
    remote = source.startswith("https://")
    release, revision = None, spec["revision"]
    active = record_path = None
    save_release = False
    if remote:
        if revision is None:
            version = None if tracking else spec["version"]
            if source_cache and version is not None:
                record_path = _release_record(source_cache, source, folder, version)
                if not refresh:
                    release = _cached_release(
                        record_path, name, source, folder, version
                    )
            if release is None:
                release = _select(_releases(source, folder), version)
                save_release = record_path is not None
            revision = release["revision"]
        if (
            exists
            and not missing
            and current is not None
            and current["result"]["mode"] == "github"
        ):
            active, receipt = _managed(directory, name)
            if (
                receipt["repository_url"].lower() == source.lower()
                and receipt["subdirectory"] == folder
                and receipt["revision"] == revision
            ):
                metadata = inspect_source(
                    destination, vis_version, ".".join(map(str, sys.version_info[:3]))
                )
                if (
                    metadata["name"] != name
                    or release
                    and metadata["version"] != release["version"]
                ):
                    raise ValueError(
                        "Installed source no longer matches the selected release"
                    )
                if save_release:
                    assert record_path is not None and release is not None
                    _keep_release(record_path, release)
                return {**current["result"], "status": "cached"}
    result = _admit(
        source,
        directory,
        folder,
        revision,
        vis_version,
        release,
        name if active else None,
        active.name if active else None,
        expected_name=name,
        expected_target=current["target"]
        if exists and active is None and current is not None
        else None,
        source_cache=source_cache,
    )
    if save_release:
        assert record_path is not None and release is not None
        _keep_release(record_path, release)
    return {**result, "status": "updated" if exists and not missing else "installed"}


def _kept(
    name: str,
    spec: _SyncSpec | None,
    directory: Path,
    current: _SyncRecord | None,
    vis_version: str | None,
    failure: _SyncRow,
) -> _SyncRow | None:
    """Return the installed package that a load keeps when its changed declaration fails.

    Only a valid package that sync owns qualifies. The record keeps the old spec, so the
    next load tries the change again. Return None when nothing valid is installed.
    """
    if spec is None or current is None or current["spec"] == spec:
        return None
    try:
        destination = _destination(directory, name)
        if not destination.exists() or not _sync_owned(destination, current):
            return None
        metadata = inspect_source(
            destination, vis_version, ".".join(map(str, sys.version_info[:3]))
        )
        mode = current["result"].get("mode")
        if metadata["name"] != name or (
            mode != "source" and metadata["version"] != os.readlink(destination)
        ):
            return None
        if mode == "github":
            _snapshot, receipt = _managed(directory, name)
            if (
                receipt["repository_url"].lower() != current["spec"]["source"].lower()
                or receipt["subdirectory"] != current["spec"]["subdirectory"]
                or receipt["revision"] != current["result"].get("revision")
            ):
                return None
    except (ValueError, OSError, KeyError):
        return None
    return {**current["result"], **failure, "status": "kept"}


def _sync_read_only(
    specs: Mapping[str, _SyncSpec],
    directory: Path,
    frozen: bool = False,
    vis_version: str | None = None,
) -> list[_SyncRow]:
    """Reconcile a scope that cannot be written, without the sync lock or network.

    A container image or a read-only mount holds packages that a writable sync prepared.
    Ready packages stay cached, also with `latest`. A needed change fails and names the step.
    """
    records = _sync_records(directory)
    results = []
    for name in sorted(set(specs) | set(records)):
        spec, current = specs.get(name), records.get(name)
        if spec is None:
            results.append({"name": name, "status": "orphaned"})
        elif (
            current is not None
            and current["spec"] == spec
            and _sync_owned(_destination(directory, name), current)
        ):
            results.append({**current["result"], "name": name, "status": "cached"})
        else:
            failure: _SyncRow = {
                "name": name,
                "status": "failed",
                "error": f"{directory} is read-only. Run the sync where it is writable",
            }
            kept = frozen and _kept(
                name, spec, directory, current, vis_version, failure
            )
            results.append(kept or failure)
    return results


def sync(
    configured: Mapping[str, JSONValue],
    directory: str | PathLike[str],
    trust: bool = False,
    refresh: bool = False,
    prune: bool = False,
    dry_run: bool = False,
    vis_version: str | None = None,
    frozen: bool = False,
    source_cache: str | PathLike[str] | None = None,
) -> list[_SyncRow]:
    """Reconcile one YAML scope. Reuse pins until refresh, and prune only owned packages.

    A `latest` version follows the newest approved stable release on every sync. A frozen
    sync is the exception: it keeps each installed package and does not read the catalog
    for it. It still installs a missing package and applies a changed declaration. When
    that change fails, it keeps the installed package with the status `kept`.
    A package whose version directory is gone installs again.
    Receipts and pointers are atomic. Prune unlinks orphaned packages and removes old Git
    snapshots that no live process claims; local source always stays on disk. A
    failed package is reported, and its previous source and other packages stay. Dry-run
    makes no writes, imports or network calls. After source admission, the host prepares
    dependencies with upstream uv's own readiness and cache checks.
    A `source_cache` folder keeps each fetched GitHub commit so that another project
    can install it without Git. It also keeps approved exact versions, which use the
    local record instead of the catalog unless refresh is set.
    """
    if not dry_run:
        _trust(trust)
    if not isinstance(configured, dict) or len(configured) > 128:
        raise ValueError("extensions must be a map of at most 128 named packages")
    specs = {_name(name): _sync_spec(spec) for name, spec in configured.items()}
    directory = Path(directory).expanduser().resolve()
    if not directory.exists() and not specs:
        return []
    if not dry_run and directory.is_dir() and not os.access(directory, os.W_OK):
        return _sync_read_only(specs, directory, frozen, vis_version)
    if not dry_run:
        directory.mkdir(parents=True, exist_ok=True)
    lock = directory / ".sync-lock"
    started = time.monotonic()
    fd = None if dry_run else _acquire(lock)
    lock_wait_ms = round((time.monotonic() - started) * 1000)

    def timed(result: _SyncRow, started: float) -> _SyncRow:
        """Add to a row where its package spent time. The saved record does not keep it."""
        result["timing"] = {
            "ms": round((time.monotonic() - started) * 1000),
            "lock_wait_ms": lock_wait_ms,
            **steps,
        }
        return result

    steps = {}
    scope = _steps.set(steps)
    working = _working.set(None)
    activation = {}
    activated = _activation.set(activation)
    try:
        records = _sync_records(directory)
        if prune and not dry_run:
            _sweep_pruned(directory)
        results = []
        for name in sorted(set(specs) | set(records)):
            spec, current = specs.get(name), records.get(name)
            steps.clear()
            started = time.monotonic()
            if fd is not None:
                _working.set((lock, fd, name))
                _report("source")
            try:
                destination = _destination(directory, name)
                relocated = _relocated(destination, current)
                if relocated is not None:
                    current = relocated
                if spec is None:
                    result: _SyncRow = {"name": name, "status": "orphaned"}
                    if prune:
                        if os.path.lexists(destination) and not _sync_owned(
                            destination, current
                        ):
                            raise ValueError(
                                "Extension changed externally; refusing to prune it"
                            )
                        result["status"] = "would-remove" if dry_run else "removed"
                        if not dry_run:
                            destination.unlink(missing_ok=True)
                            del records[name]
                            _save_sync_records(directory, records)
                elif dry_run:
                    unchanged = (
                        current is not None
                        and _sync_owned(destination, current)
                        and current["spec"] == spec
                        and not refresh
                        and not _tracks_latest(spec)
                    )
                    result = {
                        "name": name,
                        "status": "cached" if unchanged else "would-sync",
                    }
                else:
                    activation.clear()
                    try:
                        synced = _sync_one(
                            name,
                            spec,
                            directory,
                            current,
                            refresh,
                            vis_version,
                            frozen,
                            source_cache,
                        )
                        record: _SyncRecord = {
                            "spec": spec,
                            "target": str(destination.resolve()),
                            "result": cast(
                                _InstallResult,
                                {k: v for k, v in synced.items() if k != "status"},
                            ),
                        }
                        result = {**synced}
                        if records.get(name) != record:
                            _save_sync_records(directory, {**records, name: record})
                            records[name] = record
                    except BaseException as error:
                        # A link and its record change together. A link without its
                        # record is not owned, and each later sync refuses it. A link
                        # that another operation made since then stays.
                        if (
                            activation
                            and _link_target(destination) == activation["target"]
                        ):
                            try:
                                _restore_saved_link(
                                    directory,
                                    name,
                                    activation["target"],
                                    activation["previous"],
                                    activation["version"],
                                )
                            except (ValueError, OSError) as failure:
                                error.add_note(
                                    f"The link of {name} was not put back: {failure}"
                                )
                        raise
                results.append(timed(result, started))
                if prune:
                    results.extend(
                        _prune_snapshots(directory, name, dry_run, spec is None)
                    )
            except (ValueError, OSError) as error:
                row: _SyncRow = {
                    "name": name,
                    "status": "failed",
                    "error": str(error)[:1024],
                }
                if frozen:
                    row = _kept(name, spec, directory, current, vis_version, row) or row
                results.append(timed(row, started))
        return results
    finally:
        _steps.reset(scope)
        _working.reset(working)
        _activation.reset(activated)
        if fd is not None:
            _release(lock, fd)
