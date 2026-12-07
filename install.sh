#!/usr/bin/env python3
"""Install or roll back a paired Vis gateway bundle on macOS and Linux."""

import argparse
from contextlib import contextmanager
import fcntl
import hashlib
import http.client
import json
import os
from pathlib import Path, PurePosixPath
import platform
import re
import shutil
import socket
import subprocess as sp
import sys
import tarfile
import tempfile
import time
from urllib.parse import urljoin, urlsplit
from urllib.request import HTTPRedirectHandler, Request, build_opener
import uuid


STAMP = "vis-agent-native.build"
BINARY = "vis-agent-native"
STORE = ".vis-native-bundles"
RELEASE = re.compile(r"release\.[a-zA-Z0-9]+")
VERSION = re.compile(r"[0-9]+\.[0-9]+\.[0-9]+(?:-[a-zA-Z0-9]+(?:[.-][a-zA-Z0-9]+)*)?")
HASH = re.compile(r"[a-f0-9]{64}")


def require(ok, message):
    if not ok:
        raise ValueError(message)


def host_target():
    arch = {"arm64": "aarch64", "aarch64": "aarch64", "x86_64": "x86_64"}.get(platform.machine())
    system = {"Darwin": "apple-darwin", "Linux": "unknown-linux-gnu"}.get(platform.system())
    require(arch and system, "Use a macOS or Linux arm64 or x86-64 host.")
    return f"{arch}-{system}"


def digest(path):
    checksum = hashlib.sha256()
    with path.open("rb") as stream:
        for chunk in iter(lambda: stream.read(1024 * 1024), b""):
            checksum.update(chunk)
    return checksum.hexdigest()


class HttpsRedirect(HTTPRedirectHandler):
    def redirect_request(self, req, fp, code, message, headers, newurl):
        require(urlsplit(newurl).scheme == "https", "Release redirects must use HTTPS.")
        return super().redirect_request(req, fp, code, message, headers, newurl)


def fetch(url, path):
    target = urlsplit(url)
    require(target.scheme == "https" and target.hostname and not target.username and not target.password,
            "Use an HTTPS release URL without credentials.")
    with build_opener(HttpsRedirect()).open(Request(url, headers={"User-Agent": "vis-install"}),
                                          timeout=30) as source, path.open("xb") as output:
        shutil.copyfileobj(source, output)


def acquire(args, work, target):
    source = args.archive
    if source and Path(source).is_file():
        local = Path(source).resolve()
        archive = work / local.name
        # Hash and extract the same private copy.
        shutil.copyfile(local, archive)
        sums = local.with_name("SHA256SUMS")
    else:
        if not source:
            require(args.version, "Set --version or give a local archive or HTTPS release URL.")
            tag = "v" + args.version
            source = (f"https://github.com/{args.repo}/releases/download/{tag}/"
                      f"{args.edition}-{args.version}-{target}.tar.gz")
        name = urlsplit(source).path.rsplit("/", 1)[-1]
        require(re.fullmatch(r"vis(?:-micro)?-[a-zA-Z0-9._-]+\.tar\.gz", name), "Invalid release asset name.")
        archive, sums = work / name, work / "SHA256SUMS"
        fetch(source, archive)
        if not args.sha256:
            fetch(urljoin(source, "SHA256SUMS"), sums)
    expected = args.sha256
    if not expected:
        records = [line.split(maxsplit=1) for line in sums.read_text().splitlines()]
        matches = [row[0].lower() for row in records if len(row) == 2 and row[1].lstrip(" *") == archive.name]
        require(len(matches) == 1, "SHA256SUMS must name the archive once.")
        expected = matches[0]
    require(HASH.fullmatch(expected) and digest(archive) == expected, "Archive SHA-256 does not match.")
    return archive


def unpack(archive, bundle, target, args):
    files = {}
    with tarfile.open(archive, "r:gz") as source:
        for entry in source:
            rel = PurePosixPath(entry.name)
            require(entry.isfile() and rel.parts and not rel.is_absolute() and ".." not in rel.parts
                    and rel.as_posix() == entry.name and "\\" not in entry.name and ":" not in entry.name,
                    f"Invalid archive path: {entry.name}")
            out = bundle.joinpath(*rel.parts)
            out.parent.mkdir(parents=True, exist_ok=True)
            with source.extractfile(entry) as data, out.open("xb") as stream:
                shutil.copyfileobj(data, stream)
            out.chmod(0o755 if entry.mode & 0o111 else 0o644)
            files[entry.name] = out
    meta = json.loads(files.pop("manifest.json").read_text())
    version, commit = meta["version"], meta["commit"]
    edition = meta["edition"]
    require(VERSION.fullmatch(version) and re.fullmatch(r"[0-9a-f]{40}", commit), "Invalid release stamp.")
    require(meta["target"] == target and edition == args.edition and not meta["inference_stub"],
            "Wrong platform, edition or release type.")
    require(not args.version or args.version == version, "Wrong archive version.")
    require(archive.name == f"{edition}-{version}-{target}.tar.gz", "Archive name disagrees with the manifest.")
    stamp = files[STAMP].read_text().split()
    require(len(stamp) == 4 and stamp[:2] == [version, commit], "Manifest and build stamp disagree.")
    require(os.access(files[BINARY], os.X_OK), "Release engine is not executable.")
    require(not ({"vis-agent", "vis-tui", "libjsound.dylib", "libjsound.so"} & files.keys()),
            "Gateway archive must not replace the client or launcher.")
    for record in meta["files"]:
        path = files.pop(record["file"], None)
        require(path is not None and path.stat().st_size == record["bytes"] and digest(path) == record["sha256"],
                f"Invalid file in release: {record['file']}")
    require(not files, "Manifest does not describe every file.")
    return stamp


def select(prefix):
    path = prefix / STAMP
    if not path.exists():
        return None, None
    parts = path.read_text().split()
    selected = parts[-1].removeprefix("bundle=") if parts and parts[-1].startswith("bundle=") else ""
    require(RELEASE.fullmatch(selected), "Flat Vis installation found. Use a separate --install-dir.")
    prior = parts[-2].removeprefix("rollback=") if len(parts) > 1 and parts[-2].startswith("rollback=") else None
    require(prior is None or RELEASE.fullmatch(prior), "Invalid rollback release.")
    return selected, prior


def activate(prefix, name, prior):
    store = prefix / STORE
    stamp = (store / name / STAMP).read_text().strip()
    require(len(stamp.split()) == 4, "Invalid selected build stamp.")
    with tempfile.NamedTemporaryFile(mode="w", prefix=".selection.", dir=store, delete=False) as record:
        selection = record.name
        record.write(f"{stamp}{' rollback=' + prior if prior else ''} bundle={name}\n")
    try:
        os.replace(selection, prefix / STAMP)
    finally:
        Path(selection).unlink(missing_ok=True)


def ready(port, token):
    connection = http.client.HTTPConnection("127.0.0.1", port, timeout=1)
    try:
        connection.request("GET", "/readyz", headers={"X-Vis-Gateway-Secret": token})
        response = connection.getresponse()
        data = response.read(65536)
        if response.status == 200:
            value = json.loads(data)
            if value.get("secret_match") and value.get("status") == "ok":
                return value
    finally:
        connection.close()
    return None


def check_build(health, stamp):
    protocol = health.get("protocol", {})
    require(protocol.get("version") == stamp[0] and protocol.get("build") == stamp[1][:12]
            and protocol.get("protocol", 0) >= 22 and 0 < protocol.get("min_client", 0) <= 23,
            "Gateway health has the wrong build, version or protocol.")


def health(bundle, work):
    env = {"PATH": os.defpath, "HOME": str(work), "VIS_HOME": str(work), "TMPDIR": str(work)}
    token = work / "probe.token"
    token.write_text(uuid.uuid4().hex)
    token.chmod(0o600)
    db = work / "probe.sqlite"
    with socket.socket() as sock:
        sock.bind(("127.0.0.1", 0))
        port = sock.getsockname()[1]
    require(port != 7890, "The health probe cannot run on the default port.")
    with sp.Popen([bundle / BINARY, "gateway", "start", "--host", "127.0.0.1", "--port", str(port),
                   "--token-file", token, "--db", db, "--require-token"], env=env, cwd=work,
                  stdin=sp.DEVNULL, stdout=sp.DEVNULL, stderr=sp.DEVNULL, start_new_session=True) as child:
        try:
            timeout = time.monotonic() + 15
            while child.poll() is None and time.monotonic() < timeout:
                try:
                    response = ready(port, token.read_text())
                except (OSError, ValueError, http.client.HTTPException):
                    response = None
                if response is not None and response.get("pid") == child.pid and response.get("db") == str(db):
                    check_build(response, (bundle / STAMP).read_text().split())
                    return
                time.sleep(0.10)
            raise ValueError("Gateway health check failed; the previous selection was not changed.")
        finally:
            if child.poll() is None:
                child.terminate()
                try:
                    child.wait(timeout=8)
                except sp.TimeoutExpired:
                    child.kill()
                    child.wait()


@contextmanager
def stage_runtimes(bundle, state):
    """Publish new runtime versions; never change a version already in use."""
    runtimes = bundle / "runtimes"
    if not runtimes.is_dir():
        yield
        return
    state.mkdir(mode=0o700, parents=True, exist_ok=True)
    store = state / "runtimes"
    store.mkdir(mode=0o700, exist_ok=True)
    require(not store.is_symlink() and store.stat().st_uid == os.getuid(), "Use a private runtime store.")
    added = []
    try:
        for package in sorted(runtimes.iterdir()):
            require(re.fullmatch(r"[a-z][a-z0-9._-]*", package.name) and package.is_dir(),
                    "Invalid runtime package directory.")
            parent = store / package.name
            parent.mkdir(mode=0o700, exist_ok=True)
            require(not parent.is_symlink() and parent.stat().st_uid == os.getuid(), "Invalid runtime install path.")
            for version in sorted(package.iterdir()):
                require(re.fullmatch(r"[a-zA-Z0-9][a-zA-Z0-9._-]*", version.name)
                        and (version / "vis-runtime.json").is_file(), "Invalid runtime package version.")
                destination = parent / version.name
                if destination.exists():
                    # Installed versions are user-owned, including earlier Vis installs.
                    continue
                require(not destination.is_symlink(), "Invalid runtime version path.")
                with tempfile.TemporaryDirectory(prefix=".runtime-", dir=store) as tmp:
                    staged = Path(tmp) / "package"
                    shutil.copytree(version, staged)
                    staged.rename(destination)
                added.append(destination)
        yield
    except BaseException:
        for path in reversed(added):
            shutil.rmtree(path)
        raise


class Managed:
    def __init__(self, env=None):
        env = os.environ if env is None else env
        require(not env.get("VIS_GATEWAY_URL"), "Unset VIS_GATEWAY_URL before switching a local daemon.")
        home = Path(env.get("VIS_HOME") or Path.home() / ".vis").expanduser().resolve()
        db_setting = env.get("VIS_DB_PATH") or str(home / "vis.mdb")
        require(db_setting not in (":memory", "memory"), "A memory store cannot be upgraded in place.")
        db = Path(db_setting).expanduser().resolve()
        key = hashlib.sha256(os.fsencode(db)).hexdigest()
        self.db = str(db)
        self.record = home / "gateway/registry" / (key + ".json")
        self.home = home
        self.env = dict(env, VIS_HOME=str(home), VIS_DB_PATH=self.db)
        # These can shadow the bundle's own jail and worker packages.
        for key in ("VIS_GATEWAY_TOKEN", "VIS_GATEWAY_RESOURCES"):
            self.env.pop(key, None)

    def registered(self):
        if not self.record.is_file():
            return None
        stat = self.record.stat()
        require(not self.record.is_symlink() and stat.st_uid == os.getuid() and stat.st_mode & 0o077 == 0,
                "The daemon registry must be private.")
        row = json.loads(self.record.read_text())
        require(row["db"] == self.db and row["host"] == "127.0.0.1"
                and type(row["port"]) is int and 0 < row["port"] <= 65535
                and type(row["pid"]) is int and row["pid"] > 0,
                "Only a managed loopback daemon for the selected database can be switched.")
        try:
            os.kill(row["pid"], 0)
        except ProcessLookupError:
            return None
        found = ready(row["port"], row["secret"])
        require(found and found["pid"] == row["pid"] and found["db"] == self.db and found["managed"],
                "The daemon is not the expected managed gateway; left it alone.")
        return row["port"], found

    def stop(self, bundle):
        sp.run([bundle / BINARY, "gateway", "stop", "--if-idle"], env=self.env,
               check=True, timeout=20, stdout=sp.DEVNULL)
        require(self.registered() is None, "The daemon is still busy. Close all clients and finish active turns.")

    def token(self):
        path = self.home / "gateway.token"
        require(path.is_file() and not path.is_symlink(), "The managed home token is not a regular file.")
        stat = path.stat()
        require(stat.st_uid == os.getuid() and stat.st_mode & 0o077 == 0, "The managed home token must be private.")
        secret = path.read_text().strip()
        require(secret, "The managed home token is empty.")
        return path, secret

    def start(self, bundle, port):
        path, token = self.token()
        logs = self.home / "logs"
        logs.mkdir(mode=0o700, exist_ok=True)
        with tempfile.NamedTemporaryFile(prefix="install-gateway-", suffix=".log", dir=logs, delete=False) as log:
            child = sp.Popen([bundle / BINARY, "gateway", "start", "--host", "127.0.0.1",
                              "--port", str(port), "--db", self.db, "--token-file", path, "--require-token"],
                             env=dict(self.env, VIS_GATEWAY_MANAGED="1"), stdin=sp.DEVNULL,
                             stdout=log, stderr=log, start_new_session=True)
        # Do not use a dummy TUI. After its lease closes, the managed daemon can stop immediately.
        try:
            deadline = time.monotonic() + 15
            while child.poll() is None and time.monotonic() < deadline:
                try:
                    response = ready(port, token)
                except (OSError, ValueError, http.client.HTTPException):
                    response = None
                if response and response.get("pid") == child.pid:
                    found = self.registered()
                    require(found and found[0] == port and found[1]["pid"] == child.pid,
                            "The new gateway did not reopen the previous port and database.")
                    check_build(found[1], (bundle / STAMP).read_text().split())
                    return
                time.sleep(0.10)
            raise ValueError(f"The new gateway did not become ready. See {Path(log.name).name} in the home logs.")
        except BaseException:
            if child.poll() is None:
                child.terminate()
                try:
                    child.wait(timeout=8)
                except sp.TimeoutExpired:
                    child.kill()
                    child.wait()
            raise

    def switch(self, prefix, name, prior):
        next_bundle = prefix / STORE / name
        found = self.registered()
        if found is None:
            activate(prefix, name, prior)
            return
        require(prior, "An unselected daemon is running. Stop it yourself before the first installation.")
        old = prefix / STORE / prior
        port, old_health = found
        check_build(old_health, (old / STAMP).read_text().split())
        _, token = self.token()
        require(ready(port, token), "The previous gateway must use the managed home token.")
        self.stop(old)
        try:
            self.start(next_bundle, port)
            activate(prefix, name, prior)
        except (OSError, ValueError, KeyError, sp.SubprocessError) as error:
            # Never stop some other daemon that acquired the database in the meantime.
            found = self.registered()
            if found is not None:
                check_build(found[1], (next_bundle / STAMP).read_text().split())
                self.stop(next_bundle)
            self.start(old, port)
            raise ValueError(f"Gateway upgrade failed; restarted the previous selection: {error}") from error


@contextmanager
def staging(prefix):
    store = prefix / STORE
    store.mkdir(mode=0o700, parents=True, exist_ok=True)
    require(not store.is_symlink() and store.stat().st_uid == os.getuid(), "Use a private release store.")
    with os.fdopen(os.open(store / ".store.lock", os.O_CREAT | os.O_RDWR | os.O_NOFOLLOW, 0o600), "r+") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        with tempfile.TemporaryDirectory(prefix=".install-", dir=store) as tmp:
            yield Path(tmp)


def install(args):
    prefix = args.install_dir.expanduser().resolve()
    with staging(prefix) as work:
        selected, prior = select(prefix)
        store = prefix / STORE
        switch = Managed().switch if args.restart else activate
        state = Path(os.getenv("VIS_HOME") or Path.home() / ".vis").expanduser().resolve()
        if args.rollback:
            require(prior, "No previous native release to select.")
            health(store / prior, work)
            with stage_runtimes(store / prior, state):
                switch(prefix, prior, selected)
            print(f"Selected previous gateway: {prior}")
            return
        bundle = work / "bundle"
        bundle.mkdir()
        target = host_target()
        unpack(acquire(args, work, target), bundle, target, args)
        public = prefix / "vis-agent"
        old = store / selected if selected else prefix
        require(not (prefix / BINARY).exists(), "Flat Vis installation found. Use a separate --install-dir.")
        launcher = args.launcher or old / "vis-agent"
        require(launcher.is_file() and os.access(launcher, os.X_OK)
                and b"# VIS_NATIVE_BUNDLE_V1" in launcher.read_bytes().splitlines(),
                "Supply the executable Vis launcher with --launcher or use an installed paired launcher.")
        shutil.copy2(launcher, bundle / "vis-agent")
        tui = args.tui or old / "vis-tui"
        if args.tui or tui.exists():
            require(tui.is_file() and os.access(tui, os.X_OK), "The TUI is not an executable file.")
            shutil.copy2(tui, bundle / "vis-tui")
            for name in ("libjsound.dylib", "libjsound.so"):
                if tui.with_name(name).is_file():
                    shutil.copy2(tui.with_name(name), bundle / name)
        health(bundle, work)
        name = "release." + uuid.uuid4().hex
        bundle.rename(store / name)
        require(not public.is_symlink(), "Use a prefix with a regular public launcher, not a symlink.")
        if not public.exists():
            staged_launcher = work / "vis-agent"
            shutil.copy2(store / name / "vis-agent", staged_launcher)
            os.link(staged_launcher, public)
        with stage_runtimes(store / name, state):
            switch(prefix, name, selected)
        print(f"Installed {args.edition}: {public} ({name})")


def main():
    env = os.environ
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("archive", nargs="?", help="Local archive or HTTPS release asset URL.")
    parser.add_argument("--install-dir", type=Path, default=env.get("VIS_INSTALL_DIR", Path.home() / ".local/bin"))
    parser.add_argument("--track", default="release", choices=("release",), help="Only the release track is supported.")
    parser.add_argument("--version", default=env.get("VIS_AGENT_VERSION"))
    parser.add_argument("--sha256", default=env.get("VIS_AGENT_SHA256"), help="Expected SHA-256 of the gateway archive.")
    parser.add_argument("--edition", default="vis-micro", choices=("vis-micro", "vis"))
    parser.add_argument("--launcher", type=Path, help="Trusted, unchanged executable Vis launcher.")
    parser.add_argument("--tui", type=Path, help="Trusted, unchanged executable Vis TUI.")
    parser.add_argument("--restart", action="store_true", help="Switch an idle managed gateway for this Vis home.")
    parser.add_argument("--rollback", action="store_true", help="Select the previous immutable bundle.")
    args = parser.parse_args()
    args.repo = env.get("VIS_REPO_SLUG", "Blockether/vis")
    if args.version:
        args.version = args.version.removeprefix("v")
    if args.sha256:
        args.sha256 = args.sha256.lower()
    try:
        require(args.version is None or VERSION.fullmatch(args.version), "Invalid --version.")
        require(args.sha256 is None or HASH.fullmatch(args.sha256), "Invalid --sha256.")
        require(re.fullmatch(r"[a-zA-Z0-9._-]+/[a-zA-Z0-9._-]+", args.repo), "Invalid VIS_REPO_SLUG.")
        require(not args.rollback or not any((args.archive, args.version, args.sha256, args.launcher, args.tui)),
                "Do not give an archive, launcher, TUI, version or hash with --rollback.")
        install(args)
    except (OSError, ValueError, KeyError, TypeError, tarfile.TarError, sp.SubprocessError) as error:
        parser.exit(1, f"vis-agent install: {error}\n")


if __name__ == "__main__":
    main()
