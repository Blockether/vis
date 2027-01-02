"""One read-only operator grant. The verified CLI keeps custody of credentials."""

from __future__ import annotations

import re
import shutil
import subprocess
from pathlib import Path
from threading import Lock

from blockether.vis import _binding
from blockether.vis._backend._native_auth import Denied
from blockether.vis._backend._transport import Response


def remote_alias(alias: str) -> str:
    if (
        not isinstance(alias, str)
        or alias == "local"
        or not re.fullmatch("[a-z][a-z0-9-]{0,30}", alias)
    ):
        raise ValueError("invalid REMOTE alias")
    return alias


class OperatorSession:
    def __init__(self, alias: str | None, timeout: float) -> None:
        self._alias = alias
        self._timeout = timeout
        self._lock = Lock()
        self._generation: object | None = None
        self._grant = ""
        self._command: list[str] = []

    def _run(self, action: str, argument: str, timeout: float) -> bytes:
        binding = _binding.current.get()
        if binding and (binding.flavor == "host" or binding.call is not None):
            raise Denied
        try:
            reply = subprocess.run(
                [*self._command, action, argument],
                stdin=subprocess.DEVNULL,
                stdout=subprocess.PIPE,
                stderr=subprocess.DEVNULL,
                timeout=timeout,
                check=False,
            )
        except subprocess.TimeoutExpired:
            raise TimeoutError from None
        if reply.returncode == 3:
            raise Denied
        if reply.returncode:
            raise OSError
        return reply.stdout

    def login(self) -> object:
        with self._lock:
            executable = shutil.which("vis")
            if not executable or not Path(executable).is_absolute():
                raise OSError
            gateway = (
                [] if self._alias is None else ["--gateway", remote_alias(self._alias)]
            )
            self._command = [executable, *gateway, "sdk"]
            grant = self._run("check", "projects-read", self._timeout)
            if not re.fullmatch(rb"[a-f0-9]{32}\n", grant):
                raise ValueError
            self._grant = grant[:-1].decode("ascii")
            self._generation = object()
            return self._generation

    def _active(self, generation: object) -> None:
        if self._generation is None or self._generation is not generation:
            raise Denied

    def _verify(self, generation: object) -> None:
        self._active(generation)
        if (
            self._run("check", "projects-read", self._timeout)
            != (self._grant + "\n").encode()
        ):
            raise Denied

    def check(self, generation: object) -> None:
        with self._lock:
            self._verify(generation)

    def renew(self, generation: object) -> object:
        with self._lock:
            self._verify(generation)
            self._generation = object()
            return self._generation

    def logout(self, generation: object) -> None:
        with self._lock:
            if self._generation is generation:
                self._generation = None
                self._grant = ""

    def projects(self, generation: object, timeout: float) -> Response:
        with self._lock:
            self._active(generation)
            data = self._run("projects-list", self._grant, timeout)
            return Response(200, data, {"content-type": "application/json"})
