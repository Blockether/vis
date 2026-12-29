"""Send stdlib log records from a host binding to Vis."""

from __future__ import annotations

import logging
from contextvars import ContextVar
from threading import Lock
from typing import TYPE_CHECKING, cast

from blockether.vis._binding import current

if TYPE_CHECKING:
    from blockether.vis._backend.host import HostBackend

_delivering = ContextVar("blockether.vis.logging", default=False)
_lock = Lock()


class _VisHandler(logging.Handler):
    def createLock(self) -> None:
        # Do not hold a process-wide lock while a package waits on the host.
        self.lock = None

    def handle(self, record: logging.LogRecord) -> bool:
        # Python 3.13+ `Handler.handle` runs `with self.lock:`, and the lock is None.
        result = self.filter(record)
        if isinstance(result, logging.LogRecord):
            record = result
        if result:
            self.emit(record)
        return bool(result)

    def emit(self, record: logging.LogRecord) -> None:
        binding = current.get()
        if binding is None or binding.flavor != "host" or _delivering.get():
            return
        token = _delivering.set(True)
        try:
            cast("HostBackend", binding.backend).log(
                record.levelname.lower(), self.format(record), binding.owner
            )
        except Exception:
            # The host can close before its last background log arrives.
            self.handleError(record)
        finally:
            _delivering.reset(token)


def install() -> None:
    """Add one handler for the worker's bound extension log records."""
    with _lock:
        root = logging.getLogger()
        if not any(isinstance(handler, _VisHandler) for handler in root.handlers):
            root.addHandler(_VisHandler())
            if root.level == logging.WARNING:
                root.setLevel(logging.INFO)
