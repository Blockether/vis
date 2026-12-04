"""Install the one shared extension SDK with an explicit host or no host access."""

import importlib
import importlib.machinery
import importlib.util
import os
import sys
from dataclasses import replace
from threading import RLock, Thread
from types import ModuleType

# The JVM stages the SDK here; the native host pins its verified sidecar root.
_ENGINE = os.path.join(os.path.dirname(os.path.abspath(__file__)), "vis_engine")

# A native build ships the packages that the SDK engine imports here (#405).
_PACKAGES = os.path.join(sys.base_prefix, "lib", "vis-sdk-packages")

_INSTALL_LOCK = RLock()
_threads_installed = False


def _add_packages():
    """Add the bundled SDK packages last, so packages that the user installs win."""
    if os.path.isdir(_PACKAGES) and _PACKAGES not in sys.path:
        sys.path.append(_PACKAGES)


def load():
    """Import the worker's SDK package, before installed SDK copies."""
    _add_packages()
    from pkgutil import extend_path

    try:
        parent = importlib.import_module("blockether")
    except ModuleNotFoundError as missing:
        if missing.name != "blockether":
            raise
        parent = ModuleType("blockether")
        parent.__path__ = []
        parent.__spec__ = importlib.machinery.ModuleSpec(
            parent.__name__, None, is_package=True
        )
        sys.modules[parent.__name__] = parent
    staged = os.path.join(_ENGINE, "blockether")
    paths = list(parent.__path__)
    if not paths or paths[0] != staged:
        paths = extend_path(paths, parent.__name__)
        parent.__path__ = [staged, *(path for path in paths if path != staged)]
    return importlib.import_module("blockether.vis")


def inherit_thread_binding():
    """Keep the owner of a new extension thread, but not its callback authority."""
    global _threads_installed
    with _INSTALL_LOCK:
        if _threads_installed:
            return
        from blockether.vis._binding import bind, current

        start = Thread.start

        def start_with_binding(thread):
            binding = current.get()
            target = getattr(thread, "_target", None)
            # Executors copy context per job, not for the lifetime of their workers.
            in_pool = getattr(target, "__module__", "") == "concurrent.futures.thread"
            if binding is not None and binding.flavor == "host" and not in_pool:
                run = thread.run

                def bound_run():
                    try:
                        with bind(replace(binding, call=None)):
                            return run()
                    finally:
                        thread.run = run

                thread.run = bound_run
                try:
                    return start(thread)
                except BaseException:
                    thread.run = run
                    raise
            return start(thread)

        Thread.start = start_with_binding
        _threads_installed = True
