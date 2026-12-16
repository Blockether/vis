"""Keep shipped bytecode optional for the package's Python imports."""

import os
import sys
from importlib.machinery import (
    BYTECODE_SUFFIXES,
    EXTENSION_SUFFIXES,
    SOURCE_SUFFIXES,
    ExtensionFileLoader,
    FileFinder,
    SourceFileLoader,
    SourcelessFileLoader,
)


class _PackageSourceLoader(SourceFileLoader):
    def get_code(self, fullname):
        try:
            return super().get_code(fullname)
        except (EOFError, ImportError, TypeError, ValueError):
            # A checked header can be valid even when the code body is not.
            # SourceFileLoader rejects non-code objects with ImportError.
            return self.source_to_code(self.get_data(self.path), self.path)


def install(guest, sdk=None):
    """Use the fallback only for the bundled guest sources and SDK."""
    guest_path = os.fspath(guest)
    guest = os.path.normcase(os.path.abspath(guest_path))
    sdk = os.path.normcase(os.path.abspath(sdk)) if sdk else None
    finder = FileFinder.path_hook(
        (ExtensionFileLoader, EXTENSION_SUFFIXES),
        (_PackageSourceLoader, SOURCE_SUFFIXES),
        (SourcelessFileLoader, BYTECODE_SUFFIXES),
    )

    def hook(path):
        root = os.path.normcase(os.path.abspath(path))
        if root == guest or sdk and (root == sdk or root.startswith(sdk + os.sep)):
            return finder(path)
        raise ImportError

    sys.path_hooks.insert(0, hook)
    # Importing this helper already cached the default finder for its directory.
    sys.path_importer_cache.pop(guest_path, None)
