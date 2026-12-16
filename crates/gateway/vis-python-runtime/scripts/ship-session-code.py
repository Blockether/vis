"""Compile the bundled session imports for this interpreter."""

import py_compile
import sys
from pathlib import Path


def main(package):
    for source in sorted((package / "vis-python").glob("session_*.py")):
        # The entry script is executed directly; CPython does not load its cache.
        if source.name != "session_peer.py":
            py_compile.compile(
                str(source),
                dfile=source.relative_to(package).as_posix(),
                doraise=True,
                invalidation_mode=py_compile.PycInvalidationMode.CHECKED_HASH,
            )


if __name__ == "__main__":
    main(Path(sys.argv[1]))
