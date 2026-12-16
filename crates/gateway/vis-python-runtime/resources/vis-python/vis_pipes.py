"""Keep inherited worker pipes separate from guest standard I/O."""

import os


def control_pipes():
    """Keep the protocol handles away from guest standard I/O."""
    reader = os.fdopen(os.dup(0), "rb")
    writer = os.fdopen(os.dup(1), "wb")
    empty, end = os.pipe()
    os.close(end)
    try:
        os.dup2(empty, 0)
        # Native writes to stdout are diagnostics, never protocol bytes.
        os.dup2(2, 1)
    finally:
        os.close(empty)
    return reader, writer
