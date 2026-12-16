"""Locate the runtime and test inputs in the Vis checkout."""

import asyncio
from inspect import iscoroutine
from pathlib import Path

SDK = Path(__file__).resolve().parents[1]
RUNTIME = SDK.parent
VIS = SDK.parents[3]
CONTRACT = VIS / "contract"


def call_example(handler, /, *args, **kwargs):
    """Run an example handler from the Vis manual."""
    result = handler(*args, **kwargs)
    return asyncio.run(result) if iscoroutine(result) else result
