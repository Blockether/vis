"""Return a decision from an operation hook."""

from __future__ import annotations

from collections.abc import Mapping, Sequence

from blockether.vis._contracts import rule
from blockether.vis._ops import operation
from blockether.vis._wire import JSONObject

__all__ = ["block", "repair", "env"]


@operation("hooks.block")
def block(reason: object, hint: object = None) -> JSONObject:
    """Refuse the operation and give a reason."""
    ...


@operation("hooks.repair")
def repair(source: str, *, notes: Sequence[str]) -> JSONObject:
    """Return corrected source and describe the changes."""
    ...


@operation("hooks.env")
def env(variables: Mapping[str, str | None]) -> JSONObject:
    """Allow the operation with changes to its environment."""
    ...


def _block(reason: object, hint: object = None) -> JSONObject:
    """Refuse the call a `before` op hook is deciding.

    The model reads `reason` as the tool failure. `hint` tells it what to do next;
    without one, the failure advises asking the user before a retry.
    """
    refusal: JSONObject = {
        "marker": rule("gateway", "hook_block", "properties", "marker")["const"],
        "reason": str(reason),
    }
    if hint is not None:
        refusal["hint"] = str(hint)
    return refusal


def _repair(source: str, *, notes: Sequence[str]) -> JSONObject:
    """Return repaired source from a before hook, without writing or running it.

    Only patch accepts this decision. Vis repairs py3 blocks
    itself with parinferish. The host validates the request and reports the
    notes with the result. A patch still checks the complete original file
    before it writes the repaired text once.
    """
    if not isinstance(source, str):
        raise TypeError("Repair source must be a string")
    if (
        not isinstance(notes, (tuple, list))
        or not notes
        or not all(isinstance(note, str) and note.strip() for note in notes)
    ):
        raise ValueError("Repair notes must be a non-empty sequence of strings")
    return {
        "marker": rule("gateway", "hook_repair", "properties", "marker")["const"],
        "source": source,
        "notes": list(notes),
    }


def _env(variables: Mapping[str, str | None]) -> JSONObject:
    """Allow the call a `before` op hook is deciding, with more environment variables.

    The tool reads them with `call_env()` and gives them to the processes that
    it starts. `clj.repl_start` gives them to the REPL JVM. A name mapped to None
    is unset in that process.
    """
    if not isinstance(variables, Mapping) or not variables:
        raise ValueError("hooks.env requires a non-empty mapping")
    for name, value in variables.items():
        if not isinstance(name, str) or not name.strip() or "=" in name:
            raise ValueError("hooks.env names must be nonblank text without '='")
        if value is not None and not isinstance(value, str):
            raise ValueError(f"hooks.env value of {name} must be text or None")
    return {
        "marker": rule("gateway", "hook_env", "properties", "marker")["const"],
        "env": dict(variables),
    }
