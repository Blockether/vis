"""One wire representation for callback records on every Python engine."""

from __future__ import annotations


def record_value(
    name: str, attrs: dict, sequence: str | None = None, text: str | None = None
) -> dict:
    record = {"__vis_object__": name, "__vis_attrs__": attrs}
    if sequence is not None:
        record["__vis_sequence_field__"] = sequence
    if text is not None:
        record["__vis_text__"] = text
    return record
