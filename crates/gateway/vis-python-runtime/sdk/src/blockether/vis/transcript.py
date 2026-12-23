"""Hold the steps of one turn by the client rule of the transcript model.

The gateway owns the steps. A client replaces them by id and never infers a
state. Events, attach and reads use one step shape, `types.Step`.
"""

from __future__ import annotations

from collections.abc import Mapping
from typing import TYPE_CHECKING, Any

from blockether.vis._backend._streams import _TURN_TERMINAL_EVENTS
from blockether.vis._backend._transport import Event

if TYPE_CHECKING:
    pass

__all__ = ["TurnTranscript"]


def _run(data: Mapping[str, Any]) -> dict[str, Any]:
    """Return the run of the step when the event names one."""
    return {"run": data["run"]} if data.get("run") else {}


class TurnTranscript:
    """The held steps of one turn.

    Give `apply` each event and `attach` the `turn` of each `session.attached`.
    Both return the positions to read. Read them with
    `client.routes.get_session_turn_steps` and give the reply to `read`.

    ```python
    held = TurnTranscript(turn.id)
    for event in session.events(cursor=turn.cursor):
        if stale := held.apply(event):
            query = {"positions": ",".join(map(str, stale))}
            held.read(
                client.routes.get_session_turn_steps(session.id, turn.id, query=query)
            )
    ```

    A `cancelled` or `interrupted` block with neither `started_at` nor `duration_ms`
    never ran. Show it as not run.

    `start` is the start of the turn. When `is_start_truncated` is true, the gateway
    cut its text: read the whole request with `session.turn(turn.id)["request"]`.
    """

    def __init__(self, turn_id: str) -> None:
        self.turn_id = turn_id
        self._steps: dict[int, dict[str, Any]] = {}
        self._stale: set[int] = set()
        self._start: Mapping[str, Any] | None = None
        self._is_start_truncated = False

    @property
    def start(self) -> Mapping[str, Any] | None:
        """The held start of the turn, or `None` before one arrives."""
        return self._start

    @property
    def is_start_truncated(self) -> bool:
        """Whether the gateway cut text from `start`. A cut start never replaces a whole one."""
        return self._is_start_truncated

    @property
    def steps(self) -> tuple[Mapping[str, Any], ...]:
        """The held steps in position order. Do not change them."""
        return tuple(self._steps[position] for position in sorted(self._steps))

    @property
    def stale(self) -> tuple[int, ...]:
        """The positions to read."""
        return tuple(sorted(self._stale))

    def apply(self, event: Event | Mapping[str, Any]) -> tuple[int, ...]:
        """Apply one event and return the positions to read.

        Events of other turns and events without transcript data change nothing.
        """
        if isinstance(event, Event):
            kind, turn_id, data = event.type, event.turn_id, event.data
        else:
            kind, turn_id, data = event.get("type"), event.get("turn_id"), event
        if turn_id != self.turn_id:
            return self.stale
        if kind == "turn.started":
            self._start, self._is_start_truncated = data, False
        elif kind == "step.updated":
            if previous := data.get("previous"):
                self._compare(previous)
            step = data["step"]
            held = self._steps.get(step["position"])
            if held is None or step["revision"] > held["revision"]:
                self._replace(step)
        elif kind == "block.updated":
            if held := self._base(data):
                self._block(held, data)
        elif kind == "step.text":
            if held := self._base(data):
                self._text(held, data)
        elif kind == "event.elided":
            # The event did not fit the stream: read the step that it names.
            if step_id := data.get("step_id"):
                self._stale.add(int(step_id.rpartition(":")[2]))
        elif kind in _TURN_TERMINAL_EVENTS:
            for revision in data.get("steps") or ():
                self._compare(revision)
        return self.stale

    def attach(self, turn: Mapping[str, Any] | None) -> tuple[int, ...] | None:
        """Apply the `turn` of `session.attached` and return the positions to read.

        Return `None` when `turn` is null or another turn: read the whole turn,
        without `positions`, once.
        """
        if turn is None or turn["turn_id"] != self.turn_id:
            self._stale.update(self._steps)
            return None
        is_cut = turn.get("is_start_truncated", False)
        if not is_cut or self._start is None:
            self._start, self._is_start_truncated = turn["start"], is_cut
        listed = {row["position"] for row in turn["steps"]}
        for position in [p for p in self._steps if p not in listed]:
            del self._steps[position]
        self._stale &= listed
        if step := turn.get("open_step"):
            self._replace(step)
        for revision in turn["steps"]:
            self._compare(revision)
        return self.stale

    def read(self, reply: Mapping[str, Any]) -> tuple[int, ...]:
        """Apply a `turn_steps` reply and return the positions still to read.

        A read step replaces the held one unless a newer event arrived first.
        """
        if reply["turn_id"] != self.turn_id:
            return self.stale
        for step in reply["steps"]:
            position = step["position"]
            held = self._steps.get(position)
            if (
                held is None
                or position in self._stale
                or step["revision"] >= held["revision"]
            ):
                self._replace(step)
        # A step that the gateway does not have is gone.
        for position in self._stale - {row["position"] for row in reply["revisions"]}:
            self._steps.pop(position, None)
            self._stale.discard(position)
        return self.stale

    def _replace(self, step: Mapping[str, Any]) -> None:
        self._steps[step["position"]] = dict(step)
        self._stale.discard(step["position"])

    def _compare(self, revision: Mapping[str, Any]) -> None:
        held = self._steps.get(revision["position"])
        if held is None or (held["revision"], held["status"]) != (
            revision["revision"],
            revision["status"],
        ):
            self._stale.add(revision["position"])
            if held is not None and revision["status"] != "running":
                self._close(held, revision["status"])

    def _close(self, held: Mapping[str, Any], status: str) -> None:
        """Show the state that the gateway named until the read brings the step."""
        self._steps[held["position"]] = {
            **held,
            "status": status,
            "blocks": [
                {**block, "status": status} if block["status"] == "running" else block
                for block in held["blocks"]
            ],
        }

    def _base(self, data: Mapping[str, Any]) -> dict[str, Any] | None:
        """Return the held step that `data` changes, or mark it to read."""
        position = int(data["step_id"].rpartition(":")[2])
        held = self._steps.get(position)
        if held is not None and data["revision"] <= held["revision"]:
            return None
        if held is None or held["revision"] != data["base_revision"]:
            self._stale.add(position)
            return None
        return held

    def _block(self, held: Mapping[str, Any], data: Mapping[str, Any]) -> None:
        blocks = {block["index"]: block for block in held["blocks"]}
        block = dict(data["block"])
        if (row_ids := data.get("row_ids")) is not None:
            # The event has only the changed Activity rows.
            base = blocks.get(block["index"], {}).get("activity") or {}
            rows = {row["id"]: row for row in base.get("rows", ())}
            rows.update({row["id"]: row for row in block["activity"]["rows"]})
            if not all(row_id in rows for row_id in row_ids):
                self._stale.add(held["position"])
                return
            block["activity"] = {
                **block["activity"],
                "rows": [rows[row_id] for row_id in row_ids],
            }
        blocks[block["index"]] = block
        self._replace(
            {
                **held,
                **_run(data),
                "revision": data["revision"],
                "blocks": [blocks[index] for index in sorted(blocks)],
            }
        )

    def _text(self, held: Mapping[str, Any], data: Mapping[str, Any]) -> None:
        field = data["field"]
        units = held.get(field, "").encode("utf-16-le", "surrogatepass")
        offset = 2 * data["offset"]
        if offset > len(units):
            self._stale.add(held["position"])
            return
        head = units[:offset].decode("utf-16-le", "surrogatepass")
        self._replace(
            {
                **held,
                **_run(data),
                "revision": data["revision"],
                field: head + data["text"],
            }
        )
