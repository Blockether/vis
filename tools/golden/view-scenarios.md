# View and App replay plans

The recordings in `tests/golden/` are recorded golden exchanges. The files
under `tools/golden/releases/0.8.8/` record the 0.8.8 release (build
`ef423ac8e854`). The session plans use the loopback
test provider only for session setup. They do not start a turn.

| Plan | Cases |
| --- | --- |
| `view-live-owner` | Owner and non-owner, watch, patch, activation, event page and stream, repeated close |
| `view-input-receipt` | Pending form, receipt ownership, submission, cancellation |
| `app-submit-archive` | Global App summary, repeated Send key, delivery, reply, archive and listing |

Add these cases when the runner can make more than one request at a time:
private validation with a waiting submit (including timeout), a legacy canvas
with shared card and thread IDs, and a log read that crosses the display window.
