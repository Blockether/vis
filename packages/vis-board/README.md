# Board

Track issues from all your projects on one board. In the Companion app, open
**Board** from the header. In the TUI, open it from the `C-x b o` apps list.
Filter by project to see its issues. Select an issue to edit it or move it to a
different column.

Each issue goes through the SDLC flow in six columns:

1. Backlog: the issue is recorded.
2. Review: people review the issue before work starts.
3. Ready for implementation: the issue is clear and can start.
4. Implementing: the work is in progress. A warning shows when the column
   contains more than three issues. It does not prevent a move.
5. Verification: the work is checked.
6. Done: the work is complete.

Each project folder has its own board. Board saves the boards under
`$VIS_HOME/board/` (`~/.vis/board/` by default). A board from an earlier version
moves its issues to the new columns: To do to Backlog, In progress to
Implementing, In review to Verification and Done to Done.

## Start the work of an issue

Move an issue to **Implementing** to start its work. Board then does these
steps, as the settings of the **vis-board** extension say:

1. Board makes the place of the work. **Start works in** chooses it:
   - `worktree`, the default: a new git worktree beside the project folder, for
     example `~/vis-vis-12` on the branch `board/vis-12-fix-the-login`.
   - `branch`: a new branch in the project folder. The project folder must be a
     git repository.
   - `folder`: the project folder as it is.
2. Board makes an issue in GitHub or Linear. **Sync started issues with**
   chooses `off`, the default, `github` or `linear`. GitHub uses the `gh` CLI in
   the project folder. Linear needs **Linear team key** and **Linear API key**.
   A failed sync shows in the board log, and the start goes on.
3. Board gives the issue to an agent or to a person. **Start gives the issue
   to** chooses it:
   - `agent`, the default: the issue goes to **Vis agent**. A new Vis session in
     the place of the work implements the issue and moves it to
     **Verification**. The session can cost money and changes files in that
     place.
   - `person`: the issue keeps its assignee, and no session starts.

Board saves the place, the session and the external issue with the board. If
the issue comes back to **Implementing**, Board uses the same place and sends a
new request to the same session. A move to **Done** closes the GitHub or Linear
issue. A tool call of an agent does not start an issue. A move in the Board
app does.

## Install

Use Vis 0.8.0 or later and Python 3.12 or later. Review the source, then run this command from the Vis checkout. Reload Vis.

```bash
vis-agent extension install ./packages/vis-board --global --trust
```

## Use in `py3`

In `py3`, use `board.list_issues`, `board.create_issue`, `board.change_issue`,
`board.move_issue` and `board.delete_issue` in a session. The tools change the
board of the project folder of the session. A session in a linked git worktree
changes the board of the main worktree. For example:

```python
issue = await board.create_issue("Check the build", values={"labels": ["build"]})
await board.move_issue(issue["key"], "implementing", 0)
```

The column IDs are `backlog`, `review`, `ready`, `implementing`, `verification`
and `done`. An issue key is unique in its project and stays the same when the
issue moves.

## From your code

In a synchronous Vis extension callback, search the session's project board:

```python
from blockether import vis

issues = vis.tools.board.list_issues(query="build")
```
