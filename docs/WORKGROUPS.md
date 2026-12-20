# Workgroups in the Companion

Design proposal. No runtime or wire changes in this draft.

## What goes in the sidebar

Show **Workgroups** first and **Machines** below. Remove Pinned, stars and pin
actions. Keep search above both sections. Keep the footer fixed while the tree
scrolls. A user can collapse either section.

- A machine owns its projects. Expand a machine to see projects, then a project
  to see sessions. Two checkouts called `vis` stay distinct, even at the same path.
- A workgroup is a named view across machines. Add a whole project to follow
  its current and future sessions, or add one session to follow just that thread.
  A session may appear in several workgroups and always keeps its home.
- By default, expand a workgroup straight to sessions, newest activity first.
  Show the machine and project on each row. Keep the unread mark left of the
  title. Group results by source only on request. Do not nest workgroups.
- Count each session once per view. A direct link and a project link can both
  match it. Removing one link keeps the other. Explain why a row is still
  included. The member editor lists explicit links, including empty projects.

Example: Release follows all of Studio / vis and just the login test from
Linux / e2e. A new Studio / vis session appears automatically. Another test
from Linux / e2e stays outside Release. MacBook / vis is a separate project.

## Actions

Use **Add to workgroup** on a project or session. Allow a new name in the same
picker. The workgroup's add action offers projects and sessions with machine
labels. Search spans authorized machines. Opening a result uses its own gateway.

**New session** needs one destination. Use the only linked project when there
is exactly one and show its name. Otherwise ask for a machine and project.
Never infer the destination from the most recent session. A link to a single
session does not grant project membership.

Removing a link, archiving a workgroup or deleting it changes only the view.
Keep sessions, files and projects intact. Source archives stay out of the
default list. A direct session link follows the session when it changes project
on its machine. A project link follows the project when its folder changes.

## Data and cutover

Today a session has one local `group_id`. Group creation resolves a project
and group deletion can delete sessions. See the [gateway group routes](../crates/gateway/vis-gateway-core/src/routes/groups.rs)
and [Companion types](../apps/vis-companion/src/lib/types.ts). Reusing that
single field cannot express overlapping views.

Use one workgroup model with a name, color, order, archive state and a set of
typed links. Each link needs a stable machine identity, owner scope, target
kind and target ID. A path, display name or connection URL can change.
Resolve links on the Companion with each machine's own credentials. Never
forward a device token to another machine. Merge paged reads by source and
deduplicate before counting. Do not report a page length as a total.

Proposed persistence: one selected gateway stores the user's workgroup
definitions. Each client pairs with that gateway to share the same views.
Cache the last known definitions for offline reading. If that gateway is
unavailable, keep machine browsing usable and disable membership edits.
Confirm the storage choice and stable machine identity before implementation.
No new storage or credentials on the relay.

Import each existing group once, preserving its name, color, archive state and
all member sessions, including those outside the first page. Keep equal names
separate. Import existing favorites as direct links in one ordinary, editable
workgroup called Saved, only if favorites exist. Preserve rank within each
source for the imported links. Use source IDs to make retries safe. Retire
the old controls and membership writes at cutover. Verify archived sessions
stay hidden and no project data is deleted. Define the contract, migration,
gateway, SDK and Companion changes together before shipping.

## Checks for the prototype

1. Compare a flat workgroup, a workgroup grouped by source, and a view with
   projects visible only in the picker. Use the same machines and sessions.
2. With 24 machines, find a session by title and disambiguate equal project
   names without opening each machine. Keep open branches and scroll position.
3. Disconnect one source. Mark it offline, keep its links and show the other
   machines. On lost access, hide private data. Never reconnect by name.
4. Add a project and one of its sessions. Remove the project. Only the direct
   link remains. Delete the workgroup and find the session under its machine.
5. On a narrow phone, opening an empty branch adds no gap. Search focus alone
   leaves the footer in place. Statistics stays at the right edge.
