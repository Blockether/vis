# Council and subagents

Council saves entries and pings before dispatch. It derives the group from the session group, project, project with the same root, or session root, in that order. The caller cannot claim a group for authorization. Replies attach to their request in one transaction.

## Host API

| Interface | Role |
| --- | --- |
| `vis_core::council::Host` | Supplies active members, source facts and file policy. File access is denied by default. Check delegation against effective parent rules before launch. The child runs under those rules and needs a new jail before its next call after a grant. A database row alone grants no file access. |
| `vis_core::agents::host_call(gateway, sid, activation, method, args)` | Takes session and run identity from trusted worker context. Bind `vis_guest::native::HostCalls` through `vis_tools::native::ToolPorts::other_callbacks`. Run on the gateway's local executor and drop the future on cancellation. |
| `Turns::parent_context`, `Turns::council_members`, `Turns::council_turn` | Supply the model route and input checkpoint, list live members, and admit stored entries as turns outside HTTP admission. Call `NativeTurns::attach` after creating `Rc<Gateway>`. |
| `driver::Policy::before_send` | Sees the final model request at each send. Native turns save the projection in memory. The native loop selects pending pings by Council activation at model request boundaries. Delegation carries system rules and a short text tail. It leaves out tool outputs, binary attachments and tool authority. |

## Checks

Stage the locked packages and jail with `bin/test-env stage`. Pass `--resources` and `--package` to `tools/e2e/council.py` to test jailed children with a scripted provider.
