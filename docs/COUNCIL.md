# Council and subagents

Council saves entries and pings before dispatch. A new thread names a Space of the session, or uses its only one. Subagent traffic uses a private log of the parent session. The caller cannot claim a Space it is not in. Replies attach to their request in one transaction.

## Host API

| Interface | Role |
| --- | --- |
| `vis_gateway_core::council::Host` | Supplies active members and source facts. A child runs under the file rules of its session, the same rules as its leader. |
| `vis_gateway_core::agents::host_call(gateway, sid, activation, method, args)` | Takes session and run identity from trusted worker context. Bind `vis_tools::worker::host::HostCalls` through `vis_tools::native::ToolPorts::other_callbacks`. Run on the gateway's local executor and drop the future on cancellation. |
| `Turns::parent_context`, `Turns::council_members`, `Turns::council_turn` | Supply the model route and input checkpoint, list live members, and admit stored entries as turns outside HTTP admission. Call `NativeTurns::attach` after creating `Rc<Gateway>`. |
| `driver::Policy::before_send` | Sees the final model request at each send. Native turns save the projection in memory. The native loop selects pending pings by Council activation at model request boundaries. Delegation carries system rules and a short text tail. It leaves out tool outputs, binary attachments and tool authority. |
