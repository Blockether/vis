# Council and subagents

Council writes each entry and its pings before dispatch. Group resolution uses
the session group, project, project with the same root, or a hash of the owner and
the session root, in that order. The group is not an authorization claim from the caller. A reply is
attached to the original request in the same store transaction.

## Host API

- `vis_core::council::Host` supplies active members, source facts and the file
  policy check. The default does not grant file access. Check a delegated file
  request against the effective parent rules before the child starts. The guest
  runtime must run with those rules, and must replace a child jail before the
  next call after a grant. A database row is not a file capability.
- `vis_core::agents::host_call(gateway, sid, activation, method, args)` accepts
  the bound session and run identity from the trusted host worker context, not
  from guest arguments. Bind it through `vis_tools_native::session::ToolPorts::other_callbacks`
  (`vis_guest_native::HostCalls`). Send the call to the local executor that owns
  the gateway. Drop the future on callback cancellation.
- `Turns::parent_context` supplies an active model route and input checkpoint.
  `Turns::council_members` supplies the live set. `Turns::council_turn` admits a
  stored Council entry as a turn, not an HTTP user request. Native adapters
  call `NativeTurns::attach` after they construct the `Rc<Gateway>`.
- `driver::Policy::before_send` observes the final model request at each send
  boundary. Native turns use it to save the current projection in memory.
  Delegation keeps system rules and a short text tail, without tool outputs,
  binary attachments or tool authority.

The native loop uses the Council activation to select pending pings at model
request boundaries.

## Checks

`tools/e2e/council.py` starts Council children in the jailed worker with a
scripted provider. Stage the locked packages and jail with `bin/test-env stage`.
Give the script the staged `--resources` and `--package` paths. It does not
call a live provider.
