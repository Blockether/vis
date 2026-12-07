# Council and subagents

Council writes each entry and its pings before dispatch. Group resolution uses
the session group, project, project with the same root, or workspace ID in that
order. The group is not an authorization claim from the caller. A reply is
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
request boundaries. Browser builds use the same route and durable table
contracts, but still need a browser `Turns` owner to launch child execution.

## Checks

The recorded golden exchanges cover the idle route sets. The native
loopback provider test starts two children and waits on a question, its answer,
and both attempt records. Use:

```sh
cargo build -j2 -p vis-gateway --features golden-test --bin vis-micro
cargo build -j2 -p vis-golden
python3 tools/golden/check-council.py target/debug/vis-micro target/debug/vis-golden
```

Both route sets match with fixture routing. The stock offline binary returns a
503 at session creation, so the sets do not yet gate the stock release replay.
This test does not load a guest interpreter or call a live provider.
