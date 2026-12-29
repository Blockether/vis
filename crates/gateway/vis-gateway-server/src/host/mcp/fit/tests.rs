use super::*;
use crate::host::{
    callbacks::Bindings,
    runtime::{bindings, catalog},
};
use serde_json::json;
use vis_contract::runtime::ToolParameterKind;
use vis_guest::{
    CallId, Namespace,
    runtime::{
        ToolBinding,
        services::discovery::{Apropos, Doc, Facts},
    },
};

/// A server with `count` tools of six fields, each with `prose` bytes of help.
fn server(alias: &str, count: usize, prose: usize) -> Server {
    let tool = |i: usize| McpTool {
        id: format!("{alias}.create_issue_{i}"),
        server: alias.into(),
        tool: format!("create-issue-{i}"),
        kind: McpKind::Tool,
        params: ["owner", "repo", "title", "state", "page", "per_page"]
            .iter()
            .enumerate()
            .map(|(at, name)| {
                let kind = if at < 2 {
                    ToolParameterKind::PositionalOrKeyword
                } else {
                    ToolParameterKind::KeywordOnly
                };
                ToolParameter {
                    kind,
                    ..ToolParameter::new(*name, at < 2)
                }
            })
            .collect(),
        summary: format!("Create issue {i}."),
        detail: format!(
            "Parameters:\n- owner (string, required)\n{}",
            "x".repeat(prose)
        ),
        rest: None,
    };
    Server {
        name: alias.into(),
        alias: alias.into(),
        tools: (0..count).map(tool).collect(),
    }
}

fn others() -> Vec<ToolBinding> {
    let mut rows = bindings::with_session_services(vec![], true);
    rows.extend(bindings::session_services(true));
    rows
}

fn room() -> usize {
    catalog::mcp_room(others())
}

/// The bytes of the frame that configures a worker with these tools.
fn frame(tools: Vec<McpTool>) -> usize {
    let mut session = Bindings::default();
    session.mcp_tools = tools;
    let rows = others().into_iter().chain(session.declarations());
    let catalog = catalog::Catalog::new(rows).unwrap();
    let context = vis_testkit::load_fixture("session-context");
    let frame =
        json!({"id":7,"op":"configure","revision":3,"context":context,"tools":catalog.tools()});
    vis_testkit::validate_schema("runtime-session", "configure", &frame).unwrap();
    frame.to_string().len()
}

/// Keeps the call that it gets.
#[derive(Default)]
struct Kept(Lock<Option<SessionCall>>);

impl SessionCalls for Kept {
    fn call(
        &self,
        request: SessionRequest,
        _: CallbackCancel,
    ) -> Result<Result<Answer, Error>, HostFailure> {
        self.0.set(request.call.ok());
        Ok(Ok(Answer::Text(String::new())))
    }
}

/// The call that the session gets after the gateway added its pages.
fn helped(help: &Arc<Help>, call: SessionCall) -> SessionCall {
    let kept = Arc::<Kept>::default();
    let calls = Helped {
        calls: kept.clone(),
        help: Arc::clone(help),
    };
    let request = SessionRequest {
        caller: Namespace("worker".into()),
        active_block: CallId("block".into()),
        id: 1.try_into().unwrap(),
        call: Ok(call),
    };
    calls
        .call(request, CallbackCancel::default())
        .unwrap()
        .unwrap();
    kept.0.replace(None).unwrap()
}

/// What the worker knows itself.
fn known() -> Facts {
    let mut facts = Facts::default();
    let name = "srv.call_tool";
    facts.names.push(name.into());
    facts.docs.set(name.into(), "Call one.".into());
    facts
}

/// The facts that `doc` reads.
fn doc(help: &Arc<Help>, target: &str) -> Facts {
    let ask = Doc {
        facts: known(),
        target: target.into(),
        ..Doc::default()
    };
    match helped(help, SessionCall::Doc(ask)) {
        SessionCall::Doc(ask) => ask.facts,
        other => panic!("another call: {other:?}"),
    }
}

/// The facts that `apropos` reads.
fn apropos(help: &Arc<Help>, pattern: &str) -> Facts {
    let ask = Apropos {
        facts: known(),
        pattern: pattern.into(),
    };
    match helped(help, SessionCall::Apropos(ask)) {
        SessionCall::Apropos(ask) => ask.facts,
        other => panic!("another call: {other:?}"),
    }
}

#[test]
fn any_number_of_mcp_tools_fits_into_one_configure_frame() {
    let limit = vis_guest::native::session_peer::wire::Limits::default().configure_bytes;
    for (count, prose) in [
        (50, 200),
        (180, 200),
        (180, 2_000),
        (500, 200),
        (2_000, 5_000),
    ] {
        for servers in [1, 10] {
            let all: Vec<_> = (0..servers)
                .map(|at| server(&format!("srv{at}"), count / servers, prose))
                .collect();
            let bound = fit(all, room());
            let reached = bound
                .pages
                .iter()
                .filter(|page| page.call.is_some())
                .count();
            let own = bound
                .tools
                .iter()
                .filter(|tool| !tool.tool.is_empty())
                .count();
            assert_eq!(own + reached, count, "{count} tools of {servers} servers");
            let bytes = frame(bound.tools);
            assert!(
                bytes <= limit,
                "{count} tools of {servers} servers: {bytes}"
            );
        }
    }
}

#[test]
fn a_session_with_few_tools_keeps_their_help_in_the_worker() {
    let before: Vec<_> = server("srv", 20, 2_000).tools;
    let bound = fit(vec![server("srv", 20, 2_000)], room());
    assert!(bound.pages.is_empty());
    assert_eq!(format!("{:?}", bound.tools), format!("{before:?}"));
}

#[test]
fn the_measured_size_is_the_size_on_the_wire() {
    let tools = server("srv", 9, 300).tools;
    let bare = frame(vec![]);
    assert_eq!(size(&tools), frame(tools.clone()) - bare);
}

#[test]
fn the_gateway_keeps_the_help_before_a_server_loses_its_functions() {
    let bound = fit(vec![server("srv", 100, 3_000)], room());
    assert_eq!(bound.tools.len(), 100);
    assert!(
        bound
            .tools
            .iter()
            .all(|tool| !tool.detail.contains("Parameters"))
    );
    let help = Arc::<Help>::default();
    help.set(bound.pages);
    let facts = doc(&help, " srv.create_issue_7 ");
    let text = facts.docs.get("srv.create_issue_7").unwrap();
    assert!(text.contains("- owner (string, required)"));
    assert_eq!(
        facts.calls.names().count(),
        0,
        "the worker knows the signature"
    );
    assert_eq!(facts.docs.names().count(), 2);
    assert_eq!(apropos(&help, "issue").docs.names().count(), 101);
}

#[test]
fn only_the_largest_server_gets_one_function_for_its_tools() {
    let mut large = server("large", 1_500, 100);
    large.tools[3].rest = Some("extra".into());
    large.tools[3].detail = format!("[secret:PW]\n\n{}End.", rest_note("extra"));
    large.tools.push(McpTool {
        kind: McpKind::Prompt,
        id: "large.prompts.review".into(),
        tool: "review".into(),
        params: vec![],
        ..large.tools[0].clone()
    });
    let bound = fit(vec![server("small", 20, 100), large], room());
    let ids: Vec<_> = bound.tools.iter().map(|tool| tool.id.as_str()).collect();
    assert_eq!(
        ids[..3],
        [
            "large.call_tool",
            "large.get_prompt",
            "small.create_issue_0"
        ]
    );
    assert_eq!(ids.len(), 22);
    assert!(bound.tools[0].summary.contains("1500 MCP tools"));

    let help = Arc::<Help>::default();
    help.set(bound.pages);
    let call = r#"large.call_tool("create-issue-3", {"owner": ..., "repo": ...})"#;
    let facts = doc(&help, "Large.create_issue_3");
    assert_eq!(facts.calls.get("large.create_issue_3"), Some(call));
    let text = "Create issue 3.\n\n[secret PW]\n\nEnd.";
    assert_eq!(facts.docs.get("large.create_issue_3"), Some(text));
    // One line of `apropos` shows the name, the call and the summary.
    let facts = apropos(&help, "issue");
    let line = format!("{call}: {text}");
    assert_eq!(facts.docs.get("large.create_issue_3"), Some(line.as_str()));
    let prompt = facts.docs.get("large.prompts.review").unwrap();
    assert!(
        prompt.starts_with(r#"large.get_prompt("review"): "#),
        "{prompt}"
    );
}

#[test]
fn a_server_without_room_is_left_out_and_named() {
    let bound = fit(vec![server("one", 2, 9), server("two", 2, 9)], 700);
    let ids: Vec<_> = bound.tools.iter().map(|tool| tool.id.as_str()).collect();
    assert_eq!(ids, ["one.call_tool"]);
    let help = Arc::<Help>::default();
    help.set(bound.pages);
    let facts = doc(&help, "two");
    let text = facts.docs.get("two").unwrap();
    assert!(text.contains("MCP server two is left out"), "{text}");
}
