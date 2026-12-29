use super::{super::context::is_valid, allows, mutations};
use serde_json::{Value, json};
use vis_testkit::load_fixture;

fn in_schema(context: &Value) -> bool {
    allows("session_context", context)
}

/// A context with each field of the contract.
fn full() -> Value {
    let mut context = load_fixture("session-context");
    let more = json!({
        "scope": {"turn":1,"iter":1,"form":1},
        "budget": {"input":0,"limit":1,"compress_at":1},
        "agent": {"role":"leader","interactive":true,"parent_id":"a","leader_id":"b",
            "team_id":"c","iterations_used":0,"status":"running"},
        "environment": {"os":"linux","shell":"bash","clock":"now"},
        "project": {"kind":"git","language":"rust","vc":"git"},
        "goal": {"status":"active","objective":"x"},
        "council": {"space_ids":["a"],"pending":[{"entry_id":1,"thread_id":1,
            "author_session_id":"a","due_iteration":0}]},
        "shells": {"p1":{"command":"ls","shell":"bash","started_at":1,"uptime_ms":1,"idle_ms":0,
            "new_bytes":0,"is_tty":true},"_more":{"count":1,"items":[{"id":"p2"}]}},
        "apps": {"a":{"kind":"x"}},
        "extensions": {"b":{}},
        "symbols": {"c":1},
        "omitted_images": {"meaning":"a","recover":"b","items":[{"id":"a","filename":null,
            "scope":"t1","reason":"old"}]},
    });
    let fields = context.as_object_mut().unwrap();
    fields.extend(more.as_object().unwrap().clone());
    context["access"]["deny"] = json!({"read":["a"],"write":["b"],"exec":["c"]});
    context["access"]["network"] = json!({"allowed_domains":["a"],"denied_domains":["b"],
        "exclude_domains":["c"],"allow_private":false,"inbound_ports":[80],
        "rules":[{"host":"a","methods":["GET"],"ports":[443],
            "allow":[{"method":"POST","path":null}]}]});
    context
}

#[test]
fn a_changed_context_is_valid_when_the_contract_allows_it() {
    let base = full();
    assert!(in_schema(&base) && is_valid(&base));
    // The names in these parts must also agree with each other, which the schema only tells.
    let has_links = |change: &str| {
        [
            "/filesystem",
            "/access/filesystem",
            "/shells/_more",
            "/session/root",
        ]
        .iter()
        .any(|part| change.starts_with(part))
            || change.starts_with(" without")
    };
    let (mut exact, mut accepted) = (0, 0);
    for (change, context) in mutations(&base) {
        let allowed = in_schema(&context);
        if has_links(&change) {
            assert!(allowed || !is_valid(&context), "{change}");
        } else {
            assert_eq!(is_valid(&context), allowed, "{change}");
            exact += 1;
            accepted += usize::from(allowed);
        }
    }
    assert!(exact > 1500 && accepted > 300, "{exact} {accepted}");
}

#[test]
fn an_overlay_that_the_contract_refuses_is_invalid() {
    for (name, overlay) in load_fixture("session-context-invalid").as_object().unwrap() {
        let mut context = load_fixture("session-context");
        let fields = context.as_object_mut().unwrap();
        fields.extend(overlay.as_object().unwrap().clone());
        assert!(!is_valid(&context), "{name}");
    }
}

#[test]
fn a_context_is_a_full_view_or_a_path_alone() {
    assert!(is_valid(&json!({"cwd":"."})));
    for name in [
        "session",
        "filesystem",
        "access",
        "shells",
        "apps",
        "extensions",
    ] {
        let mut context = load_fixture("session-context");
        context.as_object_mut().unwrap().remove(name);
        assert!(!is_valid(&context), "{name}");
    }
    for (context, allowed) in [
        (json!({"cwd":"a\0b"}), true),
        (json!({"cwd":" "}), false),
        (json!({"cwd":".","apps":{}}), false),
        (json!({}), false),
        (json!([]), false),
    ] {
        assert_eq!(in_schema(&context), allowed, "{context}");
        assert!(!is_valid(&context), "{context}");
    }
}

#[test]
fn the_other_shells_are_distinct_and_have_their_count() {
    for (shells, valid) in [
        (json!({}), true),
        (
            json!({"p1":{"command":"ls","new_bytes":18_446_744_073_709_551_615_u64}}),
            true,
        ),
        (json!({"_more":{"count":0,"items":[]}}), true),
        (json!({"_more":{"count":1}}), false),
        (json!({"_more":null}), false),
        (
            json!({"_more":{"count":18_446_744_073_709_551_615_u64,"items":[]}}),
            false,
        ),
        (
            json!({"p1":{},"_more":{"count":1,"items":[{"id":"p2"}]}}),
            true,
        ),
        (
            json!({"p1":{},"_more":{"count":2,"items":[{"id":"p2"}]}}),
            false,
        ),
        (
            json!({"_more":{"count":2,"items":[{"id":"p2"},{"id":"p2"}]}}),
            false,
        ),
        (
            json!({"p1":{},"_more":{"count":1,"items":[{"id":"p1"}]}}),
            false,
        ),
    ] {
        let mut context = load_fixture("session-context");
        context["shells"] = shells;
        assert_eq!(is_valid(&context), valid, "{}", context["shells"]);
    }
}

#[test]
fn each_root_has_its_own_path_and_each_grant_a_root() {
    let base = load_fixture("session-context");
    for (left, right) in [
        ("/lib", "/lib/"),
        ("/lib/code", "/lib//./code"),
        ("/lib", "/tmp/../lib"),
        (r"C:\Lib", "c:/lib/"),
        (r"\\?\C:\Lib", "C:/lib"),
        (r"\\host\Share", r"\\HOST\share\"),
        (r"\\?\UNC\host\Share", r"\\host\share"),
    ] {
        let mut context = base.clone();
        context["filesystem"]["project"]["path"] = left.into();
        context["filesystem"]["lib"]["path"] = right.into();
        assert!(in_schema(&context));
        assert!(!is_valid(&context), "{left} and {right}");
    }
    let mut missing = base.clone();
    missing["filesystem"] = json!({});
    missing["access"]["filesystem"] = json!({});
    let mut cache = base.clone();
    cache["filesystem"]["lib"]["source"] = json!("built-in");
    let mut dangling = base.clone();
    dangling["access"]["filesystem"]["unknown"] = json!("read-only");
    for context in [&missing, &cache, &dangling] {
        assert!(in_schema(context) && !is_valid(context), "{context}");
    }
    cache["access"]["filesystem"] = json!({"project":"read-write"});
    assert!(is_valid(&cache));
    for (path, valid) in [
        ("/", true),
        ("/Lib", true),
        ("D:/", true),
        (r"\\?\C:\code", true),
        (r"\\host\share", true),
        ("relative", false),
        ("/a\0b", false),
        ("C:tmp", false),
        (r"\tmp", false),
        (r"\\host", false),
        (r"\\.\pipe\foo", false),
    ] {
        let mut context = base.clone();
        context["filesystem"]["project"]["path"] = path.into();
        assert_eq!(is_valid(&context), valid, "{path}");
    }
}
