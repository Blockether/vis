use super::{super::context::Context, allows, mutations};
use serde_json::{Value, json};
use vis_testkit::load_fixture;

/// Whether a context can say this, and a block can get it.
fn is_valid(context: &Value) -> bool {
    serde_json::from_value(context.clone()).is_ok_and(|context: Context| context.is_valid())
}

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
        "project": {"kind":"single","language":"rust","vc":"git"},
        "goal": {"status":"active","objective":"x"},
        "council": {"space_ids":["a"],"pending":[{"entry_id":1,"thread_id":1,
            "author_session_id":"a","due_iteration":0}]},
        "shells": {"p1":{"command":"ls","shell":"bash","started_at":1,"uptime_ms":1,"idle_ms":0,
            "new_bytes":0,"is_tty":true}},
        "apps": {"a":{"kind":"app","title":null,"agent_note":"n"}},
        "extensions": {"b":{}},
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
fn a_context_that_a_block_can_get_is_in_the_contract() {
    let base = full();
    let context: Context = serde_json::from_value(base.clone()).unwrap();
    assert!(context.is_valid() && in_schema(&base));
    assert_eq!(json!(context), base);
    let (mut sent, mut refused) = (0, 0);
    for (change, context) in mutations(&base) {
        let Ok(context) = serde_json::from_value::<Context>(context) else {
            continue;
        };
        if context.is_valid() {
            assert!(in_schema(&json!(context)), "{change}");
            sent += 1;
        } else {
            refused += 1;
        }
    }
    assert!(sent > 300 && refused > 20, "{sent} {refused}");
}

#[test]
fn an_overlay_that_the_contract_refuses_is_not_sent() {
    for (name, overlay) in load_fixture("session-context-invalid").as_object().unwrap() {
        let mut wire = load_fixture("session-context");
        let fields = wire.as_object_mut().unwrap();
        fields.extend(overlay.as_object().unwrap().clone());
        let context = serde_json::from_value::<Context>(wire.clone());
        // The type has no place for an unknown field, so what is left of the context is right.
        let is_lost = context.is_ok_and(|context| context.is_valid() && json!(context) == wire);
        assert!(!is_lost, "{name}");
    }
}

#[test]
fn a_context_has_all_its_parts_and_each_part_a_name() {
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
    let shell = full()["shells"]["p1"].clone();
    for (id, valid) in [
        ("p1", true),
        ("p20", true),
        ("p0", false),
        ("p01", false),
        ("x", false),
    ] {
        let mut context = load_fixture("session-context");
        context["shells"] = json!({id: shell});
        assert_eq!(is_valid(&context), valid, "{id}");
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
