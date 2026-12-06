//! Project the startup routes onto the fields this client reads or writes.
use serde_json::Value;
use std::{
    collections::BTreeMap,
    env,
    fmt::Write,
    fs,
    path::{Path, PathBuf},
};

const MODELS: &[(&str, &str, &[&str])] = &[
    (
        "gateway.json",
        "health",
        &["status", "id", "protocol", "require_token", "secret_match"],
    ),
    (
        "gateway.json",
        "handshake",
        &["protocol", "min_client", "min_gateway", "version", "build"],
    ),
    (
        "gateway.json",
        "client_lease_request",
        &["kind", "pid", "name"],
    ),
    ("gateway.json", "client_lease", &["client_id", "status"]),
    ("gateway.json", "gateway_status", &["status"]),
    ("gateway.json", "client_release", &["released"]),
    (
        "gateway.json",
        "session_list",
        &["sessions", "has_more", "next_cursor"],
    ),
    (
        "gateway.json",
        "session",
        &[
            "id",
            "channel",
            "title",
            "agent_name",
            "turn_count",
            "status",
            "live",
            "modified_at",
            "created_at",
            "favorite_rank",
            "runtime_id",
        ],
    ),
    (
        "gateway.json",
        "attach_entry",
        &["session_id", "attach_id", "after", "epoch"],
    ),
    (
        "gateway.json",
        "attach_selector",
        &["session_id", "attach_id"],
    ),
    (
        "gateway.json",
        "attach_response",
        &["attached", "detached", "missing"],
    ),
    ("gateway.json", "attach_request", &["attach", "detach"]),
    (
        "gateway.json",
        "stream_ready_payload",
        &["stream_id", "epoch", "server_time_ms", "max_sessions"],
    ),
    ("gateway.json", "session_seq", &["seq"]),
    (
        "gateway.json",
        "session_create_request",
        &[
            "runtime_id",
            "root",
            "channel",
            "title",
            "idempotency_key",
            "group_id",
            "sources",
            "extensions",
            "tools",
        ],
    ),
    (
        "gateway.json",
        "session_created",
        &["id", "channel", "title", "runtime_id"],
    ),
    ("gateway.json", "runtime_list", &["runtimes"]),
    (
        "runtime.json",
        "runtime_descriptor",
        &["id", "display_name", "available"],
    ),
];

fn pascal(name: &str) -> String {
    name.split('_')
        .map(|s| {
            let mut chars = s.chars();
            chars
                .next()
                .into_iter()
                .flat_map(char::to_uppercase)
                .chain(chars)
                .collect::<String>()
        })
        .collect()
}

fn ty(docs: &BTreeMap<&str, Value>, doc: &str, node: &Value) -> (String, bool) {
    if let Some(reference) = node["$ref"].as_str() {
        let (file, def) = reference
            .split_once("#/$defs/")
            .expect("definition reference");
        let file = if file.is_empty() { doc } else { file };
        let target = &docs[file]["$defs"][def];
        assert!(!target.is_null(), "missing schema {reference}");
        return if MODELS
            .iter()
            .any(|&(file_name, name, _)| file_name == file && name == def)
        {
            (pascal(def), false)
        } else {
            ty(docs, file, target)
        };
    }
    let (kind, nullable) = match &node["type"] {
        Value::Array(types) => {
            assert_eq!(types.len(), 2, "unsupported type union {node}");
            assert!(types.iter().any(|value| value == "null"));
            (
                types
                    .iter()
                    .filter_map(Value::as_str)
                    .find(|kind| *kind != "null")
                    .unwrap(),
                true,
            )
        }
        Value::String(kind) => (kind.as_str(), false),
        _ if node["enum"]
            .as_array()
            .is_some_and(|values| values.iter().all(Value::is_string)) =>
        {
            ("string", false)
        }
        _ => panic!("unsupported projected schema: {node}"),
    };
    let ty = match kind {
        "string" => "String".into(),
        "boolean" => "bool".into(),
        "integer" if node["minimum"].as_i64().is_some_and(|min| min >= 0) => "u64".into(),
        "integer" => "i64".into(),
        "number" => "f64".into(),
        "array" => {
            let (item, nullable) = ty(docs, doc, &node["items"]);
            assert!(!nullable, "array items must not be null");
            format!("Vec<{item}>")
        }
        _ => panic!("unsupported projected type: {node}"),
    };
    (ty, nullable)
}

fn read(path: &Path) -> Value {
    println!("cargo:rerun-if-changed={}", path.display());
    serde_json::from_slice(&fs::read(path).unwrap()).unwrap()
}

fn main() {
    let schemas = Path::new("../../../../packages/vis-contract/resources/vis-contract/schema");
    let docs: BTreeMap<_, _> = [
        "gateway.json",
        "runtime.json",
        "runtime-package.json",
        "activity.json",
    ]
    .into_iter()
    .map(|name| (name, read(&schemas.join(name))))
    .collect();
    let mut output = String::new();
    let gateway = &docs["gateway.json"];
    for (name, node) in [
        (
            "PROTOCOL",
            &gateway["$defs"]["handshake"]["properties"]["protocol"]["const"],
        ),
        (
            "MIN_CLIENT_PROTOCOL",
            &gateway["$defs"]["handshake"]["properties"]["min_client"]["const"],
        ),
        (
            "MIN_GATEWAY_PROTOCOL",
            &gateway["$defs"]["handshake"]["properties"]["min_gateway"]["const"],
        ),
        ("SSE_FRAME_MAX_BYTES", &gateway["x-vis-sse-frame-max-bytes"]),
        (
            "ATTACH_CONTROL_MAX_BYTES",
            &gateway["x-vis-attach-limits"]["control_body_bytes"],
        ),
        (
            "ATTACH_MAX_SESSIONS",
            &gateway["$defs"]["stream_ready_payload"]["properties"]["max_sessions"]["const"],
        ),
        (
            "ACTIVITY_PAGE_ROWS",
            &docs["activity.json"]["$defs"]["projection"]["properties"]["history"]["x-vis-max-page-rows"],
        ),
        (
            "RUNTIME_ID_MAX",
            &docs["runtime-package.json"]["$defs"]["runtime_id"]["maxLength"],
        ),
    ] {
        let kind = if name.contains("PROTOCOL") {
            "i64"
        } else {
            "usize"
        };
        writeln!(
            output,
            "pub const {name}: {kind} = {};",
            node.as_u64().unwrap()
        )
        .unwrap();
    }
    let health_ok = gateway["$defs"]["health"]["properties"]["status"]["enum"][0]
        .as_str()
        .unwrap();
    writeln!(output, "pub const HEALTH_OK: &str = {health_ok:?};").unwrap();
    let unknown_lease = gateway["x-vis-client-lease"]["unknown_header"]
        .as_str()
        .unwrap();
    writeln!(
        output,
        "pub const UNKNOWN_LEASE_HEADER: &str = {unknown_lease:?};"
    )
    .unwrap();
    let terminals: Vec<_> = gateway["$defs"]["session_event_type"]["oneOf"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|event| event["x-vis-turn-terminal"] == true)
        .filter_map(|event| event["const"].as_str())
        .collect();
    assert!(!terminals.is_empty(), "terminal turn event types");
    writeln!(
        output,
        "pub const TERMINAL_TURN_EVENTS: &[&str] = &{terminals:?};"
    )
    .unwrap();
    let defs = &gateway["$defs"];
    let variants = defs["session_event_type"]["oneOf"].as_array().unwrap();
    let turn_stream: Vec<_> = variants
        .iter()
        .filter(|event| event["x-vis-turn-stream"] == true)
        .filter_map(|event| event["const"].as_str())
        .collect();
    writeln!(
        output,
        "pub const TURN_STREAM_EVENTS: &[&str] = &{turn_stream:?};"
    )
    .unwrap();
    let waits: Vec<_> = variants
        .iter()
        .filter_map(|event| {
            Some((
                event["const"].as_str()?,
                event["x-vis-turn-wait-end"].as_str()?,
            ))
        })
        .collect();
    let mirrored: Vec<_> = variants
        .iter()
        .filter(|event| event["x-vis-queue-mirror"] == true)
        .filter_map(|event| event["const"].as_str())
        .collect();
    let settled: Vec<_> = defs["turn_settled_status"]["oneOf"]
        .as_array()
        .unwrap()
        .iter()
        .chain(std::iter::once(&defs["turn_execution_terminal_status"]))
        .filter_map(|variant| variant["enum"].as_array())
        .flatten()
        .filter_map(Value::as_str)
        .collect();
    let metadata: Vec<_> = defs["turn_metadata"]["properties"]
        .as_object()
        .unwrap()
        .keys()
        .collect();
    writeln!(
        output,
        "pub const TURN_WAIT_REASONS: &[(&str, &str)] = &{waits:?};"
    )
    .unwrap();
    for (name, values) in [
        ("QUEUE_MIRROR_EVENTS", &mirrored),
        ("TURN_SETTLED_STATUSES", &settled),
    ] {
        assert!(!values.is_empty(), "{name}");
        writeln!(output, "pub const {name}: &[&str] = &{values:?};").unwrap();
    }
    writeln!(
        output,
        "pub const TURN_METADATA_KEYS: &[&str] = &{metadata:?};"
    )
    .unwrap();
    let routes = gateway["x-vis-routes"].as_array().unwrap();
    for (path, method, request, response) in [
        ("/healthz", "get", None, "health"),
        (
            "/v1/clients",
            "post",
            Some("client_lease_request"),
            "client_lease",
        ),
        ("/v1/clients/:cid", "delete", None, "client_release"),
        ("/v1/sessions", "get", None, "session_list"),
        (
            "/v1/sessions",
            "post",
            Some("session_create_request"),
            "session_created",
        ),
        ("/v1/sessions/:sid", "get", None, "session"),
        ("/v1/sessions/:sid/seq", "get", None, "session_seq"),
        ("/v1/runtimes", "get", None, "runtime_list"),
    ] {
        let route = routes
            .iter()
            .find(|r| r["path"] == path)
            .expect("startup route in gateway schema");
        assert_eq!(
            route["operations"][method]["request_schema"].as_str(),
            request,
            "{method} {path}"
        );
        assert_eq!(
            route["operations"][method]["response_schema"], response,
            "{method} {path}"
        );
    }
    for &(doc, name, fields) in MODELS {
        let node = &docs[doc]["$defs"][name];
        assert_eq!(node["type"], "object", "{name}");
        let required = node["required"].as_array();
        let derive = if name.ends_with("_request") {
            ", Default"
        } else {
            ""
        };
        writeln!(output, "#[derive(Clone, Debug, PartialEq, serde::Deserialize, serde::Serialize{derive})]\npub struct {} {{", pascal(name)).unwrap();
        for field in fields {
            let value = &node["properties"][field];
            assert!(!value.is_null(), "unknown property {name}.{field}");
            let (mut ty, nullable) = ty(&docs, doc, value);
            if !required.is_some_and(|r| r.iter().any(|value| value == *field)) || nullable {
                ty = format!("Option<{ty}>");
                if name.ends_with("_request") || name == "attach_entry" {
                    output.push_str("    #[serde(skip_serializing_if = \"Option::is_none\")]\n");
                }
            }
            writeln!(output, "    pub {field}: {ty},").unwrap();
        }
        output.push_str("}\n");
    }
    fs::write(
        PathBuf::from(env::var_os("OUT_DIR").unwrap()).join("startup.rs"),
        output,
    )
    .unwrap();
}
