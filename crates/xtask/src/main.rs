//! Repository tasks.
//!
//!   cargo run -p xtask -- gen          write the generated files
//!   cargo run -p xtask -- gen --check  fail if a generated file is stale
//!   cargo run -p xtask -- lint-ratchet fail if a strict lint count goes up
//!   cargo run -p xtask -- complexity   fail if code lines or branches of a crate go up
//!   cargo run -p xtask -- reasons      fail on an allow or expect reason that says nothing
//!   cargo run -p xtask -- manual <dir> render the user manual
//!   cargo run -p xtask -- bench run    time the waits of a person (see bench.rs)

use std::fmt::Write as _;
use std::path::{Path, PathBuf};
use std::process::ExitCode;

use serde_json::Value;

mod attach;
#[cfg(unix)]
mod bench;
mod complexity;
mod config_schema;
mod extension_schema;
mod layout;
mod lint_ratchet;
mod manual;
mod manual_md;
mod openapi;
mod reasons;
mod runtime_names;
mod speech_catalog;
mod view_rules;

fn main() -> ExitCode {
    let args: Vec<String> = std::env::args().skip(1).collect();
    let args: Vec<&str> = args.iter().map(String::as_str).collect();
    let Some(root) = std::env::current_dir()
        .ok()
        .and_then(|dir| workspace_root(&dir))
    else {
        return fail(&std::io::Error::other("run xtask inside the Vis checkout"));
    };
    let result = match args.as_slice() {
        ["runtime-names"] => runtime_names::check(&root, false),
        ["runtime-names", "--lower"] => runtime_names::check(&root, true),
        ["lint-ratchet", rest @ ..] => lint_ratchet::check(&root, rest),
        ["complexity", rest @ ..] => complexity::check(&root, rest),
        ["manual", rest @ ..] => manual::run(&root, rest).map_err(std::io::Error::other),
        ["check-layout"] => layout::check(&root),
        ["reasons"] => reasons::check(&root),
        #[cfg(unix)]
        ["bench", rest @ ..] => bench::run(&root, rest),
        ["gen"] => return run(&root, false),
        ["gen", "--check"] => return run(&root, true),
        _ => Err(std::io::Error::other(
            "usage: xtask gen [--check] | runtime-names [--lower] | lint-ratchet [--lower] [--target <triple>] | complexity [--lower | --json] | check-layout | reasons | manual <out-dir> | bench store|run [options]",
        )),
    };
    result.map_or_else(|error| fail(&error), |()| ExitCode::SUCCESS)
}

/// Every contract schema by its file name, for the `contract-problems` extension service.
fn contract_documents(root: &Path) -> Vec<u8> {
    let mut names: Vec<_> = std::fs::read_dir(root.join("contract/schema"))
        .expect("read contract schemas")
        .filter_map(|row| row.ok()?.file_name().into_string().ok())
        .filter_map(|name| name.strip_suffix(".json").map(str::to_owned))
        .collect();
    names.sort();
    let documents: serde_json::Map<String, Value> = names
        .into_iter()
        .map(|name| {
            let schema = openapi::read_schema(root, &name);
            (name, schema)
        })
        .collect();
    serde_json::to_vec(&documents).expect("encode contract schemas")
}

/// The nearest directory at or above `dir` whose `Cargo.toml` declares the workspace.
fn workspace_root(dir: &Path) -> Option<PathBuf> {
    dir.ancestors()
        .find(|dir| {
            std::fs::read_to_string(dir.join("Cargo.toml"))
                .is_ok_and(|text| text.lines().any(|line| line.trim() == "[workspace]"))
        })
        .map(Path::to_path_buf)
}

fn fail(error: &std::io::Error) -> ExitCode {
    eprintln!("{error}");
    ExitCode::FAILURE
}

fn pack(data: &[u8]) -> Vec<u8> {
    zstd::bulk::compress(data, 19).expect("compress generated asset")
}

fn run(root: &Path, check: bool) -> ExitCode {
    let schema = openapi::read_schema(root, "gateway");
    let attach_limits = match attach::limits(&schema) {
        Ok(limits) => limits,
        Err(error) => return fail(&error),
    };
    let session_peer = openapi::read_schema(root, "runtime-session");
    let Some(session_peer_limits) = session_peer_limits(&session_peer) else {
        return fail(&std::io::Error::other(
            "Missing session peer output byte limit.",
        ));
    };
    let openapi = openapi::generate(root, &schema);
    let etag = vis_codec::etag::strong_etag(openapi.as_bytes());
    let store_asset =
        |path: &str| pack(&std::fs::read(root.join(path)).expect("read asset source"));
    let outputs: Vec<(PathBuf, Vec<u8>)> = vec![
        (
            root.join("crates/core/vis-events/src/attach_limits.rs"),
            attach_limits.into_bytes(),
        ),
        (
            root.join("crates/core/vis-contract/src/routes_gen.rs"),
            routes(&schema).into_bytes(),
        ),
        (
            root.join("crates/core/vis-contract/src/limits_gen.rs"),
            limits(&schema).into_bytes(),
        ),
        (
            root.join("crates/guest/vis-guest/src/runtime/session_peer_limits_gen.rs"),
            session_peer_limits.into_bytes(),
        ),
        (
            root.join("crates/core/vis-core/src/contract_data.rs"),
            contract_data(&schema, &openapi::read_schema(root, "voice")).into_bytes(),
        ),
        (
            root.join("crates/core/vis-core/src/routes/openapi.gen.json.zst"),
            pack(openapi.as_bytes()),
        ),
        (
            root.join("crates/core/vis-core/src/routes/openapi-etag.gen.txt"),
            etag.into_bytes(),
        ),
        (
            root.join("crates/core/vis-core/src/views/rules.gen.json.zst"),
            pack(&view_rules::generate(
                &openapi::read_schema(root, "view"),
                &openapi::read_schema(root, "common"),
            )),
        ),
        (
            root.join(
                "crates/host/vis-gateway/src/host/extensions/package/session/loose/rules.gen.json.zst",
            ),
            pack(&extension_schema::project(root)),
        ),
        (
            root.join(
                "crates/host/vis-gateway/src/host/extensions/package/session/services/contracts.gen.json.zst",
            ),
            pack(&contract_documents(root)),
        ),
        (
            root.join("crates/core/vis-config/src/schema.gen.json.zst"),
            pack(&config_schema::project(root)),
        ),
        (
            root.join("crates/core/vis-config/src/builtins.gen.json.zst"),
            pack(
                &std::fs::read(root.join("crates/core/vis-config/src/builtins.json"))
                    .expect("read settings declarations"),
            ),
        ),
        (
            root.join("crates/core/vis-core/src/routes/speech/voices.gen.json.zst"),
            pack(&speech_catalog::generate(root)),
        ),
        (
            root.join("crates/store/vis-store-sqlite/src/schema.gen.sql.zst"),
            store_asset("contract/engine/resources/db/sqlite/schema.sql"),
        ),
        (
            root.join("crates/core/vis-engine/src/prompts.gen.txt.zst"),
            pack(
                &[
                    "common-cli",
                    "common-interactive",
                    "goal-rules",
                    "goal-continuation",
                ]
                .into_iter()
                .flat_map(|name| {
                    std::fs::read(root.join(format!("contract/engine/prompts/{name}.txt")))
                        .expect("read prompt source")
                })
                .collect::<Vec<_>>(),
            ),
        ),
        (
            root.join("crates/llm/vis-providers/src/models.dev.gen.json.zst"),
            pack(
                &std::fs::read(root.join("crates/llm/vis-providers/src/models.dev.json"))
                    .expect("read asset source"),
            ),
        ),
    ];
    let mut stale = false;
    for (path, text) in outputs {
        let current = std::fs::read(&path).unwrap_or_default();
        if current == text {
            continue;
        }
        if check {
            eprintln!(
                "stale: {} (run `cargo run -p xtask -- gen`)",
                path.display()
            );
            stale = true;
        } else {
            std::fs::write(&path, text).expect("write generated file");
            println!("wrote {}", path.display());
        }
    }
    if stale {
        ExitCode::FAILURE
    } else {
        ExitCode::SUCCESS
    }
}

fn text<'a>(operation: &'a Value, key: &str) -> Option<&'a str> {
    operation.get(key).and_then(Value::as_str)
}

fn variant(prefix: &str, name: &str) -> String {
    let mut out = String::from(prefix);
    let mut upper = true;
    for character in name.chars() {
        if character == '_' {
            upper = true;
        } else if upper {
            out.extend(character.to_uppercase());
            upper = false;
        } else {
            out.push(character);
        }
    }
    out
}

fn option(value: Option<&str>) -> String {
    value.map_or_else(|| "None".to_owned(), |name| format!("Some({name:?})"))
}

/// Sort key: at each segment a literal comes before a parameter and a parameter before a
/// rest segment, so the first match in the table is the most specific one.
fn specificity(path: &str) -> Vec<(u8, &str)> {
    path.split('/')
        .skip(1)
        .map(|segment| match segment.as_bytes().first() {
            Some(b':') => (1, ""),
            Some(b'*') => (2, ""),
            _ => (0, segment),
        })
        .collect()
}

fn routes(schema: &Value) -> String {
    let mut rows: Vec<(&str, &str, &str, &Value)> = Vec::new();
    for route in schema["x-vis-routes"].as_array().expect("x-vis-routes") {
        let path = route["path"].as_str().expect("path");
        let audience = route["audience"].as_str().expect("audience");
        for (method, operation) in route["operations"].as_object().expect("operations") {
            rows.push((path, method, audience, operation));
        }
    }
    rows.sort_by(|a, b| (specificity(a.0), a.0, a.1).cmp(&(specificity(b.0), b.0, b.1)));

    let mut out = String::from(
        "// @generated by `cargo run -p xtask -- gen` from contract/schema/gateway.json. Do not edit.\n\n\
         use crate::routes::{Audience, Method, RequestBody, ResponseKind, Route, Security};\n\n\
         #[rustfmt::skip]\npub static ROUTES: &[Route] = &[\n",
    );
    for (path, method, audience, operation) in rows {
        let security = text(operation, "security").unwrap_or("gateway");
        writeln!(
            out,
            "    Route {{ method: {}, path: {path:?}, section: {:?}, audience: {}, request: {}, request_schema: {}, \
             response: {}, response_schema: {}, mutation: {}, security: {}, protocol_exempt: {} }},",
            variant("Method::", method),
            text(operation, "section").expect("section"),
            variant("Audience::", audience),
            variant("RequestBody::", text(operation, "request").expect("request")),
            option(text(operation, "request_schema")),
            variant("ResponseKind::", text(operation, "response").expect("response")),
            option(text(operation, "response_schema")),
            text(operation, "tag") == Some("mutation"),
            variant("Security::", security),
            operation.get("protocol_exempt").and_then(Value::as_bool).unwrap_or(false),
        )
        .expect("write to a string");
    }
    out.push_str("];\n");
    out
}

fn limits(schema: &Value) -> String {
    format!(
        "// @generated by `cargo run -p xtask -- gen`. Do not edit.\n\n\
         pub const MAX_SSE_FRAME_BYTES: usize = {};\n",
        schema["x-vis-sse-frame-max-bytes"].as_u64().unwrap()
    )
}

fn session_peer_limits(schema: &Value) -> Option<String> {
    let bytes = schema
        .pointer("/$defs/output/properties/text/x-vis-max-bytes")?
        .as_u64()?;
    Some(format!(
        "// @generated by `cargo run -p xtask -- gen`. Do not edit.\n\n\
         pub(super) const MAX_OUTPUT_EVENT_BYTES: usize = {bytes};\n"
    ))
}

fn contract_data(schema: &Value, voice: &Value) -> String {
    let mut out = String::from("// @generated by `cargo run -p xtask -- gen`. Do not edit.\n\n");
    let protocol = &schema["$defs"]["handshake"]["properties"];
    for (name, field) in [
        ("PROTOCOL", "protocol"),
        ("MIN_CLIENT", "min_client"),
        ("MIN_GATEWAY", "min_gateway"),
    ] {
        writeln!(
            out,
            "pub(crate) const {name}: i64 = {};",
            protocol[field]["const"].as_i64().unwrap()
        )
        .unwrap();
    }
    let lease = &schema["x-vis-client-lease"];
    for (name, field) in [("LEASE_TOUCH_MS", "touch_ms"), ("LEASE_TTL_MS", "ttl_ms")] {
        writeln!(
            out,
            "pub(crate) const {name}: u64 = {};",
            lease[field].as_u64().unwrap()
        )
        .unwrap();
    }
    writeln!(
        out,
        "pub(crate) const LEASE_UNKNOWN_HEADER: &str = {:?};",
        lease["unknown_header"].as_str().unwrap()
    )
    .unwrap();
    let mut limits = schema["$defs"]["attachment_capabilities"]["properties"].clone();
    let limits = limits.as_object_mut().unwrap();
    limits.sort_keys();
    for (field, rule) in limits {
        if let Some(value) = rule.get("default").and_then(Value::as_u64) {
            writeln!(
                out,
                "pub(crate) const {}: u64 = {value};",
                field.to_uppercase()
            )
            .unwrap();
        }
    }
    writeln!(
        out,
        "pub(crate) const DECISION_UPLOAD_MAX: u64 = {};",
        schema["$defs"]["decision_archive_bytes"]["maximum"]
            .as_u64()
            .unwrap()
    )
    .unwrap();
    writeln!(
        out,
        "pub(crate) const VOICE_LIMITS: &str = {:?};",
        voice["x-vis-voice-limits"].to_string()
    )
    .unwrap();
    out
}

#[cfg(test)]
#[test]
fn workspace_root_is_found_from_a_nested_directory() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let found = workspace_root(&root.join("crates/xtask/src")).unwrap();
    assert_eq!(found.canonicalize().unwrap(), root.canonicalize().unwrap());
}
