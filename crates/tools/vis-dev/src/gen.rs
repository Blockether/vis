//! Generate the contract projections consumed by the gateway and clients.
#![cfg_attr(
    not(test),
    deny(
        clippy::unwrap_used,
        clippy::expect_used,
        clippy::panic,
        clippy::unreachable,
        clippy::string_slice
    )
)]
#![expect(
    clippy::unwrap_used,
    clippy::expect_used,
    clippy::panic,
    reason = "This developer tool must stop on a contract it cannot read"
)]

use std::fmt::Write as _;
use std::path::{Path, PathBuf};

use serde_json::Value;

mod attach;
mod config_schema;
mod extension_schema;
mod openapi;
mod shapes;
mod speech_catalog;
mod time_names;
mod view_rules;
mod vocab;

fn main() -> std::io::Result<()> {
    vis_dev::run(|root, args| match args {
        [] => generate(root, false),
        ["--check"] => generate(root, true),
        _ => Err(std::io::Error::other("usage: vis-gen [--check]")),
    })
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

fn pack(data: &[u8]) -> Vec<u8> {
    zstd::bulk::compress(data, 19).expect("compress generated asset")
}

fn generate(root: &Path, check: bool) -> std::io::Result<()> {
    time_names::check(root)?;
    let schema = openapi::read_schema(root, "gateway");
    let attach_limits = attach::limits(&schema)?;
    let session_peer = openapi::read_schema(root, "runtime-session");
    let Some(session_peer_limits) = session_peer_limits(&session_peer) else {
        return Err(std::io::Error::other(
            "Missing session peer output byte limit.",
        ));
    };
    let openapi = openapi::generate(root, &schema);
    let etag = vis_codec::etag::strong_etag(openapi.as_bytes());
    let asset = |path: &str| std::fs::read(root.join(path)).map(|data| pack(&data));
    let mut prompts = Vec::new();
    for name in ["common", "goal-rules", "goal-continuation"] {
        prompts.extend(std::fs::read(
            root.join(format!("contract/engine/prompts/{name}.txt")),
        )?);
    }
    let mut outputs: Vec<(PathBuf, Vec<u8>)> = vec![
        (
            root.join("crates/gateway/vis-events/src/attach_limits.rs"),
            attach_limits.into_bytes(),
        ),
        (
            root.join("crates/wire/vis-contract/src/routes_gen.rs"),
            routes(&schema).into_bytes(),
        ),
        (
            root.join("crates/wire/vis-contract/src/limits_gen.rs"),
            limits(&schema, &openapi::read_schema(root, "agents")).into_bytes(),
        ),
        (
            root.join("crates/wire/vis-contract/src/media_gen.rs"),
            media(&openapi::read_schema(root, "media"))?.into_bytes(),
        ),
        (
            root.join("crates/wire/vis-contract/src/vocab_gen.rs"),
            vocab::generate(root)?.into_bytes(),
        ),
        (
            root.join("crates/gateway/vis-guest/src/native/session_peer/runtime-session.gen.json.zst"),
            asset("contract/schema/runtime-session.json")?,
        ),
        (
            root.join("crates/gateway/vis-guest/src/native/session_peer/runtime-package.gen.json.zst"),
            asset("contract/schema/runtime-package.json")?,
        ),
        (
            root.join("crates/gateway/vis-gateway-core/src/model-presets.gen.json.zst"),
            asset("contract/engine/model-presets.json")?,
        ),
        (
            root.join("crates/wire/vis-schema/src/meta.gen.json.zst"),
            asset("crates/wire/vis-schema/src/meta.json")?,
        ),
        (
            root.join("crates/gateway/vis-inference/src/speech-manifest.gen.json.zst"),
            asset("crates/gateway/vis-inference/speech-manifest.json")?,
        ),
        (
            root.join("crates/gateway/vis-inference/src/decisions-manifest.gen.json.zst"),
            asset("crates/gateway/vis-inference/decisions-manifest.json")?,
        ),
        (
            root.join("crates/gateway/vis-inference/src/injection-manifest.gen.json.zst"),
            asset("crates/gateway/vis-inference/injection-manifest.json")?,
        ),
        (
            root.join("crates/gateway/vis-guest/src/runtime/session_peer_limits_gen.rs"),
            session_peer_limits.into_bytes(),
        ),
        (
            root.join("crates/gateway/vis-gateway-core/src/contract_data.rs"),
            contract_data(&schema, &openapi::read_schema(root, "voice")).into_bytes(),
        ),
        (
            root.join("crates/gateway/vis-gateway-core/src/routes/openapi.gen.json.zst"),
            pack(openapi.as_bytes()),
        ),
        (
            root.join("crates/gateway/vis-gateway-core/src/routes/openapi-etag.gen.txt"),
            etag.into_bytes(),
        ),
        (
            root.join("crates/gateway/vis-gateway-core/src/views/rules.gen.json.zst"),
            pack(&view_rules::generate(
                &openapi::read_schema(root, "view"),
                &openapi::read_schema(root, "common"),
            )),
        ),
        (
            root.join(
                "crates/gateway/vis-gateway-server/src/host/extensions/package/session/loose/rules.gen.json.zst",
            ),
            pack(&extension_schema::project(root)),
        ),
        (
            root.join(
                "crates/gateway/vis-gateway-server/src/host/extensions/package/session/services/contracts.gen.json.zst",
            ),
            pack(&contract_documents(root)),
        ),
        (
            root.join("crates/gateway/vis-config/src/schema.gen.json.zst"),
            pack(&config_schema::project(root)),
        ),
        (
            root.join("crates/gateway/vis-config/src/builtins.gen.json.zst"),
            asset("crates/gateway/vis-config/src/builtins.json")?,
        ),
        (
            root.join("crates/gateway/vis-gateway-core/src/routes/speech/voices.gen.json.zst"),
            pack(&speech_catalog::generate(root)),
        ),
        (
            root.join("crates/gateway/vis-store-sqlite/src/schema.gen.sql.zst"),
            asset("contract/engine/resources/db/sqlite/schema.sql")?,
        ),
        (
            root.join("crates/gateway/vis-engine/src/prompts.gen.txt.zst"),
            pack(&prompts),
        ),
        (
            root.join("crates/gateway/vis-llm-providers/src/models.dev.gen.json.zst"),
            asset("crates/gateway/vis-llm-providers/src/models.dev.json")?,
        ),
    ];
    let contract = root.join("crates/wire/vis-contract/src");
    for (name, source) in shapes::generate(root)? {
        outputs.push((contract.join(name), source.into_bytes()));
    }
    outputs.push((
        root.join("apps/vis-companion/src/lib/wire.generated.ts"),
        shapes::typescript(root)?.into_bytes(),
    ));
    let mut stale = false;
    for (path, text) in outputs {
        let current = std::fs::read(&path).unwrap_or_default();
        if current == text {
            continue;
        }
        if check {
            eprintln!("stale: {} (run `cargo run --bin vis-gen`)", path.display());
            stale = true;
        } else {
            std::fs::write(&path, text)?;
            println!("wrote {}", path.display());
        }
    }
    if stale {
        Err(std::io::Error::other(
            "Run vis-gen to update generated files.",
        ))
    } else {
        Ok(())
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
        "// @generated by `cargo run --bin vis-gen` from contract/schema/gateway.json. Do not edit.\n\n\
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

fn limits(gateway: &Value, agents: &Value) -> String {
    format!(
        "// @generated by `cargo run --bin vis-gen`. Do not edit.\n\n\
         /// The most subagents of one leader that are queued or running at the same time.\n\
         pub const MAX_ACTIVE_CHILDREN: usize = {};\n\
         pub const MAX_SSE_FRAME_BYTES: usize = {};\n",
        agents["x-vis-max-active-children"].as_u64().unwrap(),
        gateway["x-vis-sse-frame-max-bytes"].as_u64().unwrap()
    )
}

/// The extension table of `contract/schema/media.json`, sorted for a binary search.
fn media(schema: &Value) -> std::io::Result<String> {
    let table = schema["x-vis-extensions"]
        .as_object()
        .ok_or_else(|| std::io::Error::other("media.json: x-vis-extensions must be a map."))?;
    let mut rows: Vec<(&String, &str)> = Vec::new();
    for (extension, row) in table {
        let media = row["media"].as_str().filter(|m| m.contains('/'));
        let plain = !extension.is_empty()
            && extension
                .bytes()
                .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit());
        match media {
            Some(media) if plain => rows.push((extension, media)),
            _ => {
                return Err(std::io::Error::other(format!(
                    "media.json: bad row {extension:?}."
                )));
            }
        }
    }
    rows.sort_unstable_by(|a, b| a.0.cmp(b.0));
    let mut out = String::from(
        "// @generated by `cargo run --bin vis-gen`. Do not edit.\n\n\
         #[rustfmt::skip]\n\
         pub(crate) const BY_EXTENSION: &[(&str, &str)] = &[\n",
    );
    for (extension, media) in rows {
        writeln!(out, "    ({extension:?}, {media:?}),").map_err(std::io::Error::other)?;
    }
    out.push_str("];\n");
    Ok(out)
}

fn session_peer_limits(schema: &Value) -> Option<String> {
    let bytes = schema
        .pointer("/$defs/output/properties/text/x-vis-max-bytes")?
        .as_u64()?;
    Some(format!(
        "// @generated by `cargo run --bin vis-gen`. Do not edit.\n\n\
         pub(super) const MAX_OUTPUT_EVENT_BYTES: usize = {bytes};\n"
    ))
}

fn contract_data(schema: &Value, voice: &Value) -> String {
    let mut out = String::from("// @generated by `cargo run --bin vis-gen`. Do not edit.\n\n");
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
        "pub(crate) const VOICE_LIMITS: &str = {:?};",
        voice["x-vis-voice-limits"].to_string()
    )
    .unwrap();
    out
}
