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

use std::collections::BTreeSet;
use std::fmt::Write as _;
use std::path::{Path, PathBuf};

use serde::Deserialize;
use serde_json::Value;
use vis_dev::openapi::{self, Operation, Protocol, Tag};
use vis_dev::route_words::{Audience, Method};

mod attach;
mod config_schema;
mod contract_form;
mod contract_rules;
mod session_tools;
mod shapes;
mod speech_catalog;
mod time_names;

fn main() -> std::io::Result<()> {
    vis_dev::run(|root, args| match args {
        [] => generate(root, false),
        ["--check"] => generate(root, true),
        _ => Err(std::io::Error::other("usage: vis-gen [--check]")),
    })
}

/// The names of the schemas in `contract/schema`, in order.
fn contract_names(root: &Path) -> std::io::Result<Vec<String>> {
    let mut names: Vec<_> = std::fs::read_dir(root.join("contract/schema"))?
        .filter_map(|row| row.ok()?.file_name().into_string().ok())
        .filter_map(|name| name.strip_suffix(".json").map(str::to_owned))
        .collect();
    names.sort();
    Ok(names)
}

/// Every contract schema by its file name, for the `contract-problems` extension service.
fn contract_documents(root: &Path) -> Vec<u8> {
    let documents: serde_json::Map<String, Value> = contract_names(root)
        .expect("read contract schemas")
        .into_iter()
        .map(|name| {
            let schema = openapi::read_schema(root, &name);
            (name, schema)
        })
        .collect();
    serde_json::to_vec(&documents).expect("encode contract schemas")
}

/// Whether the file at `path` is packed.
fn is_packed(path: &Path) -> bool {
    path.extension().is_some_and(|extension| extension == "zst")
}

/// Whether the text of a file says `data`. A packed file is unpacked for this: to pack `data`
/// takes a hundred times longer.
fn holds(path: &Path, text: &[u8], data: &[u8]) -> bool {
    if is_packed(path) {
        zstd::bulk::decompress(text, data.len()).is_ok_and(|text| text == data)
    } else {
        text == data
    }
}

fn generate(root: &Path, check: bool) -> std::io::Result<()> {
    time_names::check(root)?;
    contract_form::check(root)?;
    let schema = openapi::read_schema(root, "gateway");
    let attach_limits = attach::limits(&schema)?;
    let council = openapi::read_schema(root, "council");
    let runtime_package = openapi::read_schema(root, "runtime-package");
    let session_peer = openapi::read_schema(root, "runtime-session");
    let Some(session_peer_limits) = session_peer_limits(&session_peer) else {
        return Err(std::io::Error::other(
            "runtime-session.json: a limit has no maximum.",
        ));
    };
    let openapi = openapi::generate(root, &schema);
    let etag = vis_codec::etag::strong_etag(openapi.as_bytes());
    let asset = |path: &str| std::fs::read(root.join(path));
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
            limits(&[
                (
                    &openapi::read_schema(root, "activity"),
                    "/$defs/projection/x-vis-max-event-bytes",
                    "The most bytes of the Activity of one block in an event.",
                    "ACTIVITY_EVENT_BYTES: usize",
                ),
                (
                    &council,
                    "/$defs/publish/properties/content/x-vis-max-bytes",
                    "The most bytes of a Council message.",
                    "COUNCIL_CONTENT_BYTES: usize",
                ),
                (
                    &council,
                    "/$defs/publish/properties/title/x-vis-max-bytes",
                    "The most bytes of the title of a Council thread.",
                    "COUNCIL_TITLE_BYTES: usize",
                ),
                (
                    &council,
                    "/$defs/publish/properties/idempotency_key/x-vis-max-bytes",
                    "The most bytes of the idempotency key of a Council message.",
                    "COUNCIL_KEY_BYTES: usize",
                ),
                (
                    &council,
                    "/$defs/entry_page/x-vis-max-bytes",
                    "The most bytes of one page of Council messages.",
                    "COUNCIL_PAGE_BYTES: usize",
                ),
                (
                    &runtime_package,
                    "/x-vis-max-descriptor-bytes/1",
                    "The most bytes of a runtime descriptor of version 1.",
                    "FIRST_DESCRIPTOR_BYTES: usize",
                ),
                (
                    &runtime_package,
                    "/x-vis-max-descriptor-bytes/3",
                    "The most bytes of a runtime descriptor.",
                    "DESCRIPTOR_BYTES: usize",
                ),
                (
                    &openapi::read_schema(root, "view"),
                    "/$defs/patch_event/x-vis-elide-above-chars",
                    "A stream leaves out a view or a patch of an app with more characters.",
                    "ELIDE_ABOVE_CHARS: usize",
                ),
                (
                    &openapi::read_schema(root, "agents"),
                    "/x-vis-max-active-children",
                    "The most subagents of one leader that are queued or running at the same time.",
                    "MAX_ACTIVE_CHILDREN: usize",
                ),
                (
                    &schema,
                    "/$defs/preview_image_bytes/maximum",
                    "The most bytes of one picture in a file preview.",
                    "PREVIEW_IMAGE_BYTES: u64",
                ),
            ])
            .into_bytes(),
        ),
        (
            root.join("crates/wire/vis-codec/src/sse/limits_gen.rs"),
            limits(&[(
                &schema,
                "/x-vis-sse-frame-max-bytes",
                "The most bytes of one frame.",
                "MAX_FRAME_BYTES: usize",
            )])
            .into_bytes(),
        ),
        (
            root.join("crates/wire/vis-contract/src/media_gen.rs"),
            media(&openapi::read_schema(root, "media"))?.into_bytes(),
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
            root.join("crates/wire/vis-contract/src/session_peer_gen.rs"),
            session_peer_limits.into_bytes(),
        ),
        (
            root.join("crates/gateway/vis-gateway-core/src/contract_data.rs"),
            contract_data(&schema, &openapi::read_schema(root, "voice")).into_bytes(),
        ),
        (
            root.join("crates/gateway/vis-gateway-core/src/routes/openapi.gen.json.zst"),
            openapi.into_bytes(),
        ),
        (
            root.join("crates/gateway/vis-gateway-core/src/routes/openapi-etag.gen.txt"),
            etag.into_bytes(),
        ),
        (
            root.join("crates/gateway/vis-gateway-core/src/rules.gen.json.zst"),
            contract_rules::generate(root),
        ),
        (
            root.join(
                "crates/gateway/vis-gateway-server/src/host/extensions/package/session/services/contracts.gen.json.zst",
            ),
            contract_documents(root),
        ),
        (
            root.join("crates/gateway/vis-config/src/schema.gen.json.zst"),
            config_schema::project(root),
        ),
        (
            root.join("crates/gateway/vis-config/src/builtins_gen.rs"),
            setting_names(&read_json(
                &root.join("crates/gateway/vis-config/src/builtins.json"),
            )?)?
            .into_bytes(),
        ),
        (
            root.join("crates/gateway/vis-config/src/builtins.gen.json.zst"),
            asset("crates/gateway/vis-config/src/builtins.json")?,
        ),
        (
            root.join("crates/gateway/vis-gateway-core/src/routes/speech/voices.gen.json.zst"),
            speech_catalog::generate(root),
        ),
        (
            root.join("crates/gateway/vis-store-sqlite/src/schema.gen.sql.zst"),
            asset("contract/engine/resources/db/sqlite/schema.sql")?,
        ),
        (
            root.join("crates/gateway/vis-engine/src/prompts.gen.txt.zst"),
            prompts,
        ),
        (
            root.join("crates/gateway/vis-llm-providers/src/models.dev.gen.json.zst"),
            asset("crates/gateway/vis-llm-providers/src/models.dev.json")?,
        ),
    ];
    outputs.extend(session_tools::generate(root)?);
    for (path, source) in shapes::generate(root)? {
        outputs.push((root.join(path), source.into_bytes()));
    }
    let mut stale = false;
    for (path, data) in outputs {
        let current = std::fs::read(&path).unwrap_or_default();
        if holds(&path, &current, &data) {
            continue;
        }
        if check {
            eprintln!("stale: {} (run `cargo run --bin vis-gen`)", path.display());
            stale = true;
        } else {
            let text = if is_packed(&path) {
                zstd::bulk::compress(&data, 19)?
            } else {
                data
            };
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

fn variant(prefix: &str, name: &str) -> String {
    let mut out = String::from(prefix);
    let mut upper = true;
    for character in name.chars() {
        if matches!(character, '_' | '-') {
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
    let table = openapi::routes(schema);
    let mut rows: Vec<(&str, Method, Audience, &Operation)> = Vec::new();
    for route in table
        .iter()
        .filter(|route| route.audience != Audience::Host)
    {
        for (method, operation) in &route.operations {
            rows.push((&route.path, *method, route.audience, operation));
        }
    }
    rows.sort_by(|a, b| (specificity(a.0), a.0, a.1).cmp(&(specificity(b.0), b.0, b.1)));

    let mut out = String::from(
        "// @generated by `cargo run --bin vis-gen` from contract/schema/gateway.json. Do not edit.\n\n\
         use crate::routes::{Audience, Method, RequestBody, ResponseKind, Route, Security};\n\n\
         #[rustfmt::skip]\npub static ROUTES: &[Route] = &[\n",
    );
    for (path, method, audience, operation) in rows {
        writeln!(
            out,
            "    Route {{ method: Method::{method:?}, path: {path:?}, section: {:?}, audience: Audience::{audience:?}, \
             request: RequestBody::{:?}, request_schema: {:?}, \
             response: ResponseKind::{:?}, response_schema: {:?}, mutation: {}, security: Security::{:?}, protocol_exempt: {} }},",
            operation.section,
            operation.request,
            operation.request_schema,
            operation.response,
            operation.response_schema,
            operation.tag == Tag::Mutation,
            operation.security,
            operation.protocol_exempt,
        )
        .expect("write to a string");
    }
    out.push_str("];\n");
    // Host paths are documented but must not take part in core admission.
    for route in table
        .iter()
        .filter(|route| route.audience == Audience::Host)
    {
        let path = &route.path;
        let name = path
            .trim_start_matches('/')
            .replace(['/', '-'], "_")
            .to_ascii_uppercase();
        writeln!(out, "\npub const {name}_PATH: &str = {path:?};").expect("write to a string");
    }
    route_parameters(schema, &table, &mut out);
    out
}

/// The parameters that the paths and the queries have, as enums.
fn route_parameters(schema: &Value, table: &[openapi::Route], out: &mut String) {
    let notes = openapi::path_parameters(schema);
    let names = table
        .iter()
        .flat_map(|route| route.path.split('/'))
        .filter_map(|segment| segment.strip_prefix([':', '*']))
        .collect();
    names_enum(
        out,
        "A parameter of a route path.",
        "Param",
        &names,
        |name| notes.get(name),
    );
    let names = openapi::query_parameters(table);
    names_enum(out, "A parameter of a query.", "QueryKey", &names, |_| None);
}

/// An enum of `names`. Each variant gives its name, and a name gives its variant.
fn names_enum<'a>(
    out: &mut String,
    note: &str,
    title: &str,
    names: &BTreeSet<&str>,
    about: impl Fn(&str) -> Option<&'a String>,
) {
    let (mut variants, mut texts, mut words) = (String::new(), String::new(), String::new());
    for name in names {
        let variant = variant("", name);
        if let Some(about) = about(name) {
            writeln!(variants, "    /// {about}").expect("write to a string");
        }
        writeln!(variants, "    {variant},").expect("write to a string");
        writeln!(texts, "            Self::{variant} => {name:?},").expect("write to a string");
        writeln!(words, "            {name:?} => Self::{variant},").expect("write to a string");
    }
    // The two functions have one line for each name.
    let long = if names.len() > 50 {
        "#[expect(clippy::too_many_lines, reason = \"One line for each name\")]\n    "
    } else {
        ""
    };
    writeln!(
        out,
        "\n/// {note}\n#[derive(Clone, Copy, Debug, Eq, PartialEq)]\npub enum {title} {{\n{variants}}}\n\n\
         impl {title} {{\n    {long}#[must_use]\n    pub const fn name(self) -> &'static str {{\n        \
         match self {{\n{texts}        }}\n    }}\n\n    {long}#[must_use]\n    \
         pub fn of(name: &str) -> Option<Self> {{\n        Some(match name {{\n{words}            \
         _ => return None,\n        }})\n    }}\n}}",
    )
    .expect("write to a string");
}

/// Generated constants. Each row has a schema, the pointer of a number in it, the words of the
/// constant and its name with its type.
fn limits(rows: &[(&Value, &str, &str, &str)]) -> String {
    let mut out = "// @generated by `cargo run --bin vis-gen`. Do not edit.\n".to_owned();
    for (schema, pointer, doc, name) in rows {
        let number = schema.pointer(pointer).and_then(Value::as_u64).unwrap();
        out.push_str(&format!("\n/// {doc}\npub const {name} = {number};\n"));
    }
    out
}

fn read_json(path: &Path) -> std::io::Result<Value> {
    serde_json::from_slice(&std::fs::read(path)?).map_err(std::io::Error::other)
}

/// The word with a big first letter.
fn capital(word: &str) -> String {
    let mut letters = word.chars();
    let first = letters.next().map(|letter| letter.to_ascii_uppercase());
    first.into_iter().chain(letters).collect()
}

/// The IDs of the settings of Vis as an enum.
fn setting_names(settings: &Value) -> std::io::Result<String> {
    let mut out = "// @generated by `cargo run --bin vis-gen` from builtins.json. Do not edit.\n\n\
         vis_contract::vocabulary! {\n    \
         /// The settings of Vis itself. An extension adds others.\n    BuiltIn {\n"
        .to_owned();
    for row in settings.as_array().into_iter().flatten() {
        let field = |key| row.get(key).and_then(Value::as_str);
        let (Some(id), Some(label)) = (field("id"), field("label")) else {
            return Err(std::io::Error::other(
                "builtins.json: a setting has an id and a label.",
            ));
        };
        let name: String = id.split('_').map(capital).collect();
        out.push_str(&format!(
            "        /// {label}.\n        {name} => \"{id}\",\n"
        ));
    }
    out.push_str("    }\n}\n");
    Ok(out)
}

/// The extension table of `contract/schema/media.json`, sorted for a binary search.
fn media(schema: &Value) -> std::io::Result<String> {
    let table = schema
        .get("x-vis-extensions")
        .and_then(Value::as_object)
        .ok_or_else(|| std::io::Error::other("media.json: x-vis-extensions must be a map."))?;
    let mut rows: Vec<(&String, &str)> = Vec::new();
    for (extension, row) in table {
        let media = row
            .get("media")
            .and_then(Value::as_str)
            .filter(|m| m.contains('/'));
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

/// The most that one side of a session peer can hold.
fn session_peer_limits(schema: &Value) -> Option<String> {
    let mut out = "// @generated by `cargo run --bin vis-gen`. Do not edit.\n\n\
         pub(super) const MAX: super::Limits = super::Limits {\n"
        .to_owned();
    let limits = schema.pointer("/$defs/limits/properties")?.as_object()?;
    for (name, rule) in limits {
        let most = rule.get("maximum")?.as_u64()?;
        out.push_str(&format!("    {name}: {most},\n"));
    }
    out.push_str("};\n");
    Some(out)
}

/// `x-vis-client-lease`: how long a client may be silent.
#[derive(Deserialize)]
struct Lease {
    touch_ms: u64,
    ttl_ms: u64,
}

fn contract_data(schema: &Value, voice: &Value) -> String {
    let mut out = String::from("// @generated by `cargo run --bin vis-gen`. Do not edit.\n\n");
    let protocol = Protocol::of(schema);
    let lease = Lease::deserialize(schema.get("x-vis-client-lease").unwrap_or(&Value::Null))
        .expect("x-vis-client-lease");
    writeln!(
        out,
        "pub(crate) const PROTOCOL: i64 = {};\n\
         pub(crate) const MIN_CLIENT: i64 = {};\n\
         pub(crate) const MIN_GATEWAY: i64 = {};\n\
         pub(crate) const LEASE_TOUCH_MS: u64 = {};\n\
         pub(crate) const LEASE_TTL_MS: u64 = {};",
        protocol.version, protocol.min_client, protocol.min_gateway, lease.touch_ms, lease.ttl_ms,
    )
    .unwrap();
    let limits = "/$defs/attachment_capabilities/properties";
    let mut limits = schema.pointer(limits).expect("attachment limits").clone();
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
        voice
            .get("x-vis-voice-limits")
            .unwrap_or(&Value::Null)
            .to_string()
    )
    .unwrap();
    out
}

#[cfg(test)]
#[test]
fn a_packed_file_is_compared_by_what_it_holds() {
    let (packed, plain) = (Path::new("a.json.zst"), Path::new("a.json"));
    // Another level gives other bytes for the same data.
    for level in [1, 19] {
        let text = zstd::bulk::compress(b"data data data", level).unwrap();
        assert!(holds(packed, &text, b"data data data"));
        assert!(!holds(packed, &text, b"data data"));
        assert!(!holds(plain, &text, b"data data data"));
    }
    assert!(!holds(packed, b"", b"data"));
    assert!(!holds(packed, b"data", b"data"));
    assert!(holds(plain, b"data", b"data"));
}
