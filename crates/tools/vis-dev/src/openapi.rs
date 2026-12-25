//! OpenAPI 3.1 projection of the canonical gateway schema.
#![expect(
    clippy::unwrap_used,
    clippy::expect_used,
    clippy::panic,
    reason = "The generator must stop on a contract it cannot read"
)]

use serde::{Deserialize, Serialize};
use serde_json::{Map, Value, json};
use std::{
    collections::{BTreeMap, BTreeSet},
    path::Path,
};

/// One path of `x-vis-routes` in `gateway.json`.
#[derive(Debug, Deserialize)]
pub struct Route {
    pub path: String,
    pub audience: Audience,
    #[serde(default)]
    path_parameters: BTreeMap<String, String>,
    /// By the lower-case HTTP method.
    pub operations: BTreeMap<Method, Operation>,
}

#[derive(Debug, Deserialize)]
pub struct Operation {
    pub tag: Tag,
    pub section: String,
    summary: String,
    description: String,
    pub request: RequestBody,
    pub request_schema: Option<String>,
    request_media: Option<Vec<String>>,
    #[serde(default = "yes")]
    body_required: bool,
    pub response: ResponseKind,
    pub response_schema: Option<String>,
    statuses: BTreeMap<String, Status>,
    #[serde(default)]
    parameters: Vec<Value>,
    #[serde(default)]
    pub security: Security,
    #[serde(default)]
    pub protocol_exempt: bool,
}

fn yes() -> bool {
    true
}

/// A status that differs from the usual answer of the operation.
#[derive(Debug, Default, Deserialize)]
struct Status {
    description: Option<String>,
    transport: Option<ResponseKind>,
    schema: Option<String>,
    media: Option<Vec<String>>,
    #[serde(default)]
    headers: Vec<String>,
}

// The names of the variants are the names in `vis_contract::routes`.
#[derive(Clone, Copy, Debug, Deserialize, PartialEq, Eq, PartialOrd, Ord)]
#[serde(rename_all = "lowercase")]
pub enum Method {
    Delete,
    Get,
    Patch,
    Post,
    Put,
}

impl Method {
    fn name(self) -> &'static str {
        match self {
            Self::Delete => "delete",
            Self::Get => "get",
            Self::Patch => "patch",
            Self::Post => "post",
            Self::Put => "put",
        }
    }
}

#[derive(Clone, Copy, Debug, Deserialize, Serialize, PartialEq, Eq)]
#[serde(rename_all = "snake_case")]
pub enum Audience {
    Sdk,
    Public,
    Administration,
}

#[derive(Clone, Copy, Debug, Deserialize, PartialEq, Eq)]
#[serde(rename_all = "snake_case")]
pub enum Tag {
    Mutation,
    Observation,
}

#[derive(Clone, Copy, Debug, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum RequestBody {
    None,
    Json,
    Binary,
}

#[derive(Clone, Copy, Debug, Deserialize, PartialEq, Eq)]
#[serde(rename_all = "snake_case")]
pub enum ResponseKind {
    Json,
    Binary,
    Sse,
    Empty,
    Resource,
    Negotiated,
    Html,
    Markdown,
    Websocket,
}

#[derive(Clone, Copy, Debug, Default, Deserialize, PartialEq, Eq)]
#[serde(rename_all = "snake_case")]
pub enum Security {
    #[default]
    Gateway,
    GatewayOptional,
    ContentTicket,
    GatewayOrContentTicket,
    Public,
}

/// The routes of the gateway schema.
pub fn routes(schema: &Value) -> Vec<Route> {
    Vec::deserialize(schema.get("x-vis-routes").unwrap_or(&Value::Null)).expect("x-vis-routes")
}

/// The wire protocol numbers of the `handshake` shape.
#[derive(Debug)]
pub struct Protocol {
    pub version: i64,
    pub min_client: i64,
    pub min_gateway: i64,
}

impl Protocol {
    pub fn of(schema: &Value) -> Self {
        let number = |field: &str| {
            let path = format!("/$defs/handshake/properties/{field}/const");
            let number = schema.pointer(&path).and_then(Value::as_i64);
            number.unwrap_or_else(|| panic!("No number at {path}"))
        };
        Self {
            version: number("protocol"),
            min_client: number("min_client"),
            min_gateway: number("min_gateway"),
        }
    }
}

pub fn read_schema(root: &Path, name: &str) -> Value {
    assert!(
        name.bytes()
            .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit() || b == b'-' || b == b'_')
    );
    let bytes = std::fs::read(root.join(format!("contract/schema/{name}.json")))
        .expect("read contract schema");
    {
        let mut schema: Value = serde_json::from_slice(&bytes).expect("parse contract schema");
        schema.sort_all_objects();
        schema
    }
}

fn reference(path: &str) -> Value {
    json!({"$ref": path})
}
fn binary() -> Value {
    json!({"type": "string", "format": "binary"})
}
fn text() -> Value {
    json!({"type": "string"})
}

fn media_content(media: &[String], bytes_only: bool) -> Value {
    Value::Object(media.iter().map(|name| {
        (name.clone(), json!({"schema": if !bytes_only && name.starts_with("text/") { text() } else { binary() }}))
    }).collect())
}

fn content(transport: ResponseKind) -> Value {
    match transport {
        ResponseKind::Json => json!({"application/json": {"schema": {}}}),
        ResponseKind::Sse => json!({"text/event-stream": {"schema": text()}}),
        ResponseKind::Html => json!({"text/html": {"schema": text()}}),
        ResponseKind::Markdown => json!({"text/markdown": {"schema": text()}}),
        ResponseKind::Binary => json!({"application/octet-stream": {"schema": binary()}}),
        ResponseKind::Resource => json!({"*/*": {}}),
        ResponseKind::Negotiated => {
            json!({"application/json": {"schema": {}}, "text/plain": {"schema": text()}})
        }
        ResponseKind::Empty | ResponseKind::Websocket => Value::Null,
    }
}

fn apply_schema(content: &mut Value, schema: Option<&String>) {
    if let Some((media, schema)) = content
        .get_mut("application/json")
        .and_then(Value::as_object_mut)
        .zip(schema)
    {
        let target = if schema.contains(".json") {
            reference(schema)
        } else {
            reference(&format!("#/$defs/{schema}"))
        };
        media.insert("schema".into(), target);
    }
}

fn status_description(code: &str) -> &'static str {
    match code {
        "200" => "The result of the call.",
        "201" => "The new record.",
        "202" => "The gateway accepted the work and does it in the background.",
        "204" => "The call succeeded and has no body.",
        "101" => "The connection is now a WebSocket.",
        "206" => "The requested byte range.",
        "304" => "The copy that the caller holds is current.",
        "400" => "The request is not valid. The body names the reason.",
        "403" => "The caller is not permitted to make this call.",
        "404" => "The target does not exist.",
        "409" => "The call conflicts with the current state.",
        "413" => "The body is larger than the limit.",
        "416" => "The byte range is outside the content.",
        "425" => "The engine is not ready. Try again later.",
        _ => panic!("missing description for HTTP {code}"),
    }
}

fn responses(operation: &Operation) -> Value {
    let mut result: Map<String, Value> = ["4XX", "5XX", "default"]
        .into_iter()
        .map(|code| (code.into(), reference("#/components/responses/error")))
        .collect();
    if !operation.protocol_exempt {
        let refused = reference("#/components/responses/incompatible_protocol");
        result.insert("426".into(), refused);
    }
    let usual = Status::default();
    let mut statuses: Vec<_> = operation.statuses.iter().collect();
    let usual_code = match operation.response {
        ResponseKind::Empty => "204",
        ResponseKind::Websocket => "101",
        ResponseKind::Json
        | ResponseKind::Binary
        | ResponseKind::Sse
        | ResponseKind::Resource
        | ResponseKind::Negotiated
        | ResponseKind::Html
        | ResponseKind::Markdown => "200",
    }
    .to_owned();
    if !statuses
        .iter()
        .any(|(code, _)| code.starts_with(['1', '2']))
    {
        statuses.push((&usual_code, &usual));
    }
    for (code, info) in statuses {
        let description = info.description.as_deref();
        let mut response = Map::new();
        let description = description.unwrap_or_else(|| status_description(code));
        response.insert("description".into(), description.into());
        let mut body = info.media.as_ref().map_or_else(
            || content(info.transport.unwrap_or(operation.response)),
            |media| media_content(media, false),
        );
        if !body.is_null() {
            let schema = info.schema.as_ref().or(operation.response_schema.as_ref());
            apply_schema(&mut body, schema);
            response.insert("content".into(), body);
        }
        if !info.headers.is_empty() {
            let headers = info.headers.iter();
            let headers = headers.map(|header| (header.clone(), json!({"schema": text()})));
            response.insert("headers".into(), Value::Object(headers.collect()));
        }
        result.insert(code.clone(), Value::Object(response));
    }
    Value::Object(result)
}

fn operation(path: &str, method: Method, audience: Audience, op: &Operation) -> Value {
    let id = std::iter::once(method.name())
        .chain(
            path.split(|ch: char| !ch.is_ascii_alphanumeric())
                .filter(|s| !s.is_empty()),
        )
        .collect::<Vec<_>>()
        .join("_");
    let mut body = match (&op.request_media, op.request) {
        (Some(media), _) => media_content(media, true),
        (None, RequestBody::None) => Value::Null,
        (None, RequestBody::Json) => content(ResponseKind::Json),
        (None, RequestBody::Binary) => content(ResponseKind::Binary),
    };
    let body = (!body.is_null()).then(|| {
        apply_schema(&mut body, op.request_schema.as_ref());
        json!({"required": op.body_required, "content": body})
    });
    let mut parameters = op.parameters.clone();
    if !op.protocol_exempt && op.security != Security::ContentTicket {
        parameters.push(reference(
            if op.security == Security::GatewayOrContentTicket {
                "#/components/parameters/client_protocol_or_ticket"
            } else {
                "#/components/parameters/client_protocol"
            },
        ));
        parameters.push(reference(
            "#/components/parameters/minimum_gateway_protocol",
        ));
    }
    let parameters = (!parameters.is_empty()).then(|| Value::Array(parameters));
    let schemes = match op.security {
        _ if op.response == ResponseKind::Websocket => Some(json!([{"voice_ticket": []}])),
        Security::GatewayOptional => Some(json!([{"bearer": []}, {"gateway_secret": []}, {}])),
        Security::ContentTicket => Some(json!([{"content_ticket": []}])),
        Security::GatewayOrContentTicket => {
            Some(json!([{"bearer": []}, {"gateway_secret": []}, {"content_ticket": []}]))
        }
        Security::Public => Some(json!([])),
        Security::Gateway => (audience == Audience::Public).then(|| json!([])),
    };
    let mut result = Map::from_iter([
        ("operationId".into(), id.into()),
        ("summary".into(), op.summary.as_str().into()),
        ("description".into(), op.description.as_str().into()),
        ("tags".into(), json!([op.section])),
        ("x-vis-audience".into(), json!(audience)),
        ("responses".into(), responses(op)),
    ]);
    for (key, value) in [
        ("requestBody", body),
        ("parameters", parameters),
        ("security", schemes),
    ] {
        result.extend(value.map(|value| (key.to_owned(), value)));
    }
    Value::Object(result)
}

fn rewrite_refs(value: &mut Value, source: &str, pending: &mut BTreeSet<String>) {
    match value {
        Value::Array(values) => values
            .iter_mut()
            .for_each(|v| rewrite_refs(v, source, pending)),
        Value::Object(object) => {
            for v in object.values_mut() {
                rewrite_refs(v, source, pending);
            }
            if let Some(reference) = object.get_mut("$ref") {
                let original = reference.as_str().expect("schema reference");
                if original.starts_with("#/components/") {
                    return;
                }
                let (file, pointer) = original.split_once('#').unwrap_or((original, ""));
                let target = if file.is_empty() {
                    source
                } else {
                    file.rsplit('/')
                        .next()
                        .unwrap()
                        .strip_suffix(".json")
                        .unwrap()
                };
                *reference = if target == "gateway" {
                    json!(format!(
                        "#/components/schemas/{}",
                        pointer.strip_prefix("/$defs/").unwrap()
                    ))
                } else {
                    pending.insert(target.into());
                    json!(format!("#/components/schemas/schema.{target}{pointer}"))
                };
            }
        }
        _ => (),
    }
}

pub fn generate(root: &Path, schema: &Value) -> String {
    let known: BTreeMap<String, String> =
        BTreeMap::deserialize(schema.get("x-vis-path-parameters").unwrap_or(&Value::Null))
            .expect("x-vis-path-parameters");
    let mut paths = Map::new();
    for route in routes(schema) {
        let mut params = Vec::new();
        let path = route.path.split('/').map(|segment| {
            if let Some(name) = segment.strip_prefix([':', '*']) {
                let description = route.path_parameters.get(name).or_else(|| known.get(name));
                let description = description.expect("path parameter description");
                params.push(json!({"name": name, "in": "path", "required": true, "description": description, "schema": text()}));
                format!("{{{name}}}")
            } else { segment.into() }
        }).collect::<Vec<_>>().join("/");
        let operations = route.operations.iter();
        let mut item: Map<String, Value> = operations
            .map(|(method, op)| {
                let row = operation(&path, *method, route.audience, op);
                (method.name().into(), row)
            })
            .collect();
        if !params.is_empty() {
            item.insert("parameters".into(), Value::Array(params));
        }
        paths.insert(path, Value::Object(item));
    }
    let mut paths = Value::Object(paths);
    let mut pending = BTreeSet::new();
    let mut seen = BTreeSet::new();
    let mut schemas = schema.get("$defs").cloned().unwrap_or_default();
    rewrite_refs(&mut paths, "gateway", &mut pending);
    rewrite_refs(&mut schemas, "gateway", &mut pending);
    while let Some(target) = pending.pop_first() {
        if !seen.insert(target.clone()) {
            continue;
        }
        let mut document = read_schema(root, &target);
        let properties = document.as_object_mut().unwrap();
        properties.remove("$id");
        properties.remove("$schema");
        rewrite_refs(&mut document, &target, &mut pending);
        schemas[format!("schema.{target}")] = document;
    }
    let protocol = Protocol::of(schema);
    let mut document = json!({
        "openapi": "3.1.1",
        "info": {"title": "Vis Gateway", "version": protocol.version.to_string(), "summary": "The HTTP API of a Vis gateway.",
        "description": concat!("Each Vis client, the Python SDK included, uses this API: sessions and their turns, events, files, apps, voice, providers, automations and the gateway itself.\n\n",
            "`info.version` is the wire protocol version. A client sends its own protocol in the `x-vis-protocol` header. When the gateway cannot serve that protocol, it answers 426 with the protocol numbers that it accepts. The routes that report the identity of the gateway answer every protocol, so a client can always read the reason.\n\n",
            "The response media type tells you how to read the body. The `x-vis-audience` of an operation tells who calls it: `public` needs no token, `sdk` is the client API and `administration` is local lifecycle and metrics."),
        "license": {"name": "MIT"}},
        "servers": [{"url": "/", "description": "The gateway that served this document."}],
        "security": [{"bearer": []}, {"gateway_secret": []}], "tags": schema.get("x-vis-route-sections"),
        "x-vis-protocol": {"version": protocol.version, "minimum_client": protocol.min_client, "minimum_gateway": protocol.min_gateway},
        "components": components(&schemas), "paths": paths,
    });
    document.sort_all_objects();
    serde_json::to_string(&document).expect("encode OpenAPI")
}

fn components(schemas: &Value) -> Value {
    json!({
        "schemas": schemas,
        "parameters": {
            "client_protocol": {"name": "x-vis-protocol", "in": "header", "required": true, "description": "The wire protocol version that the client uses.", "schema": {"type": "integer"}},
            "client_protocol_or_ticket": {"name": "x-vis-protocol", "in": "header", "required": false, "description": "Send the client wire protocol version unless the request includes a content ticket.", "schema": {"type": "integer"}},
            "minimum_gateway_protocol": {"name": "x-vis-min-gateway-protocol", "in": "header", "description": "The oldest gateway wire protocol version that the client accepts. The default is the value of x-vis-protocol.", "schema": {"type": "integer"}},
        },
        "securitySchemes": {
            "bearer": {"type": "http", "scheme": "bearer", "description": "Use the gateway token when authentication is required. Non-loopback binds require it. On loopback, the gateway can require it with --require-token. Public routes and routes that accept a valid ticket can use their own access rules."},
            "gateway_secret": {"type": "apiKey", "in": "header", "name": "x-vis-gateway-secret", "description": "The same secret, as the header a same-machine client already sends."},
            "content_ticket": {"type": "apiKey", "in": "query", "name": "ticket", "description": "Use the signed ticket and expiry from the link response."},
            "voice_ticket": {"type": "apiKey", "in": "header", "name": "Sec-WebSocket-Protocol", "description": "Send vis-voice.v1 and vis-ticket.<ticket> as subprotocols. Use the one-use ticket from the start response. Keep the Origin from the start request."},
        },
        "responses": {
            "error": {"description": "The call was refused; the body names the reason.", "content": {"application/json": {"schema": reference("#/components/schemas/error_response")}}},
            "incompatible_protocol": {"description": "Send a compatible Vis protocol version.", "content": {"application/json": {"schema": reference("#/components/schemas/incompatible_protocol")}}},
        }
    })
}
