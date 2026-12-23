//! OpenAPI 3.1 projection of the canonical gateway schema.
#![expect(
    clippy::unwrap_used,
    clippy::expect_used,
    clippy::panic,
    reason = "The generator must stop on a contract it cannot read"
)]

use serde_json::{Value, json};
use std::{collections::BTreeSet, path::Path};

pub(crate) fn read_schema(root: &Path, name: &str) -> Value {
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

fn media_content(media: &Value, bytes_only: bool) -> Value {
    Value::Object(media.as_array().unwrap().iter().map(|name| {
        let name = name.as_str().unwrap();
        (name.to_owned(), json!({"schema": if !bytes_only && name.starts_with("text/") { text() } else { binary() }}))
    }).collect())
}

fn content(transport: &str) -> Value {
    match transport {
        "json" => json!({"application/json": {"schema": {}}}),
        "sse" => json!({"text/event-stream": {"schema": text()}}),
        "html" => json!({"text/html": {"schema": text()}}),
        "markdown" => json!({"text/markdown": {"schema": text()}}),
        "binary" => json!({"application/octet-stream": {"schema": binary()}}),
        "resource" => json!({"*/*": {}}),
        "negotiated" => {
            json!({"application/json": {"schema": {}}, "text/plain": {"schema": text()}})
        }
        _ => Value::Null,
    }
}

fn apply_schema(content: &mut Value, schema: Option<&str>) {
    if let Some((media, schema)) = content.get_mut("application/json").zip(schema) {
        media["schema"] = if schema.contains(".json") {
            reference(schema)
        } else {
            reference(&format!("#/$defs/{schema}"))
        };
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

fn responses(operation: &Value) -> Value {
    let mut result = json!({});
    for code in ["4XX", "5XX", "default"] {
        result[code] = reference("#/components/responses/error");
    }
    if operation["protocol_exempt"] != true {
        result["426"] = reference("#/components/responses/incompatible_protocol");
    }
    let transport = operation["response"].as_str().unwrap();
    let mut statuses = operation["statuses"]
        .as_object()
        .cloned()
        .unwrap_or_default();
    if !statuses.keys().any(|k| k.starts_with(['1', '2'])) {
        let status = match transport {
            "empty" => "204",
            "websocket" => "101",
            _ => "200",
        };
        statuses.insert(status.into(), json!({}));
    }
    for (code, info) in statuses {
        let description = info["description"]
            .as_str()
            .unwrap_or_else(|| status_description(&code));
        let mut response = json!({"description": description});
        let mut body = info.get("media").map_or_else(
            || content(info["transport"].as_str().unwrap_or(transport)),
            |m| media_content(m, false),
        );
        if !body.is_null() {
            apply_schema(
                &mut body,
                info["schema"]
                    .as_str()
                    .or(operation["response_schema"].as_str()),
            );
            response["content"] = body;
        }
        if let Some(headers) = info["headers"].as_array().filter(|h| !h.is_empty()) {
            response["headers"] = Value::Object(
                headers
                    .iter()
                    .map(|header| (header.as_str().unwrap().into(), json!({"schema": text()})))
                    .collect(),
            );
        }
        result[code] = response;
    }
    result
}

fn operation(path: &str, method: &str, audience: &Value, op: &Value) -> Value {
    let id = std::iter::once(method)
        .chain(
            path.split(|ch: char| !ch.is_ascii_alphanumeric())
                .filter(|s| !s.is_empty()),
        )
        .collect::<Vec<_>>()
        .join("_");
    let mut result = json!({"operationId": id, "summary": op["summary"], "description": op["description"],
        "tags": [op["section"]], "x-vis-audience": audience, "responses": responses(op)});
    let mut body = op.get("request_media").map_or_else(
        || content(op["request"].as_str().unwrap()),
        |m| media_content(m, true),
    );
    if !body.is_null() {
        apply_schema(&mut body, op["request_schema"].as_str());
        result["requestBody"] = json!({"required": op["body_required"] != false, "content": body});
    }
    let mut parameters = op["parameters"].as_array().cloned().unwrap_or_default();
    let security = op["security"].as_str().unwrap_or_default();
    if op["protocol_exempt"] != true && security != "content_ticket" {
        parameters.push(reference(if security == "gateway_or_content_ticket" {
            "#/components/parameters/client_protocol_or_ticket"
        } else {
            "#/components/parameters/client_protocol"
        }));
        parameters.push(reference(
            "#/components/parameters/minimum_gateway_protocol",
        ));
    }
    if !parameters.is_empty() {
        result["parameters"] = json!(parameters);
    }
    let schemes = match security {
        "gateway_optional" => json!([{"bearer": []}, {"gateway_secret": []}, {}]),
        "content_ticket" => json!([{"content_ticket": []}]),
        "gateway_or_content_ticket" => {
            json!([{"bearer": []}, {"gateway_secret": []}, {"content_ticket": []}])
        }
        "public" => json!([]),
        _ if audience == "public" => json!([]),
        _ => Value::Null,
    };
    if op["response"] == "websocket" {
        result["security"] = json!([{"voice_ticket": []}]);
    } else if !schemes.is_null() {
        result["security"] = schemes;
    }
    result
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

pub(crate) fn generate(root: &Path, schema: &Value) -> String {
    let mut paths = json!({});
    for route in schema["x-vis-routes"].as_array().unwrap() {
        let mut params = Vec::new();
        let path = route["path"].as_str().unwrap().split('/').map(|segment| {
            if let Some(name) = segment.strip_prefix([':', '*']) {
                let description = route["path_parameters"][name].as_str().or_else(|| schema["x-vis-path-parameters"][name].as_str()).expect("path parameter description");
                params.push(json!({"name": name, "in": "path", "required": true, "description": description, "schema": text()}));
                format!("{{{name}}}")
            } else { segment.into() }
        }).collect::<Vec<_>>().join("/");
        let mut item = json!({});
        for (method, op) in route["operations"].as_object().unwrap() {
            item[method] = operation(&path, method, &route["audience"], op);
        }
        if !params.is_empty() {
            item["parameters"] = json!(params);
        }
        paths[path] = item;
    }
    let mut pending = BTreeSet::new();
    let mut seen = BTreeSet::new();
    let mut schemas = schema["$defs"].clone();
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
    let mut components = components();
    components["schemas"] = schemas;
    let protocol = &schema["$defs"]["handshake"]["properties"];
    let version = &protocol["protocol"]["const"];
    let mut document = json!({
        "openapi": "3.1.1",
        "info": {"title": "Vis Gateway", "version": version.to_string(), "summary": "The HTTP API of a Vis gateway.",
        "description": concat!("Each Vis client, the Python SDK included, uses this API: sessions and their turns, events, files, apps, voice, providers, automations and the gateway itself.\n\n",
            "`info.version` is the wire protocol version. A client sends its own protocol in the `x-vis-protocol` header. When the gateway cannot serve that protocol, it answers 426 with the protocol numbers that it accepts. The routes that report the identity of the gateway answer every protocol, so a client can always read the reason.\n\n",
            "The response media type tells you how to read the body. The `x-vis-audience` of an operation tells who calls it: `public` needs no token, `sdk` is the client API and `administration` is local lifecycle and metrics."),
        "license": {"name": "MIT"}},
        "servers": [{"url": "/", "description": "The gateway that served this document."}],
        "security": [{"bearer": []}, {"gateway_secret": []}], "tags": schema["x-vis-route-sections"],
        "x-vis-protocol": {"version": version, "minimum_client": protocol["min_client"]["const"], "minimum_gateway": protocol["min_gateway"]["const"]},
        "components": components, "paths": paths,
    });
    document.sort_all_objects();
    serde_json::to_string(&document).expect("encode OpenAPI")
}

fn components() -> Value {
    json!({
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
