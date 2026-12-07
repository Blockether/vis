//! Bind form elicitation to the calling turn, not to the server connection.

use serde_json::{Map, Value, json};
use std::rc::Weak;
use tokio::sync::oneshot;
use vis_core::{Gateway, mcp::CallInput, services::ApiFuture, views::Owner};
use vis_guest_native::CallbackCancel;

pub(in crate::host) struct FormContext<'a> {
    pub gateway: Weak<Gateway>,
    pub sid: &'a str,
    pub activation: &'a str,
    pub cancel: &'a CallbackCancel,
}

pub(super) struct Form<'a> {
    context: FormContext<'a>,
    server: &'a str,
}

impl<'a> Form<'a> {
    pub(super) fn new(context: FormContext<'a>, server: &'a str) -> Self {
        Self { context, server }
    }
}

impl CallInput for Form<'_> {
    fn form(&self, params: Value) -> ApiFuture<'_, Value> {
        Box::pin(async move {
            let gateway = self.context.gateway.clone();
            let sid = self.context.sid.to_owned();
            let activation = self.context.activation.to_owned();
            let cancel = self.context.cancel.clone();
            let Some((body, properties)) = request(self.server, &params) else {
                return Ok(json!({"action":"cancel"}));
            };
            let (mut send, answer) = oneshot::channel();
            // A dropped request closes this View even if the caller is no
            // longer polling the MCP future.
            crate::server::spawn_local(Box::pin(async move {
                let views = gateway
                    .upgrade()
                    .filter(|gw| gw.services().turns.active_activation(&sid, &activation))
                    .map(|gw| gw.views().clone());
                if let Some(views) = views.filter(|_| !cancel.is_cancelled() && !send.is_closed()) {
                    let result = views
                        .ask_input(
                            gateway.clone(),
                            &sid,
                            Owner::Guest,
                            body,
                            Box::pin(async {
                                tokio::select! {
                                    () = send.closed() => (),
                                    () = super::super::callbacks::cancelled(&cancel) => (),
                                }
                            }),
                        )
                        .await;
                    if gateway
                        .upgrade()
                        .is_some_and(|gw| gw.services().turns.active_activation(&sid, &activation))
                        && !cancel.is_cancelled()
                    {
                        let _ = send.send(result);
                    }
                }
            }));
            match answer.await {
                Ok(Ok(value)) if value["is_submitted"] == true => {
                    let content = content(&properties, &value["values"]);
                    Ok(
                        json!({"action":if content.is_some() { "accept" } else { "cancel" },"content":content}),
                    )
                }
                Ok(Ok(value)) if value["reason"] == "cancelled" => Ok(json!({"action":"decline"})),
                _ => Ok(json!({"action":"cancel"})),
            }
        })
    }
}

fn request(server: &str, params: &Value) -> Option<(Value, Map<String, Value>)> {
    let schema = &params["requestedSchema"];
    let properties = schema["properties"]
        .as_object()
        .cloned()
        .unwrap_or_default();
    if properties.len() > 32
        || properties.iter().any(|(name, spec)| {
            name.trim() != name || name.is_empty() || name.len() > 128 || !spec.is_object()
        })
    {
        return None;
    }
    let message = params["message"].as_str().unwrap_or("").trim();
    let mut nodes = Vec::new();
    for (name, spec) in &properties {
        let required = schema["required"]
            .as_array()
            .is_some_and(|a| a.iter().any(|n| n == name));
        let label = spec["title"]
            .as_str()
            .filter(|s| !s.trim().is_empty())
            .unwrap_or(name);
        let mut node = json!({"id":name,"type":"plaintext","label":label,"is_required":required});
        if let Some(desc) = spec["description"]
            .as_str()
            .filter(|s| !s.trim().is_empty())
        {
            node["description"] = json!(desc);
        }
        let multi = spec["type"] == "array";
        let options = choices(if multi { &spec["items"] } else { spec });
        let default = &spec["default"];
        if !options.is_empty() {
            node["type"] = json!("select");
            if multi {
                node["is_multiple"] = json!(true);
                let mut values = Vec::new();
                if let Some(default) = default.as_array() {
                    values.extend(
                        options
                            .iter()
                            .map(|o| &o["value"])
                            .filter(|v| default.contains(v)),
                    );
                }
                node["default"] = json!(values);
            } else if options.iter().any(|o| &o["value"] == default) {
                node["default"] = default.clone();
            }
            node["options"] = json!(options);
        } else if spec["type"] == "boolean" {
            node["type"] = json!("checkbox");
            node["is_required"] = json!(false);
            node["default"] = json!(*default == true);
        } else if matches!(spec["type"].as_str(), Some("integer" | "number")) {
            if default.is_number() {
                node["default"] = json!(default.to_string());
            }
        } else if spec["type"] == "string" {
            for (field, key) in [("minLength", "min_length"), ("maxLength", "max_length")] {
                if let Some(n) = spec[field].as_u64().filter(|n| *n > 0)
                    && let Some(node) = node.as_object_mut()
                {
                    node.insert(key.into(), json!(n));
                }
            }
            if let Some(hint) = match spec["format"].as_str() {
                Some("date") => Some("YYYY-MM-DD"),
                Some("date-time") => Some("YYYY-MM-DDThh:mm:ssZ"),
                Some("email") => Some("name@example.com"),
                Some("uri") => Some("https://example.com"),
                _ => None,
            } {
                node["placeholder"] = json!(hint);
            }
            if default.as_str().is_some_and(|s| !s.trim().is_empty()) {
                node["default"] = default.clone();
            }
        } else {
            return None;
        }
        nodes.push(node);
    }
    let mut body = json!({"title":format!("MCP server {server} asks for input"),"submit_label":"Send","cancel_label":"Decline"});
    if nodes.is_empty() {
        nodes.push(json!({"id":"question","type":"paragraph","text":if message.is_empty() { "Continue?" } else { message }}));
    } else if !message.is_empty() {
        body["description"] = json!(message);
    }
    body["nodes"] = json!(nodes);
    Some((body, properties))
}

fn choices(schema: &Value) -> Vec<Value> {
    let values: Vec<_> = schema
        .get("oneOf")
        .or_else(|| schema.get("anyOf"))
        .and_then(Value::as_array)
        .into_iter()
        .flatten()
        .filter_map(|row| {
            let value = row["const"].as_str()?;
            Some(json!({"value":value,"label":row["title"].as_str().unwrap_or(value)}))
        })
        .collect();
    if !values.is_empty() {
        return values;
    }
    schema["enum"].as_array().into_iter().flatten().filter_map(Value::as_str).enumerate()
        .map(|(i, value)| json!({"value":value,"label":schema["enumNames"].get(i).and_then(Value::as_str).unwrap_or(value)})).collect()
}

fn content(properties: &Map<String, Value>, values: &Value) -> Option<Value> {
    let mut content = Map::new();
    for (key, spec) in properties {
        let value = &values[key];
        let value = match spec["type"].as_str() {
            Some("boolean") => json!(*value == true),
            Some("array") => Value::Array(value.as_array().cloned().unwrap_or_default()),
            Some(kind @ ("integer" | "number")) => {
                let Some(text) = value.as_str().map(str::trim).filter(|s| !s.is_empty()) else {
                    continue;
                };
                let number = if let Ok(n) = text.parse::<i64>() {
                    json!(n)
                } else if kind == "number" {
                    let n = text.parse::<f64>().ok()?;
                    json!(n.is_finite().then_some(n)?)
                } else {
                    return None;
                };
                let n = number.as_f64()?;
                if spec["minimum"].as_f64().is_some_and(|min| n < min)
                    || spec["maximum"].as_f64().is_some_and(|max| n > max)
                {
                    return None;
                }
                number
            }
            _ if value.as_str().is_some_and(|s| !s.trim().is_empty()) => value.clone(),
            _ => continue,
        };
        content.insert(key.clone(), value);
    }
    Some(Value::Object(content))
}
