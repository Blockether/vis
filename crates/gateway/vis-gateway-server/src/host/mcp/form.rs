//! Bind form elicitation, sampling and roots to the calling turn, not to the server connection.

use serde::{
    Deserialize, Deserializer, Serialize,
    de::value::{CowStrDeserializer, Error},
};
use serde_json::{Map, Value, json};
use std::{fmt::Write as _, path::Path, sync::Weak};
use tokio::sync::oneshot;
use vis_contract::{
    foreign::{self, count, filled, number, object, rows, string, trimmed, values, word, words},
    view::{InputAnswer, InputReason},
};
use vis_gateway_core::{
    Gateway,
    mcp::{CallInput, FormAnswer, Root, Sampled},
    services::ApiFuture,
    views::Owner,
};
use vis_tools::worker::host::CallbackCancel;

pub(in crate::host) struct FormContext<'a> {
    pub gateway: Weak<Gateway>,
    pub sid: &'a str,
    pub activation: &'a str,
    pub cancel: &'a CallbackCancel,
    /// The MCP roots of the session, from [`session_roots`].
    pub roots: &'a [Root],
    /// The model of the calling turn, for a sampling request.
    pub model: Option<&'a super::sampling::Model>,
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

impl Form<'_> {
    /// Show the View `body` to the person of the calling turn. `None` when the
    /// turn ends or the View closes without an answer.
    async fn ask(&self, body: Value) -> Option<InputAnswer> {
        let gateway = self.context.gateway.clone();
        let sid = self.context.sid.to_owned();
        let activation = self.context.activation.to_owned();
        let cancel = self.context.cancel.clone();
        let (send, answer) = oneshot::channel();
        // A dropped request closes this View even if the caller is no
        // longer polling the MCP future.
        crate::server::spawn(Box::pin(show(gateway, sid, activation, cancel, body, send)));
        answer.await.ok()?.ok()
    }
}

type Answer = Result<InputAnswer, vis_gateway_core::ApiError>;

/// Show `body` while the turn `activation` of `sid` is active and send the
/// answer. A closed `send` closes the View.
async fn show(
    gateway: Weak<Gateway>,
    sid: String,
    activation: String,
    cancel: CallbackCancel,
    body: Value,
    mut send: oneshot::Sender<Answer>,
) {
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
                        () = cancel.cancelled() => (),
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
}

impl CallInput for Form<'_> {
    fn roots(&self) -> Option<Vec<Root>> {
        Some(self.context.roots.to_vec())
    }

    fn form(&self, params: Value) -> ApiFuture<'_, FormAnswer> {
        Box::pin(async move {
            let Some((body, fields)) = request(self.server, &params) else {
                return Ok(FormAnswer::Cancel);
            };
            Ok(match self.ask(body).await {
                Some(answer) if answer.is_submitted => {
                    content(&fields, &answer.values.unwrap_or_default())
                        .map_or(FormAnswer::Cancel, |content| FormAnswer::Accept { content })
                }
                Some(answer) if answer.reason == InputReason::Cancelled => FormAnswer::Decline,
                Some(_) | None => FormAnswer::Cancel,
            })
        })
    }

    /// Without a model the request is refused, and the person is not asked.
    fn sample(&self, params: Value) -> ApiFuture<'_, Option<Sampled>> {
        Box::pin(async move {
            let Some(model) = self.context.model else {
                return Ok(None);
            };
            let request = super::sampling::Request::of(&params);
            let allowed = self
                .ask(request.view(self.server))
                .await
                .is_some_and(|answer| answer.is_submitted);
            if !allowed || request.is_empty() {
                return Ok(None);
            }
            Ok(model.answer(&request).await)
        })
    }
}

/// The parameters of `elicitation/create`.
#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct Elicitation {
    #[serde(deserialize_with = "trimmed")]
    message: Option<String>,
    #[serde(deserialize_with = "object")]
    requested_schema: Schema,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Schema {
    #[serde(deserialize_with = "foreign::fields")]
    properties: Option<Map<String, Value>>,
    #[serde(deserialize_with = "words")]
    required: Vec<String>,
}

#[derive(Clone, Copy, Deserialize, Eq, PartialEq)]
#[serde(rename_all = "lowercase")]
enum Kind {
    String,
    Boolean,
    Integer,
    Number,
    Array,
}

/// `None` for a type that a form cannot show.
fn kind<'de, D: Deserializer<'de>>(from: D) -> Result<Option<Kind>, D::Error> {
    let word = word(from)?.map(CowStrDeserializer::<Error>::new);
    Ok(word.and_then(|word| Kind::deserialize(word).ok()))
}

#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct Property {
    #[serde(rename = "type", deserialize_with = "kind")]
    kind: Option<Kind>,
    #[serde(deserialize_with = "filled")]
    title: Option<String>,
    #[serde(deserialize_with = "filled")]
    description: Option<String>,
    #[serde(deserialize_with = "filled")]
    format: Option<String>,
    default: Value,
    #[serde(deserialize_with = "count")]
    min_length: Option<u64>,
    #[serde(deserialize_with = "count")]
    max_length: Option<u64>,
    #[serde(deserialize_with = "number")]
    minimum: Option<f64>,
    #[serde(deserialize_with = "number")]
    maximum: Option<f64>,
    /// The choices of a list.
    #[serde(deserialize_with = "object")]
    items: Choices,
}

/// The values that a schema allows, in each form that MCP has for them.
#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct Choices {
    #[serde(deserialize_with = "rows")]
    one_of: Vec<Choice>,
    #[serde(deserialize_with = "rows")]
    any_of: Vec<Choice>,
    #[serde(rename = "enum", deserialize_with = "words")]
    values: Vec<String>,
    #[serde(deserialize_with = "names")]
    enum_names: Vec<Option<String>>,
}

/// The label of each value. A label that is not a text keeps its place.
fn names<'de, D: Deserializer<'de>>(from: D) -> Result<Vec<Option<String>>, D::Error> {
    let names = values(from)?.into_iter().map(|name| {
        let Value::String(name) = name else {
            return None;
        };
        Some(name)
    });
    Ok(names.collect())
}

/// A choice without a text as its value is no choice.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Choice {
    #[serde(rename = "const", deserialize_with = "string")]
    value: Option<String>,
    #[serde(deserialize_with = "string")]
    title: Option<String>,
}

/// One choice of a View.
#[derive(Serialize)]
struct Item {
    value: String,
    label: String,
}

/// One input of the form.
struct Field {
    name: String,
    is_required: bool,
    property: Property,
    options: Vec<Item>,
}

/// One node of the View.
#[derive(Serialize)]
struct Node<'a> {
    id: &'a str,
    #[serde(rename = "type")]
    kind: &'static str,
    label: &'a str,
    is_required: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    description: Option<&'a str>,
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    is_multiple: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    default: Option<Value>,
    #[serde(skip_serializing_if = "<[Item]>::is_empty")]
    options: &'a [Item],
    #[serde(skip_serializing_if = "Option::is_none")]
    min_length: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    max_length: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    placeholder: Option<&'static str>,
}

impl Choices {
    fn items(self) -> Vec<Item> {
        let item = |value: String, label: Option<String>| Item {
            label: label.unwrap_or_else(|| value.clone()),
            value,
        };
        for rows in [self.one_of, self.any_of] {
            let rows = rows.into_iter();
            let items: Vec<_> = rows
                .filter_map(|row| Some(item(row.value?, row.title)))
                .collect();
            if !items.is_empty() {
                return items;
            }
        }
        let names = self.enum_names.into_iter().chain(std::iter::repeat(None));
        let values = self.values.into_iter().zip(names);
        values.map(|(value, name)| item(value, name)).collect()
    }
}

impl Field {
    /// `None` for a name or a schema that a form cannot show.
    fn read(name: String, spec: &Value, required: &[String]) -> Option<Self> {
        if name.trim() != name || name.is_empty() || name.len() > 128 || !spec.is_object() {
            return None;
        }
        let mut property: Property = foreign::view(spec);
        let choices: Choices = if property.kind == Some(Kind::Array) {
            std::mem::take(&mut property.items)
        } else {
            foreign::view(spec)
        };
        Some(Self {
            is_required: required.contains(&name),
            name,
            property,
            options: choices.items(),
        })
    }

    /// The default of a select: only values that it offers.
    fn selected(&self) -> Option<Value> {
        let default = &self.property.default;
        let values = self.options.iter().map(|option| &option.value);
        if self.property.kind == Some(Kind::Array) {
            let chosen = default.as_array().map_or(&[][..], Vec::as_slice);
            let kept = values.filter(|value| chosen.iter().any(|v| v == *value));
            return Some(kept.cloned().collect());
        }
        values
            .into_iter()
            .any(|value| default == value)
            .then(|| default.clone())
    }

    fn node(&self) -> Option<Node<'_>> {
        let property = &self.property;
        let default = &property.default;
        let mut node = Node {
            id: &self.name,
            kind: "plaintext",
            label: property.title.as_deref().unwrap_or(&self.name),
            is_required: self.is_required,
            description: property.description.as_deref(),
            is_multiple: false,
            default: None,
            options: &self.options,
            min_length: None,
            max_length: None,
            placeholder: None,
        };
        if !self.options.is_empty() {
            node.kind = "select";
            node.is_multiple = property.kind == Some(Kind::Array);
            node.default = self.selected();
            return Some(node);
        }
        match property.kind? {
            Kind::Boolean => {
                node.kind = "checkbox";
                node.is_required = false;
                node.default = Some((*default == true).into());
            }
            Kind::Integer | Kind::Number => {
                node.default = default.is_number().then(|| default.to_string().into());
            }
            Kind::String => {
                node.min_length = property.min_length.filter(|n| *n > 0);
                node.max_length = property.max_length.filter(|n| *n > 0);
                node.placeholder = match property.format.as_deref() {
                    Some("date") => Some("YYYY-MM-DD"),
                    Some("date-time") => Some("YYYY-MM-DDThh:mm:ssZ"),
                    Some("email") => Some("name@example.com"),
                    Some("uri") => Some("https://example.com"),
                    _ => None,
                };
                let is_filled = default.as_str().is_some_and(|s| !s.trim().is_empty());
                node.default = is_filled.then(|| default.clone());
            }
            Kind::Array => return None,
        }
        Some(node)
    }

    /// Add the value for the server. An empty input adds nothing, and `None` is a bad one.
    fn answer(&self, value: Option<&Value>, content: &mut Map<String, Value>) -> Option<()> {
        let text = value.and_then(Value::as_str).map(str::trim);
        let text = text.filter(|text| !text.is_empty());
        let answer = match self.property.kind {
            Some(Kind::Boolean) => Some((value == Some(&Value::Bool(true))).into()),
            Some(Kind::Array) => {
                let list = value.filter(|value| value.is_array()).cloned();
                Some(list.unwrap_or_else(|| Value::Array(Vec::new())))
            }
            Some(kind @ (Kind::Integer | Kind::Number)) => match text {
                Some(text) => Some(self.number(kind, text)?),
                None => None,
            },
            Some(Kind::String) | None => text.and(value).cloned(),
        };
        content.extend(answer.map(|value| (self.name.clone(), value)));
        Some(())
    }

    fn number(&self, kind: Kind, text: &str) -> Option<Value> {
        let number = match text.parse::<i64>() {
            Ok(n) => Value::from(n),
            Err(_) if kind == Kind::Number => {
                Value::from(text.parse::<f64>().ok().filter(|n| n.is_finite())?)
            }
            Err(_) => return None,
        };
        let n = number.as_f64()?;
        let Property {
            minimum, maximum, ..
        } = &self.property;
        let is_in_range =
            minimum.is_none_or(|minimum| n >= minimum) && maximum.is_none_or(|max| n <= max);
        is_in_range.then_some(number)
    }
}

/// The View and the fields of a request. `None` when a form cannot show it.
fn request(server: &str, params: &Value) -> Option<(Value, Vec<Field>)> {
    let params: Elicitation = foreign::view(params);
    let Schema {
        properties,
        required,
    } = params.requested_schema;
    let properties = properties.unwrap_or_default();
    if properties.len() > 32 {
        return None;
    }
    let fields = properties
        .into_iter()
        .map(|(name, spec)| Field::read(name, &spec, &required))
        .collect::<Option<Vec<_>>>()?;
    let nodes = fields.iter().map(Field::node).collect::<Option<Vec<_>>>()?;
    let message = params.message.as_deref();
    let title = format!("MCP server {server} asks for input");
    let (submit_label, cancel_label) = ("Send", "Decline");
    let body = if nodes.is_empty() {
        let text = message.unwrap_or("Continue?").to_owned();
        json!(Asked {
            title,
            submit_label,
            cancel_label,
            nodes: vec![Paragraph::new("question", text)],
            description: None,
        })
    } else {
        json!(Asked {
            title,
            submit_label,
            cancel_label,
            nodes,
            description: message,
        })
    };
    Some((body, fields))
}

/// The View that asks the person for the input or the permission.
#[derive(Serialize)]
pub(super) struct Asked<'a, Node> {
    pub title: String,
    pub submit_label: &'static str,
    pub cancel_label: &'static str,
    pub nodes: Vec<Node>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub description: Option<&'a str>,
}

/// A text of the View.
#[derive(Serialize)]
pub(super) struct Paragraph {
    id: String,
    #[serde(rename = "type")]
    kind: &'static str,
    text: String,
}

impl Paragraph {
    pub(super) fn new(id: impl Into<String>, text: String) -> Self {
        Self {
            id: id.into(),
            kind: "paragraph",
            text,
        }
    }
}

fn content(fields: &[Field], values: &Map<String, Value>) -> Option<Map<String, Value>> {
    let mut content = Map::new();
    for field in fields {
        field.answer(values.get(&field.name), &mut content)?;
    }
    Some(content)
}

/// The MCP roots of a session: the session root, then each filesystem root
/// that a search covers. Each is a `file` URI with the name of its directory.
pub(in crate::host) fn session_roots(
    root_dir: Option<&Path>,
    policy: &vis_policy::Policy,
) -> Vec<Root> {
    let searched = policy
        .read_write
        .iter()
        .chain(&policy.read_only)
        .filter(|path| !policy.no_search.contains(path));
    let mut paths: Vec<&Path> = Vec::new();
    for path in root_dir.into_iter().chain(searched.map(|p| p.as_path())) {
        if !paths.contains(&path) {
            paths.push(path);
        }
    }
    paths
        .into_iter()
        .map(|path| {
            let name = path
                .file_name()
                .map(|name| name.to_string_lossy().into_owned())
                .unwrap_or_default();
            Root {
                uri: file_uri(path),
                name,
            }
        })
        .collect()
}

/// A `file` URI without a trailing slash, with each byte outside the path
/// characters of RFC 2396 percent-encoded.
fn file_uri(path: &Path) -> String {
    let text = path.to_string_lossy().replace('\\', "/");
    let mut uri = String::from("file://");
    if !text.starts_with('/') {
        uri.push('/');
    }
    for byte in text.bytes() {
        if byte.is_ascii_alphanumeric() || b"-_.!~*'()/:@&=+$,;".contains(&byte) {
            uri.push(char::from(byte));
        } else {
            let _ = write!(uri, "%{byte:02X}");
        }
    }
    while uri.len() > "file:///".len() && uri.ends_with('/') {
        uri.pop();
    }
    uri
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::path::PathBuf;

    #[test]
    fn session_roots_list_the_session_root_then_each_searched_root_once() {
        let policy = vis_policy::Policy {
            read_write: vec![PathBuf::from("/work/app"), PathBuf::from("/data/hidden")],
            read_only: vec![
                PathBuf::from("/books/my notes"),
                PathBuf::from("/data/hidden"),
            ],
            no_search: vec![PathBuf::from("/data/hidden")],
            ..vis_policy::Policy::default()
        };
        let roots = |root| json!(session_roots(Some(Path::new(root)), &policy));
        assert_eq!(
            roots("/work/app"),
            json!([
                {"uri":"file:///work/app","name":"app"},
                {"uri":"file:///books/my%20notes","name":"my notes"},
            ])
        );
        assert_eq!(
            roots("/books/my notes")[1],
            json!({"uri":"file:///work/app","name":"app"})
        );
        assert_eq!(file_uri(Path::new("/")), "file:///");
        assert_eq!(
            file_uri(Path::new("/z/\u{e9}t\u{e9}/")),
            "file:///z/%C3%A9t%C3%A9"
        );
    }

    #[test]
    fn a_form_shows_each_kind_of_input_and_sends_typed_values() {
        let params = json!({"message":" Fill in ","requestedSchema":{"required":["name","size"],"properties":{
            "name":{"type":"string","title":"Name","description":"Full name","minLength":2,"maxLength":0,"format":"email","default":"a@b.c"},
            "size":{"type":"integer","minimum":1,"maximum":9,"default":3},
            "rate":{"type":"number"},
            "ok":{"type":"boolean","default":true},
            "color":{"type":"string","oneOf":[{"const":"r","title":"Red"},{"const":"g"}],"default":"g"},
            "tags":{"type":"array","items":{"enum":["x","y"],"enumNames":["Ex"]},"default":["y","z"]}
        }}});
        let (body, fields) = request("docs", &params).unwrap();
        assert_eq!(
            body,
            json!({"title":"MCP server docs asks for input","submit_label":"Send","cancel_label":"Decline","description":"Fill in","nodes":[
                {"id":"name","type":"plaintext","label":"Name","is_required":true,"description":"Full name","min_length":2,"placeholder":"name@example.com","default":"a@b.c"},
                {"id":"size","type":"plaintext","label":"size","is_required":true,"default":"3"},
                {"id":"rate","type":"plaintext","label":"rate","is_required":false},
                {"id":"ok","type":"checkbox","label":"ok","is_required":false,"default":true},
                {"id":"color","type":"select","label":"color","is_required":false,"default":"g","options":[{"value":"r","label":"Red"},{"value":"g","label":"g"}]},
                {"id":"tags","type":"select","label":"tags","is_required":false,"is_multiple":true,"default":["y"],"options":[{"value":"x","label":"Ex"},{"value":"y","label":"y"}]}
            ]})
        );
        let send = |values: Value| content(&fields, values.as_object().unwrap()).map(Value::from);
        assert_eq!(
            send(json!({"name":"Ann","size":" 4 ","rate":"1.5","color":"r","tags":["x"]})),
            Some(json!({"name":"Ann","size":4,"rate":1.5,"ok":false,"color":"r","tags":["x"]}))
        );
        assert_eq!(send(json!({})), Some(json!({"ok":false,"tags":[]})));
        assert_eq!(send(json!({"size":"10"})), None, "above the maximum");
        assert_eq!(send(json!({"size":"1.5"})), None, "not an integer");
    }

    #[test]
    fn a_form_without_inputs_asks_a_question_and_an_unknown_input_is_refused() {
        let (body, fields) = request("docs", &json!({"message":"  "})).unwrap();
        assert!(fields.is_empty());
        assert_eq!(
            body["nodes"],
            json!([{"id":"question","type":"paragraph","text":"Continue?"}])
        );
        let nested = json!({"requestedSchema":{"properties":{"a":{"type":"object"}}}});
        assert!(request("docs", &nested).is_none());
    }
}
