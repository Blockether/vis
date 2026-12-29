//! The services of the files that a session attached.

use super::{Error, Service, arguments::into_text};
use crate::base64::base64_decode;
use crate::open::Object;
use crate::{
    foreign,
    runtime::FileErrorKind,
    steps::IterationAttachmentStorage,
    turns::{AttachmentAudience, TurnAttachmentSource},
};
use serde::{Deserialize, Serialize};
use serde_json::Value;

/// Attach a file or bytes to the reply.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Attach {
    pub source: Source,
    /// Without one, a file keeps its own name.
    pub filename: Option<String>,
    pub kind: Option<String>,
    pub media_type: Option<String>,
    /// What the media type is likely to be. The bytes win over it.
    pub media_type_hint: Option<String>,
    pub label: Option<String>,
    pub audience: AttachmentAudience,
}

/// What to attach.
#[derive(Clone, Eq, PartialEq)]
pub enum Source {
    Path(String),
    Bytes(Vec<u8>),
}

impl std::fmt::Debug for Source {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Path(path) => out.debug_tuple("Path").field(path).finish(),
            Self::Bytes(bytes) => out.debug_tuple("Bytes").field(&bytes.len()).finish(),
        }
    }
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct AttachArguments {
    source: Option<Value>,
    options: Option<Value>,
    /// The options beside the map, each by its name.
    #[serde(flatten)]
    named: Object,
}

/// The options by their own names.
const KEYS: [&str; 6] = [
    "source",
    "filename",
    "kind",
    "media_type",
    "label",
    "audience",
];

/// The options of a call. A null counts as absent.
#[derive(Default)]
struct Options {
    source: Option<Value>,
    filename: Option<Value>,
    kind: Option<Value>,
    media_type: Option<Value>,
    label: Option<Value>,
    audience: Option<Value>,
    media_type_hint: Option<Value>,
}

fn wrong(message: impl Into<String>) -> Error {
    Error::file(FileErrorKind::TypeError, message)
}

fn twice(name: &str, spelled: &str) -> Error {
    let keys = if spelled == name {
        String::new()
    } else {
        format!(", as '{spelled}' and as '{name}'")
    };
    wrong(format!("attach: {name} named twice{keys} - pass one."))
}

impl Options {
    /// The option that a key means, by its own name.
    fn meant(&mut self, key: &str) -> Option<(&'static str, &mut Option<Value>)> {
        Some(match key {
            "source" | "path" | "file" | "src" => ("source", &mut self.source),
            "filename" | "name" | "file_name" | "fname" => ("filename", &mut self.filename),
            "kind" | "type" => ("kind", &mut self.kind),
            "media_type" | "mime" | "mime_type" | "content_type" => {
                ("media_type", &mut self.media_type)
            }
            "label" | "title" | "caption" | "description" | "alt" => ("label", &mut self.label),
            "audience" => ("audience", &mut self.audience),
            "media_type_hint" => ("media_type_hint", &mut self.media_type_hint),
            _ => return None,
        })
    }

    /// Put each option under its own name. `source` is what the call gives beside them.
    fn read(
        source: Option<Value>,
        options: impl IntoIterator<Item = (String, Value)>,
    ) -> Result<Self, Error> {
        let mut read = Self {
            source,
            ..Self::default()
        };
        // An option by its own name goes first, so a doubled one names its other spelling.
        let options = options.into_iter();
        let (own, others): (Vec<_>, Vec<_>) = options
            .map(|(key, value)| (key.replace('-', "_"), value))
            .partition(|(key, _)| KEYS.contains(&key.as_str()));
        for (spelled, value) in own.into_iter().chain(others) {
            let (name, slot) = read.meant(&spelled).ok_or_else(|| {
                let keys = KEYS.join(", ");
                wrong(format!("attach: no keyword '{spelled}'. Keywords: {keys}."))
            })?;
            if value.is_null() {
                continue;
            }
            if slot.is_some() {
                return Err(twice(name, &spelled));
            }
            *slot = Some(value);
        }
        Ok(read)
    }
}

/// A text that says something.
fn word(name: &str, value: Option<Value>) -> Result<Option<String>, Error> {
    let word = value.map(|value| {
        into_text(value).ok_or_else(|| wrong(format!("attach: {name} must be a string.")))
    });
    Ok(word.transpose()?.filter(|word| !word.trim().is_empty()))
}

fn audience(value: Option<Value>) -> Result<AttachmentAudience, Error> {
    let Some(value) = value else {
        return Ok(AttachmentAudience::Both);
    };
    let word = value.as_str().unwrap_or_default().trim().to_lowercase();
    AttachmentAudience::from_wire(&word).ok_or_else(|| {
        Error::file(
            FileErrorKind::ValueError,
            format!("attach: audience must be 'both', 'user' or 'model', got {value}"),
        )
    })
}

/// Bytes, or a path, that has a name of its own.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Held {
    path: Option<String>,
    base64: Option<String>,
    filename: Option<String>,
    app: Option<serde::de::IgnoredAny>,
}

impl Source {
    /// The source, and the name of bytes.
    fn read(source: Option<Value>) -> Result<(Self, Option<String>), Error> {
        let no_payload = || wrong("attach: give a file path or bytes.");
        let held = match source {
            None => return Err(source_required()),
            Some(Value::String(path)) => Held {
                path: Some(path),
                ..Held::default()
            },
            Some(Value::Object(held)) => Held::deserialize(held).map_err(|_| no_payload())?,
            Some(Value::Null | Value::Bool(_) | Value::Number(_) | Value::Array(_)) => {
                return Err(no_payload());
            }
        };
        match held {
            Held { app: Some(_), .. } => Err(Error::tool("Use the app tool to open a view.")),
            Held {
                path: Some(path), ..
            } if path.trim().is_empty() => Err(Error::file(
                FileErrorKind::ValueError,
                "attach: missing path.",
            )),
            Held {
                path: Some(path), ..
            } => Ok((Self::Path(path), None)),
            Held {
                base64: Some(data),
                filename,
                ..
            } => {
                let data = base64_decode(&data).ok_or_else(|| {
                    Error::file(FileErrorKind::ValueError, "attach: invalid base64.")
                })?;
                Ok((Self::Bytes(data), filename))
            }
            Held { .. } => Err(source_required()),
        }
    }
}

fn source_required() -> Error {
    wrong(
        "attach: source is required - a confined path, bytes, an image or a figure object (path=/file= reach it too).",
    )
}

impl Attach {
    /// A source without options.
    pub const fn of(source: Source) -> Self {
        Self {
            source,
            filename: None,
            kind: None,
            media_type: None,
            media_type_hint: None,
            label: None,
            audience: AttachmentAudience::Both,
        }
    }

    pub(super) fn read(arguments: Object) -> Result<Self, Error> {
        let AttachArguments {
            source,
            options,
            named,
        } = foreign::view(arguments);
        let options = match options {
            None => Object::new(),
            Some(Value::Object(options)) => options,
            Some(
                Value::Null
                | Value::Bool(_)
                | Value::Number(_)
                | Value::String(_)
                | Value::Array(_),
            ) => {
                return Err(wrong("attach: options must be a map."));
            }
        };
        let options = Options::read(source, options.into_iter().chain(named))?;
        let media_type_hint = word("media_type_hint", options.media_type_hint)?;
        let filename = word("filename", options.filename)?;
        let kind = word("kind", options.kind)?;
        let media_type = word("media_type", options.media_type)?;
        let label = word("label", options.label)?;
        let audience = audience(options.audience)?;
        let (source, own) = Source::read(options.source)?;
        Ok(Self {
            source,
            filename: filename.or_else(|| own.filter(|name| !name.trim().is_empty())),
            kind,
            media_type,
            media_type_hint,
            label,
            audience,
        })
    }

    /// The page of `visualize`. It goes the way of each other file, so storage, versions and
    /// access stay one.
    pub(super) fn page(arguments: Object) -> Result<Self, Error> {
        #[derive(Default, Deserialize)]
        #[serde(default)]
        struct Page {
            #[serde(deserialize_with = "foreign::filled")]
            html: Option<String>,
            name: Option<Value>,
        }
        let Page { html, name } = foreign::view(arguments);
        let html = html.ok_or_else(|| wrong("visualize: give the HTML as a nonempty string."))?;
        let is_word = |name: &String| {
            (1..=80).contains(&name.len())
                && name
                    .chars()
                    .all(|c| c.is_alphanumeric() || matches!(c, '-' | '_'))
        };
        let name = name.map_or_else(|| Some("preview".into()), into_text);
        let name = name.filter(is_word).ok_or_else(|| {
            Error::file(
                FileErrorKind::ValueError,
                "visualize: a name has letters, digits, - and _ only, at most 80 bytes.",
            )
        })?;
        Ok(Self {
            filename: Some(format!("{name}.visualize.html")),
            kind: Some("doc".into()),
            media_type: Some("text/html".into()),
            audience: AttachmentAudience::User,
            ..Self::of(Source::Bytes(html.into_bytes()))
        })
    }
}

/// The name that `list_attachments` looks for.
pub fn filename(arguments: Object) -> Option<String> {
    #[derive(Default, Deserialize)]
    #[serde(default)]
    struct Arguments {
        filename: Option<Value>,
    }
    let Arguments { filename } = foreign::view(arguments);
    filename.and_then(into_text)
}

/// The file that a call names.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Target {
    /// An id or a filename.
    pub name: String,
    /// One version of the files with this name. A negative one counts from the last.
    pub version: Option<i64>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct TargetArguments {
    target: Value,
    version: Value,
}

/// A row that a listing gave, as a target.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Row {
    #[serde(deserialize_with = "foreign::trimmed")]
    id: Option<String>,
    filename: Option<Value>,
    /// The cursor of the next part of a long file.
    #[serde(
        rename = "__vis_attachment_next__",
        deserialize_with = "foreign::given"
    )]
    next: Option<Value>,
}

/// A whole number, also as another JSON type that means one.
fn version(name: &str, value: &Value) -> Result<Option<i64>, Error> {
    let version = match value {
        Value::Null => return Ok(None),
        Value::Bool(flag) => Some(i64::from(*flag)),
        Value::Number(number) => number.as_i64().or_else(|| {
            let whole = number.as_f64().filter(|n| n.fract() == 0.0);
            whole.and_then(|n| format!("{n:.0}").parse().ok())
        }),
        Value::String(text) => {
            let text = text.trim();
            let digits = text.strip_prefix(['+', '-']).unwrap_or(text);
            let is_group =
                |group: &str| !group.is_empty() && group.bytes().all(|byte| byte.is_ascii_digit());
            digits
                .split('_')
                .all(is_group)
                .then(|| text.replace('_', "").parse().ok())
                .flatten()
        }
        Value::Array(_) | Value::Object(_) => None,
    };
    version.map(Some).ok_or_else(|| {
        let kind = if value.is_number() || value.is_string() {
            FileErrorKind::ValueError
        } else {
            FileErrorKind::TypeError
        };
        Error::file(
            kind,
            format!("{name}: version must be an integer, got {value}"),
        )
    })
}

impl Target {
    /// The newest version of one file.
    pub fn newest(name: impl Into<String>) -> Self {
        Self {
            name: name.into(),
            version: None,
        }
    }

    /// # Errors
    /// The version is not a whole number.
    pub fn read(service: Service, arguments: Object) -> Result<Self, Error> {
        let TargetArguments { target, version } = foreign::view(arguments);
        let name = if let Value::String(name) = target {
            Some(name)
        } else {
            let row: Row = foreign::view(target);
            row.id.or_else(|| row.filename.and_then(into_text))
        };
        Ok(Self {
            name: name.unwrap_or_default(),
            version: self::version(service.name(), &version)?,
        })
    }
}

/// What `read_attachment` asks for.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum Reading {
    File(Target),
    /// The next part of a file that does not fit in one answer.
    Next(u64),
}

impl Reading {
    /// # Errors
    /// The version is not a whole number, or the cursor is not one that a part had.
    pub fn read(arguments: Object) -> Result<Self, Error> {
        #[derive(Default, Deserialize)]
        #[serde(default)]
        struct Cursor {
            #[serde(deserialize_with = "foreign::object")]
            target: Row,
        }
        let is_row = |(key, value): (&String, &Value)| key == "target" && value.is_object();
        if arguments.iter().any(is_row) {
            let Cursor { target } = foreign::view(&arguments);
            if let Some(next) = target.next {
                let next = next.as_u64().map(Self::Next);
                return next.ok_or_else(|| Error::tool("read_attachment: invalid cursor."));
            }
        }
        Target::read(Service::ReadAttachment, arguments).map(Self::File)
    }
}

/// A part of the base64 text of a file, with the cursor of the next part.
#[derive(Clone, Copy, Debug, Serialize)]
pub struct Part<'a> {
    pub data: &'a str,
    #[serde(rename = "__vis_attachment_next__")]
    pub next: u64,
}

/// What a guest reads about each file of the session.
#[derive(Clone, Debug, Serialize)]
pub struct FileRow {
    pub id: String,
    pub source: TurnAttachmentSource,
    pub filename: Option<String>,
    pub version: i64,
    pub media_type: String,
    pub kind: String,
    pub size: i64,
    pub position: i64,
    pub turn_id: String,
}

/// A file of a stored turn or step.
#[derive(Clone, Debug, Serialize)]
pub struct StoredFile {
    #[serde(flatten)]
    pub file: FileRow,
    pub is_pending: bool,
    pub audience: AttachmentAudience,
    #[serde(flatten)]
    pub call: Option<MadeBy>,
    #[serde(flatten)]
    pub reference: Option<Reference>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub view_id: Option<String>,
}

/// The call that made the file.
#[derive(Clone, Debug, Serialize)]
pub struct MadeBy {
    pub iteration_id: String,
    pub tool_call_id: Option<String>,
}

/// A file that the running step added.
#[derive(Clone, Debug, Serialize)]
pub struct PendingFile {
    #[serde(flatten)]
    pub file: FileRow,
    pub tool_call_id: String,
    pub is_pending: bool,
    pub audience: AttachmentAudience,
    #[serde(flatten)]
    pub reference: Option<Reference>,
}

/// The file stays where it is on the gateway machine.
#[derive(Clone, Debug, Serialize)]
pub struct Reference {
    pub storage: IterationAttachmentStorage,
    pub path: String,
}

impl Reference {
    pub const fn to(path: String) -> Self {
        Self {
            storage: IterationAttachmentStorage::Reference,
            path,
        }
    }
}

/// One file of the session, as a guest reads it.
#[derive(Clone, Debug, Serialize)]
#[serde(untagged)]
pub enum SessionFile {
    Stored(StoredFile),
    Pending(PendingFile),
}

impl SessionFile {
    pub const fn file(&self) -> &FileRow {
        match self {
            Self::Stored(row) => &row.file,
            Self::Pending(row) => &row.file,
        }
    }

    pub const fn reference(&self) -> Option<&Reference> {
        match self {
            Self::Stored(row) => row.reference.as_ref(),
            Self::Pending(row) => row.reference.as_ref(),
        }
    }

    pub fn is_named(&self, name: &str) -> bool {
        self.file().filename.as_deref() == Some(name)
    }
}

/// The picture that `show_attachment` puts before the model: its id, filename, media type
/// and size. A runtime reads it as a list.
#[derive(Clone, Debug, Serialize)]
pub struct ShownFile(pub String, pub Option<String>, pub String, pub i64);

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn object(value: Value) -> Object {
        let Value::Object(fields) = value else {
            panic!("arguments have names");
        };
        fields
    }

    fn attach(source: Value, options: Value) -> Result<Attach, Error> {
        Attach::read(object(json!({"source":source,"options":options})))
    }

    #[test]
    fn a_source_is_a_path_or_bytes_with_a_name() {
        let path = attach(json!("a.png"), json!(null)).unwrap();
        assert_eq!(path, Attach::of(Source::Path("a.png".into())));
        let bytes = json!({"base64":"eA==","filename":"a","ignored":1});
        let named = attach(bytes.clone(), json!({})).unwrap();
        assert_eq!(named.source, Source::Bytes(b"x".to_vec()));
        assert_eq!(named.filename.as_deref(), Some("a"));
        let renamed = attach(bytes, json!({"name":"b"})).unwrap();
        assert_eq!(renamed.filename.as_deref(), Some("b"));
        let by_option = Attach::read(object(json!({"options":{"file":"a.png"}}))).unwrap();
        assert_eq!(by_option.source, Source::Path("a.png".into()));
    }

    #[test]
    fn an_option_goes_by_its_name_or_in_the_map() {
        let declared = crate::services::bindings(true).find(|row| row.tool == "attach");
        let parameters = declared.unwrap().parameters;
        let call = |positional: Vec<Value>, named: Value| {
            let named = object(named);
            let arguments = crate::services::Arguments { positional, named };
            Attach::read(arguments.bind(&parameters).unwrap())
        };
        let options = json!({
            "filename":"b.md","kind":"doc","media_type":"text/markdown","label":"B","audience":"user"
        });
        let by_name = call(vec![json!("a.md")], options.clone()).unwrap();
        let by_map = call(vec![json!("a.md"), options], json!({})).unwrap();
        assert_eq!(by_name, by_map);
        assert_eq!(by_name.filename.as_deref(), Some("b.md"));
        assert_eq!(by_name.audience, AttachmentAudience::User);
        let both = call(
            vec![json!("a.md"), json!({"name":"b"})],
            json!({"filename":"c"}),
        );
        assert_eq!(
            both.unwrap_err().message,
            "attach: filename named twice, as 'name' and as 'filename' - pass one."
        );
        let same = call(
            vec![json!("a.md"), json!({"label":"b"})],
            json!({"label":"c"}),
        );
        assert_eq!(
            same.unwrap_err().message,
            "attach: label named twice - pass one."
        );
    }

    #[test]
    fn an_option_has_more_than_one_name_and_one_value() {
        let named = attach(
            json!("a"),
            json!({"title":"T","mime-type":"text/csv","type":"doc","audience":" User ","label":null}),
        )
        .unwrap();
        assert_eq!(named.label.as_deref(), Some("T"));
        assert_eq!(named.media_type.as_deref(), Some("text/csv"));
        assert_eq!(named.kind.as_deref(), Some("doc"));
        assert_eq!(named.audience, AttachmentAudience::User);
        for (options, message) in [
            (
                json!({"title":"a","label":"b"}),
                "attach: label named twice, as 'title' and as 'label' - pass one.",
            ),
            (
                json!({"path":"b"}),
                "attach: source named twice, as 'path' and as 'source' - pass one.",
            ),
            (
                json!({"nope":1}),
                "attach: no keyword 'nope'. Keywords: source, filename, kind, media_type, label, audience.",
            ),
            (json!({"label":1}), "attach: label must be a string."),
            (
                json!({"media_type_hint":1}),
                "attach: media_type_hint must be a string.",
            ),
            (json!([]), "attach: options must be a map."),
            (
                json!({"audience":"all"}),
                "attach: audience must be 'both', 'user' or 'model', got \"all\"",
            ),
        ] {
            assert_eq!(attach(json!("a"), options).unwrap_err().message, message);
        }
    }

    #[test]
    fn a_source_that_is_none_says_what_to_give() {
        for (source, message) in [
            (json!(null), "attach: source is required"),
            (json!({}), "attach: source is required"),
            (json!(5), "attach: give a file path or bytes."),
            (json!({"base64":1}), "attach: give a file path or bytes."),
            (json!({"base64":"?"}), "attach: invalid base64."),
            (json!(" "), "attach: missing path."),
            (
                json!({"app":{"op":"open"}}),
                "Use the app tool to open a view.",
            ),
        ] {
            let error = attach(source.clone(), json!({})).unwrap_err();
            assert!(error.message.starts_with(message), "{source}: {error}");
        }
    }

    #[test]
    fn a_page_is_an_html_file_for_the_user() {
        let page = |arguments| Attach::page(object(arguments));
        let demo = page(json!({"html":"<p>ż</p>","name":"demo"})).unwrap();
        assert_eq!(demo.source, Source::Bytes("<p>ż</p>".into()));
        assert_eq!(demo.filename.as_deref(), Some("demo.visualize.html"));
        assert_eq!(demo.media_type.as_deref(), Some("text/html"));
        assert_eq!(demo.audience, AttachmentAudience::User);
        let plain = page(json!({"html":"x"})).unwrap();
        assert_eq!(plain.filename.as_deref(), Some("preview.visualize.html"));
        for wrong in [
            json!({"html":" "}),
            json!({"html":"x","name":"../out"}),
            json!({"html":"x","name":""}),
            json!({"html":"x","name":1}),
        ] {
            assert!(page(wrong.clone()).is_err(), "{wrong}");
        }
    }

    #[test]
    fn a_target_is_a_name_or_a_row_and_its_version_a_whole_number() {
        let read = |arguments| Target::read(Service::GetAttachment, object(arguments));
        let target = |name: &str, version| Target {
            name: name.into(),
            version,
        };
        for (arguments, expected) in [
            (json!({"target":"a","version":-1}), target("a", Some(-1))),
            (
                json!({"target":{"id":"i","filename":"f"}}),
                target("i", None),
            ),
            (
                json!({"target":{"filename":"f"},"version":"1_0"}),
                target("f", Some(10)),
            ),
            (json!({"target":"a","version":2.0}), target("a", Some(2))),
            (json!({"target":5}), target("", None)),
        ] {
            assert_eq!(read(arguments), Ok(expected));
        }
        for (version, kind) in [
            (json!("x"), FileErrorKind::ValueError),
            (json!(1.5), FileErrorKind::ValueError),
            (json!([]), FileErrorKind::TypeError),
        ] {
            let error = read(json!({"target":"a","version":version})).unwrap_err();
            assert_eq!(error.kind, Some(kind));
            assert!(error.message.starts_with("get_attachment: version must be"));
        }
    }

    #[test]
    fn a_reading_goes_on_from_the_cursor_of_a_part() {
        let read = |arguments| Reading::read(object(arguments));
        let next = json!({"target":{"__vis_attachment_next__":7}});
        assert_eq!(read(next), Ok(Reading::Next(7)));
        assert!(read(json!({"target":{"__vis_attachment_next__":"7"}})).is_err());
        let file = read(json!({"target":{"id":"i"}}));
        assert_eq!(file, Ok(Reading::File(Target::newest("i"))));
    }
}
