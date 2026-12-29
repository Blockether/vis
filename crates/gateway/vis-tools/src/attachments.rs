use crate::{Access, Caller, Error, PathGrant, Replay, Window, python_text};
use base64::{Engine as _, engine::general_purpose::STANDARD};
use serde::{Deserialize, Serialize};
use serde_json::{Map, Value, json};
use vis_contract::{
    foreign,
    runtime::{BytesEnvelope, FileErrorEnvelope, FileErrorKind, PrintEnvelope},
    steps::IterationAttachmentStorage,
    turns::{AttachmentAudience, TurnAttachmentSource},
};

pub const ATTACHMENT_LIMIT: usize = 32 * 1024 * 1024;
const KEYS: [&str; 6] = [
    "source",
    "filename",
    "kind",
    "media_type",
    "label",
    "audience",
];

#[derive(Clone, Debug)]
pub enum AttachmentData {
    Bytes(Vec<u8>),
    Reference { path: String, size: u64 },
}

#[derive(Clone, Debug)]
pub struct AttachmentDraft {
    pub filename: String,
    pub kind: String,
    pub media_type: String,
    pub label: Option<String>,
    pub audience: String,
    pub data: AttachmentData,
}

#[derive(Clone, Debug)]
pub struct MediaInfo {
    pub media_type: String,
    pub viewer_document: bool,
    pub human_only: bool,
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
    pub audience: String,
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
    pub audience: String,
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

    const fn reference(&self) -> Option<&Reference> {
        match self {
            Self::Stored(row) => row.reference.as_ref(),
            Self::Pending(row) => row.reference.as_ref(),
        }
    }

    fn is_named(&self, name: &str) -> bool {
        self.file().filename.as_deref() == Some(name)
    }
}

/// The host joins the active block's pending sink, the session store and the
/// media renderer here. All three are looked up using the admitted caller.
pub trait Attachments {
    fn classify(&self, filename: &str, data: &[u8], explicit: Option<&str>) -> MediaInfo;
    fn classify_with_hint(
        &self,
        filename: &str,
        data: &[u8],
        explicit: Option<&str>,
        hint: Option<&str>,
    ) -> MediaInfo {
        self.classify(filename, data, explicit.or(hint))
    }
    /// Assign id and next version atomically across stored and pending rows.
    /// Return the new file, and optional print text.
    fn record(
        &self,
        caller: &Caller,
        draft: AttachmentDraft,
    ) -> Result<(SessionFile, Option<String>), Error>;
    fn rows(&self, caller: &Caller, outside: bool) -> Result<Vec<SessionFile>, Error>;
    fn bytes(&self, caller: &Caller, id: &str) -> Result<Option<Vec<u8>>, Error>;
    fn reinspect(&self, caller: &Caller, id: &str) -> Result<bool, Error>;
    fn app(&self, _caller: &Caller, _request: &Value) -> Result<Value, Error> {
        Err(Error::tool("Apps are not available on this host."))
    }
}

/// The keywords of a call under their own names. A null counts as absent.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Keywords {
    source: Option<Value>,
    filename: Option<Value>,
    kind: Option<Value>,
    media_type: Option<Value>,
    label: Option<Value>,
    audience: Option<Value>,
}

impl Keywords {
    /// The keyword that another spelling means.
    fn meant(&mut self, spelled: &str) -> Option<(&'static str, &mut Option<Value>)> {
        match spelled {
            "name" | "file_name" | "fname" => Some(("filename", &mut self.filename)),
            "path" | "file" | "src" => Some(("source", &mut self.source)),
            "title" | "caption" | "description" | "alt" => Some(("label", &mut self.label)),
            "mime" | "mime_type" | "content_type" => Some(("media_type", &mut self.media_type)),
            "type" => Some(("kind", &mut self.kind)),
            _ => None,
        }
    }
}

/// The checked keywords of `attach`.
#[derive(Default)]
struct Options {
    source: Option<Value>,
    filename: Option<String>,
    kind: Option<String>,
    media_type: Option<String>,
    label: Option<String>,
    audience: Option<AttachmentAudience>,
}

/// Put each keyword under its own name. `given` tells that the call has a source already.
fn resolve(raw: Map<String, Value>, given: bool) -> Result<Keywords, Error> {
    let (known, others): (Map<_, _>, Map<_, _>) = raw
        .into_iter()
        .map(|(key, value)| (key.replace('-', "_"), value))
        .partition(|(key, _)| KEYS.contains(&key.as_str()));
    let mut keywords: Keywords = foreign::view(known);
    if given && keywords.source.is_some() {
        return Err(Error::file(
            FileErrorKind::TypeError,
            "attach: source named twice - pass one.",
        ));
    }
    for (spelled, value) in others {
        let (key, slot) = keywords.meant(&spelled).ok_or_else(|| {
            Error::file(
                FileErrorKind::TypeError,
                format!(
                    "attach: no keyword '{spelled}'. Keywords: {}.",
                    KEYS.join(", ")
                ),
            )
        })?;
        if key == "source" && given || slot.is_some() {
            return Err(Error::file(
                FileErrorKind::TypeError,
                format!("attach: {key} named twice, as '{spelled}' and as '{key}' - pass one."),
            ));
        }
        *slot = Some(value).filter(|value| !value.is_null());
    }
    Ok(keywords)
}

fn word(key: &str, value: Option<Value>) -> Result<Option<String>, Error> {
    match value {
        None => Ok(None),
        Some(Value::String(text)) => Ok(Some(text)),
        Some(_) => Err(Error::file(
            FileErrorKind::TypeError,
            format!("attach: {key} must be a string."),
        )),
    }
}

fn audience(value: &Value) -> Result<AttachmentAudience, Error> {
    let word = value.as_str().unwrap_or_default().trim().to_lowercase();
    AttachmentAudience::from_wire(&word).ok_or_else(|| {
        Error::file(
            FileErrorKind::ValueError,
            format!("attach: audience must be 'both', 'user' or 'model', got {value}"),
        )
    })
}

impl Options {
    fn read(raw: Map<String, Value>, given: bool) -> Result<Self, Error> {
        let keywords = resolve(raw, given)?;
        Ok(Self {
            filename: word("filename", keywords.filename)?,
            kind: word("kind", keywords.kind)?,
            media_type: word("media_type", keywords.media_type)?,
            label: word("label", keywords.label)?,
            audience: keywords.audience.as_ref().map(audience).transpose()?,
            source: keywords.source,
        })
    }

    /// Whether the call names something that only a file has.
    fn is_for_file(&self) -> bool {
        [&self.filename, &self.kind, &self.media_type, &self.label]
            .iter()
            .any(|word| word.is_some())
            || self
                .audience
                .is_some_and(|audience| audience != AttachmentAudience::Both)
    }
}

/// Bytes in the JSON of a guest runtime.
#[derive(Deserialize)]
struct Held {
    __vis_bytes__: Option<String>,
}

/// What to attach: a path, or bytes. The filename is a fallback.
#[derive(Default, Deserialize)]
struct Source {
    path: Option<String>,
    __vis_bytes__: Option<String>,
    base64: Option<String>,
    data: Option<Held>,
    filename: Option<String>,
}

impl Source {
    fn read(raw: Value) -> Result<Self, Error> {
        let path = |path| Self {
            path: Some(path),
            ..Self::default()
        };
        match raw {
            Value::String(text) => Some(path(text)),
            Value::Object(_) => serde_json::from_value(raw).ok(),
            Value::Null | Value::Bool(_) | Value::Number(_) | Value::Array(_) => None,
        }
        .ok_or_else(no_payload)
    }
}

fn no_payload() -> Error {
    Error::file(
        FileErrorKind::TypeError,
        "attach: give a file path or bytes.",
    )
}

fn text(value: Option<&String>) -> Option<&str> {
    value
        .map(String::as_str)
        .filter(|text| !text.trim().is_empty())
}

fn attach_file_error(path: &str, error: Error) -> Error {
    match error.kind {
        Some(FileErrorKind::FileNotFoundError) => Error::file(
            FileErrorKind::FileNotFoundError,
            format!("attach: no such file: {path}"),
        ),
        Some(FileErrorKind::IsADirectoryError) => Error::file(
            FileErrorKind::IsADirectoryError,
            format!("attach: {path} is a directory - attach one file"),
        ),
        _ => error,
    }
}

fn parse_base64(data: &str) -> Result<Vec<u8>, Error> {
    STANDARD
        .decode(data)
        .map_err(|_| Error::file(FileErrorKind::ValueError, "attach: invalid base64."))
}

fn table_media(media: &str) -> bool {
    matches!(
        media
            .split(';')
            .next()
            .unwrap_or_default()
            .trim()
            .to_ascii_lowercase()
            .as_str(),
        "text/csv"
            | "application/csv"
            | "text/x-csv"
            | "application/x-csv"
            | "text/comma-separated-values"
            | "text/tab-separated-values"
            | "text/tsv"
            | "text/x-tsv"
    )
}

/// The payload, its own name, and the path and size of a file that is too large to keep.
struct Payload {
    data: Vec<u8>,
    name: Option<String>,
    reference: Option<(String, u64)>,
}

fn payload(tools: &crate::Tools<'_>, caller: &Caller, source: Source) -> Result<Payload, Error> {
    let Some(path) = source.path else {
        let held = source.data.and_then(|data| data.__vis_bytes__);
        let bytes = source.__vis_bytes__.or(source.base64).or(held);
        return Ok(Payload {
            data: parse_base64(&bytes.ok_or_else(no_payload)?)?,
            name: source.filename,
            reference: None,
        });
    };
    if path.trim().is_empty() {
        return Err(Error::file(
            FileErrorKind::ValueError,
            "attach: missing path.",
        ));
    }
    let grant = tools
        .policy
        .path(caller, Access::Read, &path)
        .map_err(|e| attach_file_error(&path, e))?;
    let (data, size) = tools
        .files
        .attachment(caller, &grant, ATTACHMENT_LIMIT)
        .map_err(|e| attach_file_error(&path, e))?;
    if let Some(search) = tools.search {
        search.accessed(&grant.path);
    }
    let name = grant.path.rsplit('/').find(|name| !name.is_empty());
    Ok(Payload {
        data,
        name: name.map(str::to_owned).or(source.filename),
        reference: (size > ATTACHMENT_LIMIT as u64).then_some((grant.path, size)),
    })
}

fn capture(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    source: Value,
    options: &Options,
    hint: Option<&str>,
) -> Result<Value, Error> {
    let store = tools
        .attachments
        .ok_or_else(|| Error::tool("Attachments are not available on this host."))?;
    let Payload {
        data,
        name,
        reference,
    } = payload(tools, caller, Source::read(source)?)?;
    if data.is_empty() {
        return Err(Error::tool("attach: empty payload."));
    }
    if reference.is_none() && data.len() > ATTACHMENT_LIMIT {
        return Err(Error::tool(format!(
            "attach: payload {} bytes exceeds the 32 MiB attachment limit. Write the bytes to a file and attach its path: a larger file stays on disk as a reference.",
            data.len()
        )));
    }
    let mut audience = options.audience.unwrap_or(AttachmentAudience::Both);
    let is_private = audience == AttachmentAudience::Model;
    if reference.is_some() && is_private {
        return Err(Error::tool(
            "attach: a file larger than 32 MiB is kept as a reference for people, so audience='model' cannot see it.",
        ));
    }
    let filename = text(options.filename.as_ref())
        .or_else(|| text(name.as_ref()))
        .unwrap_or("artifact")
        .to_owned();
    let media = store.classify_with_hint(&filename, &data, text(options.media_type.as_ref()), hint);
    if is_private && media.viewer_document {
        return Err(Error::tool(
            "attach: documents require audience='user'; read_attachment(target) returns their bytes.",
        ));
    }
    let is_private_table = is_private && table_media(&media.media_type);
    if reference.is_some() || (media.human_only && !is_private_table) {
        audience = AttachmentAudience::User;
    }
    let kind = text(options.kind.as_ref()).unwrap_or(if media.media_type.starts_with("image/") {
        "image"
    } else if media.viewer_document {
        "doc"
    } else {
        "file"
    });
    let label = text(options.label.as_ref());
    let label = label.map(|label| label.split_whitespace().collect::<Vec<_>>().join(" "));
    let data = reference.map_or(AttachmentData::Bytes(data), |(path, size)| {
        AttachmentData::Reference { path, size }
    });
    let (row, print) = store.record(
        caller,
        AttachmentDraft {
            filename,
            kind: kind.into(),
            media_type: media.media_type,
            label,
            audience: audience.wire().into(),
            data,
        },
    )?;
    Ok(json!(PrintEnvelope {
        vis_print__: print.filter(|_| !is_private),
        value: Some(json!(row)),
    }))
}

fn source_required() -> Error {
    Error::file(
        FileErrorKind::TypeError,
        "attach: source is required - a confined path, bytes, an image or a figure object (path=/file= reach it too).",
    )
}

#[derive(Deserialize)]
#[serde(rename_all = "snake_case")]
enum AppOp {
    Open,
    State,
}

/// The keys of an app request that this door checks. The host reads the request itself.
#[derive(Deserialize)]
struct AppRequest {
    op: AppOp,
    view_id: Option<String>,
}

fn attach_page(tools: &crate::Tools<'_>, caller: &Caller, request: &Value) -> Result<Value, Error> {
    let mut flat = request
        .as_object()
        .cloned()
        .ok_or_else(|| Error::file(FileErrorKind::TypeError, "attach: options must be a map."))?;
    // What stays are the keywords. `resolve` walks them, and the first wrong one names the error.
    let app = flat.remove("app").filter(|v| !v.is_null());
    let hooks = flat.remove("hooks");
    let mut source = Map::new();
    for key in ["path", "data", "base64"] {
        if let Some(v) = flat.remove(key).filter(|v| !v.is_null()) {
            source.insert(key.into(), v);
        }
    }
    if let Some(nested) = flat.remove("options") {
        if let Some(filename) = flat.remove("filename") {
            source.insert("filename".into(), filename);
        }
        if !nested.is_null() {
            flat.extend(nested.as_object().cloned().ok_or_else(|| {
                Error::file(FileErrorKind::TypeError, "attach: options must be a map.")
            })?);
        }
    }
    let hint = flat.remove("media_type_hint").unwrap_or_default();
    let hint: Option<String> = serde_json::from_value(hint).map_err(|_| {
        Error::file(
            FileErrorKind::TypeError,
            "attach: media_type_hint must be a string.",
        )
    })?;
    let options = Options::read(
        flat,
        app.is_some() || source.keys().any(|k| k != "filename"),
    )?;
    if let Some(hook) = hooks.as_ref().and_then(|v| v[0].as_str()) {
        if !matches!(hook, "on_event" | "on_reload") {
            return Err(Error::file(
                FileErrorKind::TypeError,
                "attach: unknown callback.",
            ));
        }
        return Err(Error::file(
            FileErrorKind::TypeError,
            format!(
                "attach: {hook}{}",
                if app.is_some() {
                    " is only for an extension: the app door of py3 takes no callback."
                } else {
                    " is only for an app"
                }
            ),
        ));
    }
    if let Some(app) = app {
        if hint.is_some() || options.is_for_file() {
            return Err(Error::file(
                FileErrorKind::TypeError,
                "attach: an app takes no filename, kind, media_type, label or audience.",
            ));
        }
        let request = AppRequest::deserialize(&app).map_err(|_| {
            Error::file(
                FileErrorKind::TypeError,
                "attach: give an app or its attachment row.",
            )
        })?;
        if matches!(request.op, AppOp::State) && text(request.view_id.as_ref()).is_none() {
            return Err(Error::file(
                FileErrorKind::ValueError,
                "this app attachment row has no view_id",
            ));
        }
        let store = tools
            .attachments
            .ok_or_else(|| Error::tool("Apps are not available on this host."))?;
        return Ok(json!(PrintEnvelope::silent(store.app(caller, &app)?)));
    }
    let has_source = source.keys().any(|k| k != "filename");
    let source = options
        .source
        .clone()
        .or_else(|| has_source.then_some(Value::Object(source)))
        .ok_or_else(source_required)?;
    capture(tools, caller, source, &options, text(hint.as_ref()))
}

fn version(caller: &str, value: &Value, bridge: bool) -> Result<Option<i64>, Error> {
    if value.is_null() {
        return Ok(None);
    }
    let v = if let Some(n) = value.as_i64() {
        Some(n)
    } else if let Some(n) = value.as_f64().filter(|n| n.is_finite() && n.fract() == 0.0) {
        Some(n as i64)
    } else if let Some(b) = value.as_bool() {
        Some(i64::from(b))
    } else if let Some(s) = value.as_str() {
        let s = s.trim();
        let digits = s.strip_prefix(['+', '-']).unwrap_or(s);
        if !digits.is_empty()
            && digits
                .split('_')
                .all(|g| !g.is_empty() && g.bytes().all(|b| b.is_ascii_digit()))
        {
            s.replace('_', "").parse().ok()
        } else {
            None
        }
    } else {
        None
    };
    v.map(Some).ok_or_else(|| {
        Error::file(
            if value.is_number() || value.is_string() {
                FileErrorKind::ValueError
            } else {
                FileErrorKind::TypeError
            },
            format!(
                "{caller}: version must be an integer, got {}",
                if bridge {
                    value.to_string()
                } else {
                    python_text(value)
                }
            ),
        )
    })
}

fn exact(caller: &str, found: SessionFile, version: Option<i64>) -> Result<SessionFile, Error> {
    let file = found.file();
    if let Some(v) = version.filter(|v| *v != file.version) {
        return Err(Error::tool(format!(
            "{caller}: attachment {} is version {}, not {v}. Use the filename to select another version.",
            json!(file.id),
            file.version
        )));
    }
    Ok(found)
}

fn locate(
    store: &dyn Attachments,
    owner: &Caller,
    caller: &str,
    wanted: &str,
    version: Option<i64>,
) -> Result<SessionFile, Error> {
    let mut names = store.rows(owner, false)?;
    if let Some(at) = names.iter().position(|row| row.file().id == wanted) {
        return exact(caller, names.swap_remove(at), version);
    }
    names.retain(|row| row.is_named(wanted));
    names.sort_by_key(|row| row.file().version);
    if names.is_empty() {
        if let Some(row) = store
            .rows(owner, true)?
            .into_iter()
            .find(|row| row.file().id == wanted || row.is_named(wanted))
        {
            return exact(caller, row, version);
        }
        let suffix = if caller == "show_attachment" {
            "; local image: show_attachment(attach(path))."
        } else {
            "; use list_attachments()."
        };
        return Err(Error::tool(format!(
            "{caller}: unknown id or filename {}{suffix}",
            json!(wanted)
        )));
    }
    let found = match version {
        None => names.last(),
        Some(v) if v < 0 => names
            .len()
            .checked_sub(v.unsigned_abs() as usize)
            .and_then(|i| names.get(i)),
        Some(v) => names.iter().find(|row| row.file().version == v),
    };
    found.cloned().ok_or_else(|| {
        Error::tool(format!(
            "{caller}: {} has no version {} (versions: {}).",
            json!(wanted),
            version.unwrap_or_default(),
            names
                .iter()
                .map(|row| row.file().version.to_string())
                .collect::<Vec<_>>()
                .join(", ")
        ))
    })
}

/// The file that a verb names: an id, a filename, or a row that has one of them.
#[derive(Default, Deserialize)]
struct Target {
    id: Option<String>,
    filename: Option<String>,
}

fn target(value: &Value) -> String {
    if let Some(name) = value.as_str() {
        return name.into();
    }
    let target = Target::deserialize(value).unwrap_or_default();
    target.id.or(target.filename).unwrap_or_default()
}

/// The answer of a session door to a wrong call. It names a path as the call does, without `~`.
fn refused(error: Error) -> Result<Window, Error> {
    match error.kind {
        Some(kind) => Ok(Window::Value(json!(FileErrorEnvelope::new(
            kind,
            error.message
        )))),
        None => Err(error),
    }
}

pub(crate) fn invoke(
    tools: &crate::Tools<'_>,
    owner: &Caller,
    request: &Replay,
) -> Result<Window, Error> {
    let name = request.tool.as_str();
    let wrap = |value| Ok(Window::Value(value));
    if name == "__vis_attach_page__" {
        return attach_page(tools, owner, request.arg(0)).map_or_else(refused, wrap);
    }
    if name == "attach" {
        let mut opts = request.options_after(1);
        if request.arg(1).is_string() {
            for (key, value) in KEYS[1..].iter().zip(request.args.iter().skip(1)) {
                opts.insert((*key).into(), value.clone());
            }
        }
        let raw = request.arg(0);
        let options = Options::read(opts, !raw.is_null())?;
        let given = Some(raw).filter(|raw| !raw.is_null());
        let source = given.or(options.source.as_ref()).cloned();
        let source = source.ok_or_else(source_required)?;
        return capture(tools, owner, source, &options, None).and_then(wrap);
    }
    let bridge = name.starts_with("__");
    let store = tools
        .attachments
        .ok_or_else(|| Error::tool("Attachments are not available on this host."))?;
    if matches!(name, "attachments" | "list_attachments") {
        let mut rows = store.rows(owner, false)?;
        rows.extend(store.rows(owner, true)?);
        if let Some(filename) = request.arg(0).as_str() {
            rows.retain(|row| row.is_named(filename));
            rows.sort_by_key(|row| row.file().version);
        }
        return wrap(json!(rows));
    }
    let verb = match name {
        "attachment" | "get_attachment" | "__vis_get_attachment__" => "get_attachment",
        "read_attachment" | "__vis_read_attachment__" => "read_attachment",
        _ => "show_attachment",
    };
    let target = target(request.arg(0));
    let version = match version(verb, request.arg(1), bridge) {
        Err(error) if bridge => return refused(error),
        version => version?,
    };
    let row = locate(store, owner, verb, &target, version)?;
    if verb == "get_attachment" {
        return wrap(json!(row));
    }
    let FileRow {
        id,
        filename,
        media_type,
        size,
        ..
    } = row.file();
    if let Some(Reference { path, .. }) = row.reference() {
        return Err(Error::tool(format!(
            "{verb}: {} is a reference to {path} ({size} bytes). The file is larger than the attachment limit, so Vis kept no copy of its bytes. Open the path itself.",
            json!(filename)
        )));
    }
    if verb == "read_attachment" {
        let data = store.bytes(owner, id)?.ok_or_else(|| {
            Error::tool(format!(
                "read_attachment: bytes unavailable for {}.",
                json!(target)
            ))
        })?;
        let data = STANDARD.encode(data);
        return wrap(if bridge {
            data.into()
        } else {
            json!(BytesEnvelope { vis_bytes__: data })
        });
    }
    if !store.reinspect(owner, id)? {
        return Err(Error::tool(format!(
            "show_attachment: {} is not an image.",
            json!(filename)
        )));
    }
    wrap(if bridge {
        json!((id, filename, media_type, size))
    } else {
        json!(ShownImage {
            id,
            filename,
            media_type,
            size: *size,
        })
    })
}

/// The picture that `show_attachment` puts before the model.
#[derive(Serialize)]
struct ShownImage<'a> {
    id: &'a str,
    filename: &'a Option<String>,
    media_type: &'a str,
    size: i64,
}

pub(crate) fn default_file_snapshot(
    files: &(impl crate::Files + ?Sized),
    caller: &Caller,
    grant: &PathGrant,
    max: usize,
) -> Result<(Vec<u8>, u64), Error> {
    let data = files.read(caller, grant, max)?;
    if data.len() > max {
        return Err(Error::tool("The host could not read attachment metadata."));
    }
    let size = data.len() as u64;
    Ok((data, size))
}

pub(crate) fn owns(name: &str) -> bool {
    matches!(
        name,
        "attach"
            | "attachments"
            | "attachment"
            | "list_attachments"
            | "get_attachment"
            | "read_attachment"
            | "show_attachment"
            | "__vis_attach_page__"
            | "__vis_get_attachment__"
            | "__vis_read_attachment__"
            | "__vis_reinspect_attachment__"
    )
}
