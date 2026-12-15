use crate::{Access, Caller, Error, PathGrant, Replay, Window, python_text};
use base64::{Engine as _, engine::general_purpose::STANDARD};
use serde_json::{Map, Value, json};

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
    /// Return the tool descriptor without its position, and optional print text.
    fn record(
        &self,
        caller: &Caller,
        draft: AttachmentDraft,
    ) -> Result<(Value, Option<String>), Error>;
    fn rows(&self, caller: &Caller, outside: bool) -> Result<Vec<Value>, Error>;
    fn bytes(&self, caller: &Caller, row: &Value) -> Result<Option<Vec<u8>>, Error>;
    fn reinspect(&self, caller: &Caller, row: &Value) -> Result<bool, Error>;
    fn app(&self, _caller: &Caller, _request: &Value) -> Result<Value, Error> {
        Err(Error::tool("Apps are not available on this host."))
    }
}

fn aliases(key: &str) -> Option<&'static str> {
    match key {
        "name" | "file_name" | "fname" => Some("filename"),
        "path" | "file" | "src" => Some("source"),
        "title" | "caption" | "description" | "alt" => Some("label"),
        "mime" | "mime_type" | "content_type" => Some("media_type"),
        "type" => Some("kind"),
        _ => None,
    }
}

fn validate(raw: Map<String, Value>, given: bool) -> Result<Map<String, Value>, Error> {
    let raw: Map<_, _> = raw
        .into_iter()
        .map(|(k, v)| (k.replace('-', "_"), v))
        .collect();
    let mut resolved: Map<_, _> = KEYS
        .iter()
        .filter_map(|&k| raw.get(k).map(|v| (k.into(), v.clone())))
        .collect();
    if given && resolved.get("source").is_some_and(|v| !v.is_null()) {
        return Err(Error::file(
            "TypeError",
            "attach: source named twice - pass one.",
        ));
    }
    for (spelled, value) in raw.into_iter().filter(|(k, _)| !KEYS.contains(&k.as_str())) {
        if let Some(key) = aliases(&spelled) {
            if key == "source" && given || resolved.get(key).is_some_and(|v| !v.is_null()) {
                return Err(Error::file(
                    "TypeError",
                    format!("attach: {key} named twice, as '{spelled}' and as '{key}' - pass one."),
                ));
            }
            resolved.insert(key.into(), value);
        } else {
            return Err(Error::file(
                "TypeError",
                format!(
                    "attach: no keyword '{spelled}'. Keywords: {}.",
                    KEYS.join(", ")
                ),
            ));
        }
    }
    for key in ["filename", "kind", "media_type", "label"] {
        if resolved
            .get(key)
            .is_some_and(|v| !v.is_null() && !v.is_string())
        {
            return Err(Error::file(
                "TypeError",
                format!("attach: {key} must be a string."),
            ));
        }
    }
    if let Some(audience) = resolved.get_mut("audience") {
        let normalized = if audience.is_null() {
            "both".into()
        } else {
            audience.as_str().unwrap_or_default().trim().to_lowercase()
        };
        if !matches!(normalized.as_str(), "both" | "user" | "model") {
            return Err(Error::file(
                "ValueError",
                format!("attach: audience must be 'both', 'user' or 'model', got {audience}"),
            ));
        }
        *audience = json!(normalized);
    }
    Ok(resolved)
}

fn text(value: Option<&Value>) -> Option<&str> {
    value
        .and_then(Value::as_str)
        .filter(|s| !s.trim().is_empty())
}

fn attach_file_error(path: &str, error: Error) -> Error {
    match error.kind {
        Some("FileNotFoundError") => {
            Error::file("FileNotFoundError", format!("attach: no such file: {path}"))
        }
        Some("IsADirectoryError") => Error::file(
            "IsADirectoryError",
            format!("attach: {path} is a directory - attach one file"),
        ),
        _ => error,
    }
}

fn parse_base64(data: &str) -> Result<Vec<u8>, Error> {
    STANDARD
        .decode(data)
        .map_err(|_| Error::file("ValueError", "attach: invalid base64."))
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

fn capture(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    raw: Value,
    opts: &Map<String, Value>,
    hint: Option<&str>,
) -> Result<Value, Error> {
    let store = tools
        .attachments
        .ok_or_else(|| Error::tool("Attachments are not available on this host."))?;
    let mut requested_audience = opts
        .get("audience")
        .and_then(Value::as_str)
        .unwrap_or("both")
        .to_owned();
    let path = raw.as_str().or_else(|| raw["path"].as_str());
    let mut fallback = text(raw.get("filename")).unwrap_or("artifact").to_owned();
    let (data, reference) = if let Some(path) = path {
        if path.trim().is_empty() {
            return Err(Error::file("ValueError", "attach: missing path."));
        }
        let grant = tools
            .policy
            .path(caller, Access::Read, path)
            .map_err(|e| attach_file_error(path, e))?;
        let (data, size) = tools
            .files
            .attachment(caller, &grant, ATTACHMENT_LIMIT)
            .map_err(|e| attach_file_error(path, e))?;
        if let Some(name) = grant.path.rsplit('/').find(|s| !s.is_empty()) {
            fallback = name.to_owned();
        }
        if let Some(search) = tools.search {
            search.accessed(&grant.path);
        }
        (
            data,
            (size > ATTACHMENT_LIMIT as u64).then_some((grant.path, size)),
        )
    } else if let Some(b64) = raw["__vis_bytes__"]
        .as_str()
        .or_else(|| raw["base64"].as_str())
        .or_else(|| raw["data"]["__vis_bytes__"].as_str())
    {
        (parse_base64(b64)?, None)
    } else {
        return Err(Error::file(
            "TypeError",
            "attach: give a file path or bytes.",
        ));
    };
    if data.is_empty() {
        return Err(Error::tool("attach: empty payload."));
    }
    if reference.is_none() && data.len() > ATTACHMENT_LIMIT {
        return Err(Error::tool(format!(
            "attach: payload {} bytes exceeds the 32 MiB attachment limit. Write the bytes to a file and attach its path: a larger file stays on disk as a reference.",
            data.len()
        )));
    }
    if reference.is_some() && requested_audience == "model" {
        return Err(Error::tool(
            "attach: a file larger than 32 MiB is kept as a reference for people, so audience='model' cannot see it.",
        ));
    }
    let filename = text(opts.get("filename")).unwrap_or(&fallback).to_owned();
    let media = store.classify_with_hint(&filename, &data, text(opts.get("media_type")), hint);
    if requested_audience == "model" && media.viewer_document {
        return Err(Error::tool(
            "attach: documents require audience='user'; read_attachment(target) returns their bytes.",
        ));
    }
    let suppress = requested_audience == "model";
    let private_table = suppress && table_media(&media.media_type);
    if reference.is_some() || (media.human_only && !private_table) {
        requested_audience = "user".into();
    }
    let kind = text(opts.get("kind")).unwrap_or(if media.media_type.starts_with("image/") {
        "image"
    } else if media.viewer_document {
        "doc"
    } else {
        "file"
    });
    let label = text(opts.get("label")).map(|s| s.split_whitespace().collect::<Vec<_>>().join(" "));
    let data = reference.map_or_else(
        || AttachmentData::Bytes(data),
        |(path, size)| AttachmentData::Reference { path, size },
    );
    let (row, print) = store.record(
        caller,
        AttachmentDraft {
            filename,
            kind: kind.into(),
            media_type: media.media_type,
            label,
            audience: requested_audience,
            data,
        },
    )?;
    Ok(json!({"__vis_print__":if suppress {None} else {print},"value":row}))
}

fn source_required() -> Error {
    Error::file(
        "TypeError",
        "attach: source is required - a confined path, bytes, an image or a figure object (path=/file= reach it too).",
    )
}

fn attach_page(tools: &crate::Tools<'_>, caller: &Caller, request: &Value) -> Result<Value, Error> {
    let mut flat = request
        .as_object()
        .cloned()
        .ok_or_else(|| Error::file("TypeError", "attach: options must be a map."))?;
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
            flat.extend(
                nested
                    .as_object()
                    .cloned()
                    .ok_or_else(|| Error::file("TypeError", "attach: options must be a map."))?,
            );
        }
    }
    let hint = flat
        .remove("media_type_hint")
        .filter(|value| !value.is_null());
    if hint.as_ref().is_some_and(|value| !value.is_string()) {
        return Err(Error::file(
            "TypeError",
            "attach: media_type_hint must be a string.",
        ));
    }
    let opts = validate(
        flat,
        app.is_some() || source.keys().any(|k| k != "filename"),
    )?;
    if let Some(hook) = hooks.as_ref().and_then(|v| v[0].as_str()) {
        if !matches!(hook, "on_event" | "on_reload") {
            return Err(Error::file("TypeError", "attach: unknown callback."));
        }
        return Err(Error::file(
            "TypeError",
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
        if hint.is_some()
            || ["filename", "kind", "media_type", "label"]
                .iter()
                .any(|k| opts.get(*k).is_some_and(|v| !v.is_null()))
            || opts.get("audience").is_some_and(|v| v != "both")
        {
            return Err(Error::file(
                "TypeError",
                "attach: an app takes no filename, kind, media_type, label or audience.",
            ));
        }
        if !matches!(app["op"].as_str(), Some("open" | "state")) {
            return Err(Error::file(
                "TypeError",
                "attach: give an app or its attachment row.",
            ));
        }
        if app["op"] == "state" && text(app.get("view_id")).is_none() {
            return Err(Error::file(
                "ValueError",
                "this app attachment row has no view_id",
            ));
        }
        let store = tools
            .attachments
            .ok_or_else(|| Error::tool("Apps are not available on this host."))?;
        return Ok(json!({"__vis_print__":null,"value":store.app(caller, &app)?}));
    }
    let source = if let Some(alias) = opts.get("source").filter(|v| !v.is_null()) {
        alias.clone()
    } else if source.keys().any(|k| k != "filename") {
        Value::Object(source)
    } else {
        return Err(source_required());
    };
    capture(tools, caller, source, &opts, text(hint.as_ref()))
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
                "ValueError"
            } else {
                "TypeError"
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

fn row_version(row: &Value) -> i64 {
    row["version"].as_i64().unwrap_or(1)
}

fn exact(caller: &str, row: Value, version: Option<i64>) -> Result<Value, Error> {
    if let Some(v) = version.filter(|v| *v != row_version(&row)) {
        return Err(Error::tool(format!(
            "{caller}: attachment {} is version {}, not {v}. Use the filename to select another version.",
            row["id"],
            row_version(&row)
        )));
    }
    Ok(row)
}

fn locate(
    store: &dyn Attachments,
    owner: &Caller,
    caller: &str,
    wanted: &str,
    version: Option<i64>,
) -> Result<Value, Error> {
    let owned = store.rows(owner, false)?;
    if let Some(id) = owned.iter().find(|row| row["id"] == wanted) {
        return exact(caller, id.clone(), version);
    }
    let mut names: Vec<_> = owned
        .into_iter()
        .filter(|row| row["filename"] == wanted)
        .collect();
    names.sort_by_key(row_version);
    if names.is_empty() {
        if let Some(row) = store
            .rows(owner, true)?
            .into_iter()
            .find(|row| row["id"] == wanted || row["filename"] == wanted)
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
    let row = match version {
        None => names.last(),
        Some(v) if v < 0 => names
            .len()
            .checked_sub(v.unsigned_abs() as usize)
            .and_then(|i| names.get(i)),
        Some(v) => names.iter().find(|row| row_version(row) == v),
    };
    row.cloned().ok_or_else(|| {
        Error::tool(format!(
            "{caller}: {} has no version {} (versions: {}).",
            json!(wanted),
            version.unwrap_or_default(),
            names
                .iter()
                .map(|row| row_version(row).to_string())
                .collect::<Vec<_>>()
                .join(", ")
        ))
    })
}

pub(crate) fn invoke(
    tools: &crate::Tools<'_>,
    owner: &Caller,
    request: &Replay,
) -> Result<Window, Error> {
    let name = request.tool.as_str();
    let wrap = |value| Ok(Window::Value(value));
    if name == "__vis_attachment_limit__" {
        return wrap(json!(ATTACHMENT_LIMIT));
    }
    if name == "__vis_attach_page__" {
        return match attach_page(tools, owner, request.arg(0)) {
            Ok(value) => wrap(json!(value.to_string())),
            Err(error) if error.kind.is_some() => wrap(json!(
                json!({"error":{"kind":error.kind,"message":error.message}}).to_string()
            )),
            Err(error) => Err(error),
        };
    }
    if name == "attach" {
        let mut opts = request.options_after(1);
        if request.arg(1).is_string() {
            for (key, value) in KEYS[1..].iter().zip(request.args.iter().skip(1)) {
                opts.insert((*key).into(), value.clone());
            }
        }
        let raw = request.arg(0);
        let opts = validate(opts, !raw.is_null())?;
        let source = if raw.is_null() {
            opts.get("source")
                .filter(|v| !v.is_null())
                .ok_or_else(source_required)?
        } else {
            raw
        };
        return capture(tools, owner, source.clone(), &opts, None).and_then(wrap);
    }
    let bridge = name.starts_with("__");
    let store = tools
        .attachments
        .ok_or_else(|| Error::tool("Attachments are not available on this host."))?;
    if matches!(
        name,
        "attachments" | "list_attachments" | "__vis_list_attachments__"
    ) {
        let mut rows = store.rows(owner, false)?;
        rows.extend(store.rows(owner, true)?);
        if let Some(filename) = request.arg(0).as_str() {
            rows.retain(|row| row["filename"] == filename);
            rows.sort_by_key(row_version);
        }
        return if bridge {
            wrap(json!(json!(rows).to_string()))
        } else {
            wrap(json!(rows))
        };
    }
    let verb = match name {
        "attachment" | "get_attachment" | "__vis_get_attachment__" => "get_attachment",
        "read_attachment" | "__vis_read_attachment__" => "read_attachment",
        _ => "show_attachment",
    };
    let target = request.arg(0);
    let target = target
        .as_str()
        .or_else(|| target["id"].as_str())
        .or_else(|| target["filename"].as_str())
        .unwrap_or_default();
    let version = match version(verb, request.arg(1), bridge) {
        Ok(v) => v,
        Err(e) if bridge && request.arg(2) == &json!(true) => {
            return wrap(json!({"version_error":e.kind,"message":e.message}));
        }
        Err(e) => return Err(e),
    };
    let row = locate(store, owner, verb, target, version)?;
    if verb == "get_attachment" {
        return if bridge {
            wrap(json!(row.to_string()))
        } else {
            wrap(row)
        };
    }
    if row["storage"] == "reference" {
        return Err(Error::tool(format!(
            "{verb}: {} is a reference to {} ({} bytes). The file is larger than the attachment limit, so Vis kept no copy of its bytes. Open the path itself.",
            row["filename"],
            row["path"].as_str().unwrap_or_default(),
            row["size"]
        )));
    }
    if verb == "read_attachment" {
        let data = store.bytes(owner, &row)?.ok_or_else(|| {
            Error::tool(format!(
                "read_attachment: bytes unavailable for {}.",
                json!(target)
            ))
        })?;
        let data = STANDARD.encode(data);
        return if bridge {
            wrap(json!(data))
        } else {
            wrap(json!({"__vis_bytes__":data}))
        };
    }
    if !store.reinspect(owner, &row)? {
        return Err(Error::tool(format!(
            "show_attachment: {} is not an image.",
            row["filename"]
        )));
    }
    if bridge {
        wrap(json!([
            row["id"],
            row["filename"],
            row["media_type"],
            row["size"]
        ]))
    } else {
        wrap(
            json!({"id":row["id"],"filename":row["filename"],"media_type":row["media_type"],"size":row["size"]}),
        )
    }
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
            | "__vis_attachment_limit__"
            | "__vis_get_attachment__"
            | "__vis_read_attachment__"
            | "__vis_reinspect_attachment__"
            | "__vis_list_attachments__"
    )
}
