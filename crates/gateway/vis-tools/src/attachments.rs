use crate::{Access, Caller, Error, PathGrant};
use serde_json::Value;
use vis_codec::base64::base64_encode;
use vis_contract::{runtime::FileErrorKind, turns::AttachmentAudience};
use vis_guest::runtime::services::{
    Printed,
    attachments::{Attach, FileRow, Reference, SessionFile, ShownFile, Source, Target},
};

pub const ATTACHMENT_LIMIT: usize = 32 * 1024 * 1024;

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
    pub audience: AttachmentAudience,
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
    /// Return the new file, and optional print text.
    fn record(
        &self,
        caller: &Caller,
        draft: AttachmentDraft,
    ) -> Result<(SessionFile, Option<String>), Error>;
    fn rows(&self, caller: &Caller, outside: bool) -> Result<Vec<SessionFile>, Error>;
    fn bytes(&self, caller: &Caller, id: &str) -> Result<Option<Vec<u8>>, Error>;
    fn reinspect(&self, caller: &Caller, id: &str) -> Result<bool, Error>;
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
    let path = match source {
        Source::Path(path) => path,
        Source::Bytes(data) => {
            return Ok(Payload {
                data,
                name: None,
                reference: None,
            });
        }
    };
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
        name: name.map(str::to_owned),
        reference: (size > ATTACHMENT_LIMIT as u64).then_some((grant.path, size)),
    })
}

fn store<'a>(tools: &crate::Tools<'a>) -> Result<&'a dyn Attachments, Error> {
    tools
        .attachments
        .ok_or_else(|| Error::tool("Attachments are not available on this host."))
}

pub(crate) fn attach(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    call: Attach,
) -> Result<Printed<SessionFile>, Error> {
    let store = store(tools)?;
    let Payload {
        data,
        name,
        reference,
    } = payload(tools, caller, call.source)?;
    if data.is_empty() {
        return Err(Error::tool("attach: empty payload."));
    }
    if reference.is_none() && data.len() > ATTACHMENT_LIMIT {
        return Err(Error::tool(format!(
            "attach: payload {} bytes exceeds the 32 MiB attachment limit. Write the bytes to a file and attach its path: a larger file stays on disk as a reference.",
            data.len()
        )));
    }
    let mut audience = call.audience;
    let is_private = audience == AttachmentAudience::Model;
    if reference.is_some() && is_private {
        return Err(Error::tool(
            "attach: a file larger than 32 MiB is kept as a reference for people, so audience='model' cannot see it.",
        ));
    }
    let filename = call.filename.or(name);
    let filename = filename.unwrap_or_else(|| "artifact".into());
    let (given, hint) = (call.media_type.as_deref(), call.media_type_hint.as_deref());
    let media = store.classify_with_hint(&filename, &data, given, hint);
    if is_private && media.viewer_document {
        return Err(Error::tool(
            "attach: documents require audience='user'; read_attachment(target) returns their bytes.",
        ));
    }
    let is_private_table = is_private && table_media(&media.media_type);
    if reference.is_some() || (media.human_only && !is_private_table) {
        audience = AttachmentAudience::User;
    }
    let kind = call.kind.unwrap_or_else(|| {
        let kind = if media.media_type.starts_with("image/") {
            "image"
        } else if media.viewer_document {
            "doc"
        } else {
            "file"
        };
        kind.into()
    });
    let label = call.label.as_deref();
    let label = label.map(|label| label.split_whitespace().collect::<Vec<_>>().join(" "));
    let data = reference.map_or(AttachmentData::Bytes(data), |(path, size)| {
        AttachmentData::Reference { path, size }
    });
    let draft = AttachmentDraft {
        filename,
        kind,
        media_type: media.media_type,
        label,
        audience,
        data,
    };
    let (value, print) = store.record(caller, draft)?;
    Ok(Printed {
        text: print.filter(|_| !is_private),
        value,
    })
}

/// A name in a message, as JSON writes it.
fn quoted(name: &str) -> Value {
    name.into()
}

fn exact(caller: &str, found: SessionFile, version: Option<i64>) -> Result<SessionFile, Error> {
    let file = found.file();
    if let Some(v) = version.filter(|v| *v != file.version) {
        return Err(Error::tool(format!(
            "{caller}: attachment {} is version {}, not {v}. Use the filename to select another version.",
            quoted(&file.id),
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
            quoted(wanted)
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
            quoted(wanted),
            version.unwrap_or_default(),
            names
                .iter()
                .map(|row| row.file().version.to_string())
                .collect::<Vec<_>>()
                .join(", ")
        ))
    })
}

/// The files with this name by version, or all files: first those of the active turn.
pub(crate) fn list(
    tools: &crate::Tools<'_>,
    owner: &Caller,
    filename: Option<&str>,
) -> Result<Vec<SessionFile>, Error> {
    let store = store(tools)?;
    let mut rows = store.rows(owner, false)?;
    rows.extend(store.rows(owner, true)?);
    if let Some(filename) = filename {
        rows.retain(|row| row.is_named(filename));
        rows.sort_by_key(|row| row.file().version);
    }
    Ok(rows)
}

pub(crate) fn get(
    tools: &crate::Tools<'_>,
    owner: &Caller,
    target: &Target,
) -> Result<SessionFile, Error> {
    locate(
        store(tools)?,
        owner,
        "get_attachment",
        &target.name,
        target.version,
    )
}

/// A file whose bytes the store has.
fn kept(
    tools: &crate::Tools<'_>,
    owner: &Caller,
    verb: &str,
    target: &Target,
) -> Result<SessionFile, Error> {
    let row = locate(store(tools)?, owner, verb, &target.name, target.version)?;
    let FileRow { filename, size, .. } = row.file();
    let Some(Reference { path, .. }) = row.reference() else {
        return Ok(row);
    };
    Err(Error::tool(format!(
        "{verb}: {} is a reference to {path} ({size} bytes). The file is larger than the attachment limit, so Vis kept no copy of its bytes. Open the path itself.",
        Value::from(filename.as_deref())
    )))
}

/// The bytes of a file as base64.
pub(crate) fn read(
    tools: &crate::Tools<'_>,
    owner: &Caller,
    target: &Target,
) -> Result<String, Error> {
    let row = kept(tools, owner, "read_attachment", target)?;
    let data = store(tools)?.bytes(owner, &row.file().id)?;
    let data = data.ok_or_else(|| {
        let name = quoted(&target.name);
        Error::tool(format!("read_attachment: bytes unavailable for {name}."))
    })?;
    Ok(base64_encode(&data))
}

/// Put a picture before the model.
pub(crate) fn show(
    tools: &crate::Tools<'_>,
    owner: &Caller,
    target: &Target,
) -> Result<ShownFile, Error> {
    let row = kept(tools, owner, "show_attachment", target)?;
    let FileRow {
        id,
        filename,
        media_type,
        size,
        ..
    } = row.file();
    if !store(tools)?.reinspect(owner, id)? {
        return Err(Error::tool(format!(
            "show_attachment: {} is not an image.",
            Value::from(filename.as_deref())
        )));
    }
    Ok(ShownFile(
        id.clone(),
        filename.clone(),
        media_type.clone(),
        *size,
    ))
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
