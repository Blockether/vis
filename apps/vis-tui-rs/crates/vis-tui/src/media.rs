//! Media model, pure paints, and host effects.
#[path = "media/artifact_inspector.rs"]
pub mod artifact_inspector;
#[path = "media/attachments.rs"]
pub mod attachments;
#[path = "media/clipboard.rs"]
mod clipboard;
pub use clipboard::clipboard_png;
#[path = "media/external_opener.rs"]
pub mod external_opener;
#[path = "media/gallery.rs"]
pub mod gallery;
#[path = "media/native.rs"]
pub mod native;
#[path = "media/picture.rs"]
pub mod picture;
#[path = "media/saved_picture.rs"]
pub mod saved_picture;
#[path = "media/terminal_image.rs"]
pub mod terminal_image;
#[path = "media/video.rs"]
pub mod video;

use std::{path::PathBuf, sync::Arc};

use image::RgbaImage;
use ratatui::{
    buffer::Buffer,
    layout::Rect,
    style::{Color, Style},
};
use serde_json::Value;
use vis_tui_theme::Palette;
use vis_tui_width::{graphemes, truncate_columns};
use vis_tui_wire::{Attachment, Client};

use artifact_inspector::{InspectorAction, InspectorMsg, InspectorState, inspector_rows};
use picture::{MAX_PICTURE_ROWS, Picture, PicturePanel};
use terminal_image::Pixels;

pub(crate) fn ink(palette: &dyn Palette, foreground: &str) -> Style {
    Style::default()
        .fg(palette.color(foreground).unwrap_or(Color::Reset))
        .bg(palette.color("dialog-bg").unwrap_or(Color::Reset))
}

pub(crate) fn fill(buf: &mut Buffer, area: Rect, style: Style) {
    let area = buf.area.intersection(area);
    for y in area.top()..area.bottom() {
        for x in area.left()..area.right() {
            let cell = &mut buf[(x, y)];
            cell.reset();
            cell.set_style(style);
        }
    }
}

pub(crate) fn put(buf: &mut Buffer, x: u16, y: u16, limit: u16, text: &str, style: Style) {
    if y < buf.area.top() || y >= buf.area.bottom() {
        return;
    }
    let available = usize::from(limit.min(buf.area.right().saturating_sub(x)));
    let text = truncate_columns(text, available);
    let mut x = x;
    for (symbol, width) in graphemes(&text) {
        if width == 0 {
            continue;
        }
        if let Some(cell) = buf.cell_mut((x, y)) {
            cell.reset();
            cell.set_symbol(symbol).set_style(style);
        }
        for dx in 1..width as u16 {
            if let Some(cell) = buf.cell_mut((x + dx, y)) {
                cell.reset();
            }
        }
        x += width as u16;
    }
}

#[derive(Debug, Clone, Default)]
pub enum Surface {
    #[default]
    None,
    Inspector(InspectorState),
    Picture(Box<PicturePanel>),
}

#[derive(Debug, Clone, Default)]
pub struct MediaState {
    pub surface: Surface,
    pub generation: u64,
    pub error: Option<String>,
}

#[derive(Debug, Clone)]
pub enum MediaMsg {
    ShowInspector {
        staged: Vec<Value>,
        sent: Vec<Value>,
        produced: Vec<Value>,
        error: Option<String>,
    },
    Inspector {
        msg: InspectorMsg,
        height: u16,
    },
    PreparePicture {
        node: Value,
        cols: u16,
        cell: Pixels,
    },
    PictureReady {
        generation: u64,
        before: Option<Arc<RgbaImage>>,
        after: Option<Arc<RgbaImage>>,
    },
    Notice(String),
    Close,
}

#[derive(Debug, Clone)]
pub enum Effect {
    Raster {
        generation: u64,
        before: Option<Picture>,
        after: Picture,
        cols: u16,
        cell: Pixels,
    },
    Inspector(InspectorAction),
}

pub fn update(state: &mut MediaState, msg: MediaMsg) -> Vec<Effect> {
    match msg {
        MediaMsg::ShowInspector {
            staged,
            sent,
            produced,
            error,
        } => {
            state.generation = state.generation.wrapping_add(1);
            state.surface = Surface::Inspector(InspectorState {
                rows: inspector_rows(&staged, &sent, &produced),
                error,
                ..InspectorState::default()
            });
        }
        MediaMsg::Inspector { msg, height } => {
            if let Surface::Inspector(inspector) = &mut state.surface
                && let Some(action) = inspector.update(msg, height)
            {
                state.surface = Surface::None;
                return vec![Effect::Inspector(action)];
            }
        }
        MediaMsg::PreparePicture { node, cols, cell } => {
            state.generation = state.generation.wrapping_add(1);
            let panel = PicturePanel::from_wire(&node);
            let effect = Effect::Raster {
                generation: state.generation,
                before: panel.before.clone(),
                after: panel.after.clone(),
                cols: panel.pane_columns(cols),
                cell,
            };
            state.surface = Surface::Picture(Box::new(panel));
            return vec![effect];
        }
        MediaMsg::PictureReady {
            generation,
            before,
            after,
        } => {
            if generation == state.generation
                && let Surface::Picture(panel) = &mut state.surface
            {
                panel.before_frame = before;
                panel.after_frame = after;
            }
        }
        MediaMsg::Notice(error) => state.error = Some(error),
        MediaMsg::Close => state.surface = Surface::None,
    }
    Vec::new()
}

pub async fn raster_effect(effect: Effect) -> Option<MediaMsg> {
    let Effect::Raster {
        generation,
        before,
        after,
        cols,
        cell,
    } = effect
    else {
        return None;
    };
    let slot = DECODE_SLOTS.acquire().await.ok()?;
    tokio::task::spawn_blocking(move || {
        let _slot = slot;
        let raster = |picture| picture::raster(picture, cols, MAX_PICTURE_ROWS, cell).map(Arc::new);
        MediaMsg::PictureReady {
            generation,
            before: before.as_ref().and_then(raster),
            after: raster(&after),
        }
    })
    .await
    .ok()
}

pub fn render(area: Rect, buf: &mut Buffer, state: &MediaState, palette: &dyn Palette) {
    match &state.surface {
        Surface::None => (),
        Surface::Inspector(s) => artifact_inspector::render(area, buf, s, palette),
        Surface::Picture(s) => picture::render(area, buf, s, palette),
    }
}

/// Download to a private temporary file, then publish it without replacing an old file.
/// References can be larger than RAM. Only previews use a byte limit.
pub async fn download(
    client: &Client,
    attachment: &Attachment,
    target: PathBuf,
    max_bytes: Option<u64>,
) -> anyhow::Result<PathBuf> {
    let parent = target
        .parent()
        .filter(|p| !p.as_os_str().is_empty())
        .ok_or_else(|| anyhow::anyhow!("Missing download directory"))?;
    tokio::fs::create_dir_all(parent).await?;
    let tmp = tempfile::NamedTempFile::new_in(parent)?;
    let mut stream = tokio::fs::File::from_std(tmp.reopen()?);
    client
        .download_attachment(attachment, &mut stream, max_bytes)
        .await?;
    drop(stream);
    tmp.persist_noclobber(&target)?;
    Ok(target)
}

/// Return the path and reveal status for a saved artifact.
pub async fn open_artifact(
    client: &Client,
    sid: &str,
    row: &artifact_inspector::Row,
    downloads: PathBuf,
) -> Result<Option<(PathBuf, bool)>, &'static str> {
    let reveal = file_manager_artifact(&row.media_type, &row.filename);
    let failed = "Artifact could not be opened.";
    if let Some(path) = row.local_reference(client.target().is_local()) {
        external_opener::open_local(path, reveal)
            .await
            .map_err(|_| failed)?;
        return Ok(None);
    }
    let missing = "Artifact bytes are unavailable.";
    let attachment = row.attachment(sid).ok_or(missing)?;
    let name = row.filename.rsplit(['/', '\\']).next().unwrap_or_default();
    let name = if name.trim().is_empty() || matches!(name, "." | "..") || name.contains(':') {
        "artifact.bin"
    } else {
        name
    };
    let directory = if reveal {
        tokio::fs::create_dir_all(&downloads)
            .await
            .map_err(|_| failed)?;
        tempfile::Builder::new()
            .prefix("artifact-")
            .tempdir_in(downloads)
    } else {
        tempfile::Builder::new().prefix("vis-artifact-").tempdir()
    }
    .map_err(|_| failed)?;
    let path = download(client, &attachment, directory.path().join(name), None)
        .await
        .map_err(|_| missing)?;
    // Keep the file after the opener returns. The viewer can read it later.
    let _ = directory.keep();
    let opened = external_opener::open_local(&path, reveal).await.is_ok();
    if reveal {
        Ok(Some((path, opened)))
    } else if opened {
        Ok(None)
    } else {
        Err(failed)
    }
}

fn file_manager_artifact(media_type: &str, filename: &str) -> bool {
    let mime = media_type
        .split(';')
        .next()
        .unwrap_or_default()
        .trim()
        .to_ascii_lowercase();
    matches!(
        mime.as_str(),
        "application/zip"
            | "application/x-zip-compressed"
            | "application/x-zip"
            | "application/gzip"
            | "application/x-gzip"
            | "application/x-tar"
            | "application/x-7z-compressed"
            | "application/vnd.rar"
            | "application/x-rar-compressed"
            | "application/x-bzip2"
            | "application/x-xz"
            | "application/zstd"
            | "application/octet-stream"
    ) || filename.rsplit_once('.').is_some_and(|(_, ext)| {
        matches!(
            ext.to_ascii_lowercase().as_str(),
            "zip" | "gz" | "tgz" | "tar" | "7z" | "rar" | "bz2" | "tbz2" | "xz" | "txz" | "zst"
        )
    })
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum OpenMedia {
    Url(String),
    Audio(PathBuf),
    Opened(PathBuf),
    Failed,
}

/// Recreate the selected draft attachment in a private directory for the viewer.
/// Keep the directory until the TUI ends so the viewer can read the file.
pub async fn open_staged_row(row: Value) -> Option<tempfile::TempDir> {
    let (dir, path, reveal) = tokio::task::spawn_blocking(move || {
        use base64::{Engine as _, engine::general_purpose::STANDARD};
        use std::path::Path;

        let filename = Path::new(row["filename"].as_str()?).file_name()?;
        let reveal = attachments::file_manager_artifact(
            row["media_type"].as_str().unwrap_or_default(),
            filename.to_str()?,
        );
        let dir = tempfile::Builder::new()
            .prefix("vis-attachment-")
            .tempdir()
            .ok()?;
        let path = dir.path().join(filename);
        std::fs::write(&path, STANDARD.decode(row["base64"].as_str()?).ok()?).ok()?;
        Some((dir, path, reveal))
    })
    .await
    .ok()??;
    external_opener::open_local(&path, reveal).await.ok()?;
    Some(dir)
}

/// The returned file belongs to the caller. Keep it until playback or the TUI ends.
pub async fn open_media(workspace: &std::path::Path, node: &Value, before: bool) -> OpenMedia {
    let source = if before { &node["before"] } else { node };
    if let Some(url) = source["url"].as_str() {
        return if external_opener::open(workspace, url, false).await.is_ok() {
            OpenMedia::Url(url.into())
        } else {
            OpenMedia::Failed
        };
    }
    let audio = node["kind"] == "audio";
    let Some(data) = source["data"].as_str() else {
        return OpenMedia::Failed;
    };
    let mime = source["media_type"]
        .as_str()
        .unwrap_or("application/octet-stream");
    let extension = match mime {
        "audio/mpeg" => "mp3",
        "audio/mp4" => "m4a",
        "video/ogg" => "ogv",
        _ => mime
            .rsplit_once('/')
            .map(|(_, ext)| ext)
            .filter(|s| s.len() <= 10 && s.bytes().all(|b| b.is_ascii_alphanumeric()))
            .unwrap_or("bin"),
    };
    let data = data.to_owned();
    let suffix = format!(".{extension}");
    let saved = tokio::task::spawn_blocking(move || {
        use base64::{Engine as _, engine::general_purpose::STANDARD};
        use std::io::Write;
        let mut temp = tempfile::Builder::new()
            .prefix("vis-media-")
            .suffix(&suffix)
            .tempfile()
            .ok()?;
        temp.write_all(&STANDARD.decode(data).ok()?).ok()?;
        Some(temp)
    })
    .await
    .ok()
    .flatten();
    let Some(saved) = saved else {
        return OpenMedia::Failed;
    };
    if audio {
        return saved
            .keep()
            .map_or(OpenMedia::Failed, |(_, path)| OpenMedia::Audio(path));
    }
    if external_opener::open_local(saved.path(), false)
        .await
        .is_ok()
    {
        saved
            .keep()
            .map_or(OpenMedia::Failed, |(_, path)| OpenMedia::Opened(path))
    } else {
        OpenMedia::Failed
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MediaRow {
    pub text: String,
    pub action: Option<MediaAction>,
}
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct MediaAction {
    pub before: bool,
    pub play: bool,
}

/// Facts contain byte counts, never encoded bytes. The view owner handles action hits.
pub fn media_rows(node: &Value, cols: u16) -> Vec<MediaRow> {
    let kind = node["kind"].as_str().unwrap_or("");
    let alt = node["alt"].as_str().unwrap_or("");
    let mut name = kind.to_ascii_lowercase();
    if let Some(first) = name.get_mut(..1) {
        first.make_ascii_uppercase();
    }
    let heading = format!("{name} · {alt}");
    let mut rows: Vec<_> = vis_tui_width::word_wrap(&heading, usize::from(cols.max(1)))
        .into_iter()
        .map(|text| MediaRow { text, action: None })
        .collect();
    let has_before = node["before"].is_object();
    for (before, source, label) in [
        (true, &node["before"], "Before · "),
        (false, node, if has_before { "After · " } else { "" }),
    ] {
        if before && !has_before {
            continue;
        }
        let url = source["url"].as_str().is_some();
        let data = source["data"].as_str();
        let action = (url || data.is_some()).then_some(MediaAction {
            before,
            play: !url && kind == "audio",
        });
        let mut facts = Vec::new();
        if let Some(mime) = source["media_type"].as_str() {
            facts.push(mime.to_owned());
        }
        if let Some(bytes) = source["bytes"]
            .as_u64()
            .or_else(|| data.map(picture::byte_count))
        {
            facts.push(format!("{bytes} bytes"));
        }
        if url {
            facts.push("Web link".into());
        }
        let control = action.map_or("", |a| if a.play { "[ Play ]  " } else { "[ Open ]  " });
        rows.push(MediaRow {
            text: format!("{control}{label}{}", facts.join(" · ")),
            action,
        });
    }
    rows
}

pub fn render_rows(area: Rect, buf: &mut Buffer, rows: &[MediaRow], palette: &dyn Palette) {
    let cols = area.width.saturating_sub(3);
    for (i, row) in rows.iter().take(usize::from(area.height)).enumerate() {
        let style = ink(
            palette,
            if row.action.is_some() {
                "dialog-hint-key"
            } else {
                "dialog-fg"
            },
        );
        let y = area.y + i as u16;
        fill(buf, Rect::new(area.x, y, area.width, 1), style);
        put(
            buf,
            area.x + 1,
            y,
            cols,
            &vis_tui_width::ellipsize(&row.text, usize::from(cols)),
            style,
        );
    }
}

/// Open the exact bytes that the person staged, even if the source moved.
pub async fn open_staged_attachment(
    filename: &str,
    bytes: Vec<u8>,
    reveal: bool,
) -> anyhow::Result<()> {
    let directory = tempfile::Builder::new()
        .prefix("vis-attachment-")
        .tempdir()?;
    let path = directory.path().join(artifact_basename(filename));
    tokio::fs::write(&path, bytes).await?;
    external_opener::open_local(&path, reveal)
        .await
        .map_err(|error| anyhow::anyhow!("{error:?}"))?;
    let _persisted = directory.keep();
    Ok(())
}

fn artifact_basename(filename: &str) -> &str {
    filename
        .rsplit(['/', '\\'])
        .next()
        .filter(|s| !matches!(*s, "" | "." | ".."))
        .unwrap_or("artifact.bin")
}

/// Save the selected artifact under its basename in a new private directory.
/// The result belongs to the caller, including when a temporary parent is used.
pub async fn materialize_artifact(
    client: &Client,
    session: &str,
    row: &artifact_inspector::Row,
    parent: Option<&std::path::Path>,
) -> anyhow::Result<PathBuf> {
    let source = row
        .attachment(session)
        .ok_or_else(|| anyhow::anyhow!("Missing artifact address"))?;
    let basename = artifact_basename(&row.filename);
    let directory = if let Some(parent) = parent {
        tokio::fs::create_dir_all(parent).await?;
        tempfile::Builder::new()
            .prefix("vis-artifact-")
            .tempdir_in(parent)?
    } else {
        tempfile::Builder::new().prefix("vis-artifact-").tempdir()?
    };
    let path = download(client, &source, directory.path().join(basename), None).await?;
    let _persisted = directory.keep();
    Ok(path)
}

static DECODE_SLOTS: tokio::sync::Semaphore = tokio::sync::Semaphore::const_new(1);
