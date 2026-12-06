//! Materialize saved user pictures outside the paint loop.
use std::path::PathBuf;

use serde_json::Value;
use vis_tui_wire::{Attachment, Client};

use super::attachments;

#[derive(Clone, Debug)]
pub struct Request {
    pub session: String,
    pub turn: String,
    pub id: String,
    pub filename: String,
}

impl Request {
    pub fn from_row(session: &str, turn: &str, row: &Value) -> Option<Self> {
        if row["source"] != "user"
            || !row["media_type"].as_str()?.starts_with("image/")
            || !row["reference"].is_null()
        {
            return None;
        }
        Some(Self {
            session: session.into(),
            turn: turn.into(),
            id: row["id"].as_str()?.into(),
            filename: row["filename"].as_str().unwrap_or("picture").into(),
        })
    }
}

#[derive(Clone, Debug)]
pub struct Picture {
    pub path: PathBuf,
    pub mime: String,
    pub dimensions: Option<(u32, u32)>,
    pub bytes: u64,
}

impl Picture {
    pub fn geometry(&self) -> String {
        self.dimensions
            .map_or_else(String::new, |(w, h)| format!("{w}x{h}"))
    }

    pub fn fence(&self, n: usize, filename: &str) -> String {
        let name = safe_filename(filename);
        let path = self.path.display();
        let mime = &self.mime;
        let geometry = self.geometry();
        let size = attachments::format_bytes(self.bytes);
        format!("\n````vis-image\n[Image #{n}: {name}]\n{path}\n{mime}\n{geometry}\n{size}\n````\n")
    }
}

fn safe_filename(filename: &str) -> &str {
    filename
        .rsplit(['/', '\\'])
        .next()
        .filter(|s| {
            !matches!(*s, "" | "." | "..") && !s.contains(':') && !s.chars().any(char::is_control)
        })
        .unwrap_or("picture")
}

pub async fn file(client: &Client, source: Attachment, filename: &str) -> Result<PathBuf, String> {
    let Attachment::Turn { id, .. } = &source else {
        return Err("Picture file is unavailable.".into());
    };
    if id.is_empty()
        || id.len() > 128
        || !id
            .bytes()
            .all(|ch| ch.is_ascii_alphanumeric() || ch == b'-')
    {
        return Err("Picture file is unavailable.".into());
    }
    let path = vis_tui_wire::target::vis_home()
        .join("cache/tui-attachments")
        .join(id)
        .join(safe_filename(filename));
    if !path.is_file()
        && super::download(client, &source, path.clone(), Some(32 * 1024 * 1024))
            .await
            .is_err()
        && !path.is_file()
    {
        return Err("Could not download the picture.".into());
    }
    Ok(path)
}

pub async fn load(client: &Client, request: Request) -> Option<Picture> {
    let source = Attachment::Turn {
        session: request.session,
        turn: request.turn,
        id: request.id,
    };
    let path = file(client, source, &request.filename).await.ok()?;
    tokio::task::spawn_blocking(move || {
        let mime = attachments::sniff_file(&path).ok().flatten()?.to_owned();
        if !mime.starts_with("image/") {
            return None;
        }
        let bytes = path.metadata().ok()?.len();
        let dimensions = image::ImageReader::open(&path)
            .ok()
            .and_then(|reader| reader.with_guessed_format().ok())
            .and_then(|reader| reader.into_dimensions().ok());
        Some(Picture {
            path,
            mime,
            dimensions,
            bytes,
        })
    })
    .await
    .ok()
    .flatten()
}
