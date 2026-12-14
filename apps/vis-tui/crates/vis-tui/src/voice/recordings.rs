//! Descriptors for user and produced recordings. Read bytes only when required.

use base64::{
    Engine as _,
    engine::general_purpose::{STANDARD, URL_SAFE_NO_PAD},
};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::{
    fs,
    io::{self, Write},
    path::{Path, PathBuf},
};
use tempfile::{NamedTempFile, TempPath};
use vis_tui_wire::{Attachment, Client, target::vis_home};

const MAX_BYTES: u64 = 128 * 1024 * 1024;
const MAX_FILES: usize = 1024;

#[derive(Clone, Debug, Eq, PartialEq, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum Source {
    User,
    Produced,
}

impl Source {
    pub fn description(&self) -> &'static str {
        match self {
            Self::User => "you sent it",
            Self::Produced => "Vis attached it",
        }
    }
}

#[derive(Clone, Debug, Eq, PartialEq, Deserialize, Serialize)]
pub struct Recording {
    pub filename: String,
    pub media_type: String,
    pub source: Source,
    pub path: Option<PathBuf>,
    pub location: Option<Location>,
}

#[derive(Clone, Debug, Eq, PartialEq, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum Location {
    Inline {
        id: Option<String>,
        data: String,
    },
    Turn {
        turn_id: String,
        attachment_id: String,
    },
    Iteration {
        iteration_id: String,
        index: u64,
        storage: Option<String>,
    },
}

pub fn audio(media_type: &str) -> bool {
    media_type
        .get(..6)
        .is_some_and(|tag| tag.eq_ignore_ascii_case("audio/"))
}

fn text<'a>(v: &'a Value, key: &str) -> Option<&'a str> {
    v[key].as_str()
}

fn audio_entry(att: &Value, source: Source) -> Option<Recording> {
    let media_type = text(att, "media_type").filter(|s| audio(s))?;
    Some(Recording {
        filename: text(att, "filename").unwrap_or("recording").into(),
        media_type: media_type.into(),
        source,
        path: None,
        location: None,
    })
}

/// Produce entries in turn order, followed by each turn's produced artifacts in iteration order.
pub fn session_recordings(turns: &[Value], cache: &RecordingCache) -> Vec<Recording> {
    let mut entries = Vec::new();
    for turn in turns {
        if let Some(attachments) = turn["attachments"].as_array() {
            entries.extend(persisted_recordings(
                text(turn, "turn_id"),
                attachments,
                cache,
            ));
        }
        for iteration in turn["iterations"].as_array().into_iter().flatten() {
            for att in iteration["attachments"].as_array().into_iter().flatten() {
                if let Some(entry) = produced_recording(text(iteration, "id"), att) {
                    entries.push(entry);
                }
            }
        }
    }
    entries
}

pub fn produced_recording(iteration_id: Option<&str>, attachment: &Value) -> Option<Recording> {
    let mut entry = audio_entry(attachment, Source::Produced)?;
    let id = text(attachment, "iteration_id").or(iteration_id)?;
    entry.location = Some(Location::Iteration {
        iteration_id: id.into(),
        index: attachment["index"].as_u64()?,
        storage: text(attachment, "storage").map(Into::into),
    });
    entry.path = text(attachment, "path").map(PathBuf::from);
    Some(entry)
}

pub fn staged_recording(
    path: &Path,
    media_type: &str,
    filename: Option<&str>,
) -> Option<Recording> {
    (audio(media_type) && !path.to_string_lossy().trim().is_empty()).then(|| Recording {
        filename: filename.map(Into::into).unwrap_or_else(|| {
            path.file_name()
                .unwrap_or_default()
                .to_string_lossy()
                .into_owned()
        }),
        media_type: media_type.into(),
        source: Source::User,
        path: Some(path.into()),
        location: None,
    })
}

/// Project recording descriptors without opening a file or decoding attachment bytes.
pub fn recording_descriptors(
    turn_id: Option<&str>,
    attachments: &[Value],
) -> impl Iterator<Item = Recording> {
    attachments.iter().filter_map(move |att| {
        if text(att, "source") != Some("user") {
            return None;
        }
        let mut entry = audio_entry(att, Source::User)?;
        let id = text(att, "id").filter(|s| !s.is_empty());
        entry.location = if let Some(data) = text(att, "base64") {
            Some(Location::Inline {
                id: id.map(Into::into),
                data: data.into(),
            })
        } else {
            turn_id
                .zip(id)
                .map(|(turn_id, attachment_id)| Location::Turn {
                    turn_id: turn_id.into(),
                    attachment_id: attachment_id.into(),
                })
        };
        entry.location.is_some().then_some(entry)
    })
}

pub fn persisted_recordings(
    turn_id: Option<&str>,
    attachments: &[Value],
    cache: &RecordingCache,
) -> Vec<Recording> {
    attachments
        .iter()
        .filter_map(|att| {
            if text(att, "source") != Some("user") {
                return None;
            }
            let mut entry = audio_entry(att, Source::User)?;
            let id = text(att, "id").filter(|s| !s.is_empty());
            if let Some((turn_id, attachment_id)) = turn_id.zip(id) {
                entry.location = Some(Location::Turn {
                    turn_id: turn_id.into(),
                    attachment_id: attachment_id.into(),
                });
            }
            let data = text(att, "base64");
            if let Some(path) = id
                .map(|id| cache.path(id, &entry.filename))
                .filter(|p| p.is_file())
            {
                entry.path = Some(path);
            } else if let Some(data) = data
                && let Ok(path) = cache.store_inline(id, &entry.filename, data)
            {
                entry.path = Some(path);
            }
            (entry.path.is_some() || entry.location.is_some()).then_some(entry)
        })
        .collect()
}

/// A file held for the duration of a playback job. Temporary copies delete on drop.
pub enum AudioFile {
    Local(PathBuf),
    Temporary(TempPath),
}

impl AudioFile {
    pub fn path(&self) -> &Path {
        match self {
            Self::Local(path) => path,
            Self::Temporary(path) => path,
        }
    }
}

#[derive(Clone, Debug)]
pub struct RecordingCache {
    root: PathBuf,
    max_bytes: u64,
}

impl Default for RecordingCache {
    fn default() -> Self {
        Self::new(vis_home().join("cache/tui-attachments"))
    }
}

fn extension(filename: &str) -> &str {
    filename
        .rsplit_once('.')
        .map(|(_, ext)| ext)
        .filter(|ext| {
            (1..=8).contains(&ext.len()) && ext.bytes().all(|c| c.is_ascii_alphanumeric())
        })
        .unwrap_or("audio")
}

pub(super) fn temp_audio(filename: &str) -> io::Result<TempPath> {
    tempfile::Builder::new()
        .prefix("vis-recording-")
        .suffix(&format!(".{}", extension(filename)))
        .tempfile()
        .map(NamedTempFile::into_temp_path)
}

impl RecordingCache {
    /// Copy a finished recording aside so a failed transcription keeps its audio.
    pub fn keep(&self, source: &Path) -> io::Result<PathBuf> {
        let name = source
            .file_name()
            .unwrap_or_else(|| std::ffi::OsStr::new("dictation.wav"));
        let dir = self.root.join("dictation");
        fs::create_dir_all(&dir)?;
        let target = dir.join(name);
        fs::copy(source, &target)?;
        Ok(target)
    }

    pub fn new(root: PathBuf) -> Self {
        Self {
            root,
            max_bytes: MAX_BYTES,
        }
    }

    fn path(&self, id: &str, filename: &str) -> PathBuf {
        let safe_id = if id
            .bytes()
            .all(|c| c.is_ascii_alphanumeric() || matches!(c, b'_' | b'-'))
            && !id.is_empty()
        {
            id.into()
        } else {
            format!(".id-{}", URL_SAFE_NO_PAD.encode(id))
        };
        self.root.join(format!("{safe_id}.{}", extension(filename)))
    }

    fn stage(&self, filename: &str) -> io::Result<NamedTempFile> {
        let dir = self.root.join(".stage");
        fs::create_dir_all(&dir)?;
        tempfile::Builder::new()
            .suffix(&format!(".{}", extension(filename)))
            .tempfile_in(dir)
    }

    fn store_inline(
        &self,
        id: Option<&str>,
        filename: &str,
        data: &str,
    ) -> anyhow::Result<PathBuf> {
        if data.len() as u64 > self.max_bytes.div_ceil(3) * 4 {
            anyhow::bail!("The recording exceeds the attachment cache limit");
        }
        let mut stage = self.stage(filename)?;
        stage.write_all(&STANDARD.decode(data)?)?;
        self.publish(stage, id.map(|id| self.path(id, filename)))
    }

    fn publish(&self, stage: NamedTempFile, target: Option<PathBuf>) -> anyhow::Result<PathBuf> {
        let size = stage.as_file().metadata()?.len();
        let lock = fs::OpenOptions::new()
            .read(true)
            .write(true)
            .create(true)
            .truncate(false)
            .open(self.root.join(".cache-lock"))?;
        lock.lock()?;
        if let Some(target) = &target
            && target.is_file()
        {
            return Ok(target.clone());
        }
        self.make_room(size)?;
        let target = target.unwrap_or_else(|| {
            self.root
                .join(stage.path().file_name().expect("temporary file name"))
        });
        stage.persist(&target)?;
        Ok(target)
    }

    fn make_room(&self, incoming: u64) -> anyhow::Result<()> {
        if incoming > self.max_bytes {
            anyhow::bail!("The recording exceeds the attachment cache limit");
        }
        let mut files: Vec<_> = fs::read_dir(&self.root)?
            .flatten()
            .filter_map(|entry| {
                let meta = entry.metadata().ok()?;
                (meta.is_file() && entry.file_name() != ".cache-lock")
                    .then(|| (meta.modified().ok(), meta.len(), entry.path()))
            })
            .collect();
        files.sort_by_key(|file| file.0);
        let mut bytes = files
            .iter()
            .map(|f| f.1)
            .fold(incoming, u64::saturating_add);
        let mut count = files.len() + 1;
        for (_, size, path) in files {
            if bytes <= self.max_bytes && count <= MAX_FILES {
                break;
            }
            if fs::remove_file(path).is_ok() {
                bytes -= size;
                count -= 1;
            }
        }
        anyhow::ensure!(
            bytes <= self.max_bytes && count <= MAX_FILES,
            "Cannot make room in the attachment cache"
        );
        Ok(())
    }

    pub async fn load(
        &self,
        client: &Client,
        sid: &str,
        entry: &Recording,
    ) -> anyhow::Result<AudioFile> {
        let local = entry.source == Source::User
            || (client.target().is_local()
                && matches!(&entry.location, Some(Location::Iteration { storage: Some(storage), .. }) if storage == "reference"));
        if local
            && let Some(path) = &entry.path
            && path.is_file()
        {
            return Ok(AudioFile::Local(path.clone()));
        }
        match &entry.location {
            Some(Location::Inline { id, data }) => {
                let cache = self.clone();
                let filename = entry.filename.clone();
                let id = id.clone();
                let data = data.clone();
                let path = tokio::task::spawn_blocking(move || {
                    cache.store_inline(id.as_deref(), &filename, &data)
                })
                .await??;
                Ok(AudioFile::Local(path))
            }
            Some(Location::Turn {
                turn_id,
                attachment_id,
            }) => {
                let target = self.path(attachment_id, &entry.filename);
                if !target.is_file() {
                    let stage = self.stage(&entry.filename)?;
                    let mut out = tokio::fs::File::from_std(stage.reopen()?);
                    let attachment = Attachment::Turn {
                        session: sid.into(),
                        turn: turn_id.clone(),
                        id: attachment_id.clone(),
                    };
                    client
                        .download_attachment(&attachment, &mut out, Some(self.max_bytes))
                        .await?;
                    drop(out);
                    self.publish(stage, Some(target.clone()))?;
                }
                Ok(AudioFile::Local(target))
            }
            Some(Location::Iteration {
                iteration_id,
                index,
                ..
            }) => {
                let stage = temp_audio(&entry.filename)?;
                let mut out = tokio::fs::File::create(&stage).await?;
                let attachment = Attachment::Iteration {
                    session: sid.into(),
                    iteration: iteration_id.clone(),
                    index: *index,
                };
                client
                    .download_attachment(&attachment, &mut out, None)
                    .await?;
                Ok(AudioFile::Temporary(stage))
            }
            None => anyhow::bail!("The gateway has no bytes for this recording"),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    const MEMO: &[u8] = b"RIFF....WAVEfmt ";

    #[test]
    fn persisted_audio_caches_once_and_keeps_descriptors_when_bytes_are_missing() {
        let dir = tempfile::tempdir().unwrap();
        let cache = RecordingCache::new(dir.path().into());
        let inline = json!({"id":"a1", "filename":"memo.m4a", "source":"user", "media_type":"audio/mp4", "base64":STANDARD.encode(MEMO)});
        let image =
            json!({"source":"user", "media_type":"image/png", "filename":"a.png", "base64":"AAAA"});
        let entries = persisted_recordings(Some("turn"), &[inline.clone(), image], &cache);
        assert_eq!(entries.len(), 1);
        let entry = &entries[0];
        let path = entry.path.as_ref().unwrap();
        assert_eq!(fs::read(path).unwrap(), MEMO);
        assert_eq!(
            &persisted_recordings(Some("turn"), std::slice::from_ref(&inline), &cache)[0],
            entry
        );
        let mut descriptor = inline;
        descriptor.as_object_mut().unwrap().remove("base64");
        assert_eq!(
            &persisted_recordings(Some("turn"), &[descriptor.clone()], &cache)[0],
            entry
        );
        fs::remove_file(path).unwrap();
        let entries = persisted_recordings(Some("turn"), &[descriptor], &cache);
        assert!(entries[0].path.is_none());
        assert_eq!(entries[0].location, entry.location);
    }

    #[test]
    fn publishes_complete_files_bounds_the_cache_and_evicts_oldest_first() {
        let temp = tempfile::tempdir().unwrap();
        let cache = RecordingCache {
            root: temp.path().into(),
            max_bytes: 8,
        };
        let write = |id: &str, data: &[u8]| {
            cache.store_inline(Some(id), "memo.wav", &STANDARD.encode(data))
        };
        let old = write("old", b"1234").unwrap();
        fs::File::open(&old)
            .unwrap()
            .set_modified(std::time::UNIX_EPOCH)
            .unwrap();
        let keep = write("keep", b"keep").unwrap();
        let fresh = write("fresh", b"more").unwrap();
        assert!(!old.exists());
        assert!(keep.is_file() && fresh.is_file());
        assert!(write("oversized", b"123456789").is_err());
        assert_eq!(
            fs::read_dir(temp.path())
                .unwrap()
                .flatten()
                .filter(|e| e.file_name() != ".cache-lock")
                .filter_map(|e| e.metadata().ok().filter(|m| m.is_file()))
                .map(|m| m.len())
                .sum::<u64>(),
            8
        );
        assert_eq!(fs::read_dir(temp.path().join(".stage")).unwrap().count(), 0);
    }

    #[test]
    fn attachment_ids_and_filenames_cannot_select_an_outside_cache_file() {
        let temp = tempfile::tempdir().unwrap();
        let cache = RecordingCache::new(temp.path().into());
        let path = cache.path("../escape", "../s.wav");
        assert_eq!(path.parent(), Some(temp.path()));
        assert_eq!(path.extension().unwrap(), "wav");
    }
}
