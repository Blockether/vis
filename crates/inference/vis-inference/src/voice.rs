use crate::{
    env_path, nonce,
    speech::{mono, wav},
};
use serde_json::{Value, json};
use std::{
    fs, io,
    path::{Path, PathBuf},
};
use vis_gateway_core::ports::VoiceClip;

#[derive(Debug)]
pub(crate) struct Voices(PathBuf);

impl Voices {
    pub(crate) fn new(home: &Path) -> Self {
        Self(env_path("VIS_VOICES_DIR").unwrap_or_else(|| home.join("voices")))
    }

    pub(crate) fn clip(&self, id: &str) -> Option<PathBuf> {
        if id.is_empty()
            || id.len() > 48
            || !id
                .bytes()
                .all(|c| c.is_ascii_lowercase() || c.is_ascii_digit() || c == b'-')
        {
            return None;
        }
        let path = self.0.join(format!("{id}.wav"));
        path.is_file().then_some(path)
    }

    fn meta_path(&self, id: &str) -> PathBuf {
        self.0.join(format!("{id}.json"))
    }

    fn stored(&self, id: &str) -> Value {
        fs::read(self.meta_path(id))
            .ok()
            .and_then(|b| serde_json::from_slice::<Value>(&b).ok())
            .filter(Value::is_object)
            .unwrap_or_else(|| json!({"id":id, "label":id}))
    }

    pub(crate) fn public(&self, id: &str) -> Option<Value> {
        self.clip(id)?;
        let stored = self.stored(id);
        let mut row =
            json!({"id":id, "label":stored["label"].as_str().unwrap_or(id), "is_imported":true});
        for (src, dst) in [("language", "language"), ("clip_text", "clip_text")] {
            if let Some(value) = stored[src].as_str() {
                row[dst] = json!(value);
            }
        }
        Some(row)
    }

    pub(crate) fn all(&self) -> Vec<Value> {
        let Ok(entries) = fs::read_dir(&self.0) else {
            return Vec::new();
        };
        let mut rows: Vec<_> = entries
            .flatten()
            .filter_map(|file| {
                let name = file.file_name();
                self.public(name.to_str()?.strip_suffix(".wav")?)
            })
            .collect();
        rows.sort_by(|a, b| a["id"].as_str().cmp(&b["id"].as_str()));
        rows
    }

    pub(crate) fn import(&self, clip: VoiceClip) -> Result<Value, String> {
        let label = clip.name.as_deref().map(str::trim).unwrap_or("voice");
        let id = slug(label).ok_or("A voice needs a name with a letter or a digit in it")?;
        if clip.bytes.len() > 32 * 1024 * 1024 {
            return Err("The reference clip is too large".into());
        }
        let (rate, mut samples) =
            mono(&clip.bytes).ok_or("The WAV must contain 16-bit PCM samples")?;
        samples.truncate(rate as usize * 30);
        if samples.len() < rate as usize {
            return Err("The recording is too short to imitate a voice".into());
        }
        let audio = wav(rate, &samples)?;
        let seconds = (10.0 * samples.len() as f64 / f64::from(rate)).round() / 10.0;
        let mut row = json!({"id":id, "label":label, "sample_rate":rate, "seconds":seconds});
        for (key, value) in [("language", clip.language), ("clip_text", clip.text)] {
            if let Some(text) = value.as_deref().map(str::trim).filter(|s| !s.is_empty()) {
                row[key] = json!(text);
            }
        }
        fs::create_dir_all(&self.0)
            .and_then(|()| write_atomic(&self.meta_path(&id), row.to_string().as_bytes()))
            .and_then(|()| write_atomic(&self.0.join(format!("{id}.wav")), &audio.bytes))
            .map_err(|_| "Cannot save the imported voice")?;
        self.public(&id)
            .ok_or_else(|| "Cannot read the imported voice".into())
    }

    pub(crate) fn update(&self, id: &str, changes: &Value) -> Result<Option<Value>, String> {
        if self.clip(id).is_none() {
            return Ok(None);
        }
        let mut row = self.stored(id);
        for (from, to) in [
            ("name", "label"),
            ("language", "language"),
            ("text", "clip_text"),
        ] {
            if let Some(value) = changes.get(from) {
                if let Some(text) = value.as_str().map(str::trim).filter(|s| !s.is_empty()) {
                    row[to] = json!(text);
                } else {
                    row.as_object_mut().expect("voice row").remove(to);
                }
            }
        }
        write_atomic(&self.meta_path(id), row.to_string().as_bytes())
            .map_err(|_| "Cannot save the imported voice")?;
        Ok(self.public(id))
    }

    pub(crate) fn forget(&self, id: &str) -> Result<bool, String> {
        let Some(path) = self.clip(id) else {
            return Ok(false);
        };
        fs::remove_file(path).map_err(|_| "Cannot remove the imported voice")?;
        let _ = fs::remove_file(self.meta_path(id));
        Ok(true)
    }
}

pub(crate) fn write_atomic(path: &Path, bytes: &[u8]) -> io::Result<()> {
    let pending = path.with_file_name(format!(".voice-{}", nonce()?));
    let result = fs::write(&pending, bytes).and_then(|()| fs::rename(&pending, path));
    let _ = fs::remove_file(pending);
    result
}

fn slug(label: &str) -> Option<String> {
    let label = label.to_lowercase();
    let id = label
        .split(|c: char| !c.is_ascii_alphanumeric())
        .filter(|part| !part.is_empty())
        .collect::<Vec<_>>()
        .join("-");
    (!id.is_empty()).then(|| id[..id.len().min(48)].to_owned())
}
