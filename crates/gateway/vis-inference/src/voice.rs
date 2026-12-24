use crate::{
    env_path, nonce,
    speech::{mono, wav},
};
use serde::{Deserialize, Serialize};
use std::{
    fs, io,
    path::{Path, PathBuf},
};
use vis_contract::{
    nullable::Nullable,
    open::or_default,
    voice::{SpeechVoice, VoiceEdit},
};
use vis_gateway_core::ports::VoiceClip;

#[derive(Debug)]
pub(crate) struct Voices(PathBuf);

/// The file beside an imported clip.
#[derive(Debug, Default, Deserialize, Serialize)]
#[serde(default)]
struct Meta {
    #[serde(deserialize_with = "or_default")]
    id: String,
    #[serde(
        deserialize_with = "or_default",
        skip_serializing_if = "Option::is_none"
    )]
    label: Option<String>,
    #[serde(
        deserialize_with = "or_default",
        skip_serializing_if = "Option::is_none"
    )]
    sample_rate: Option<u32>,
    #[serde(
        deserialize_with = "or_default",
        skip_serializing_if = "Option::is_none"
    )]
    seconds: Option<f64>,
    #[serde(
        deserialize_with = "or_default",
        skip_serializing_if = "Option::is_none"
    )]
    language: Option<String>,
    #[serde(
        deserialize_with = "or_default",
        skip_serializing_if = "Option::is_none"
    )]
    clip_text: Option<String>,
}

fn filled(text: &str) -> Option<String> {
    let text = text.trim();
    (!text.is_empty()).then(|| text.to_owned())
}

/// A blank or null value removes the field.
fn change(field: &mut Option<String>, to: Nullable<String>) {
    if let Some(text) = to.given() {
        *field = text.as_deref().and_then(filled);
    }
}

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

    fn stored(&self, id: &str) -> Meta {
        fs::read(self.meta_path(id))
            .ok()
            .and_then(|b| serde_json::from_slice(&b).ok())
            .unwrap_or_else(|| Meta {
                id: id.to_owned(),
                ..Meta::default()
            })
    }

    fn save(&self, id: &str, meta: &Meta) -> io::Result<()> {
        write_atomic(&self.meta_path(id), &serde_json::to_vec(meta)?)
    }

    pub(crate) fn public(&self, id: &str) -> Option<SpeechVoice> {
        self.clip(id)?;
        let meta = self.stored(id);
        let label = meta.label.unwrap_or_else(|| id.to_owned());
        Some(SpeechVoice {
            is_imported: Some(true),
            language: meta.language,
            clip_text: meta.clip_text,
            ..SpeechVoice::new(id.to_owned(), label)
        })
    }

    pub(crate) fn all(&self) -> Vec<SpeechVoice> {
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
        rows.sort_by(|a, b| a.id.cmp(&b.id));
        rows
    }

    pub(crate) fn import(&self, clip: &VoiceClip) -> Result<SpeechVoice, String> {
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
        let meta = Meta {
            id: id.clone(),
            label: Some(label.to_owned()),
            sample_rate: Some(rate),
            seconds: Some(seconds),
            language: clip.language.as_deref().and_then(filled),
            clip_text: clip.text.as_deref().and_then(filled),
        };
        fs::create_dir_all(&self.0)
            .and_then(|()| self.save(&id, &meta))
            .and_then(|()| write_atomic(&self.0.join(format!("{id}.wav")), &audio.bytes))
            .map_err(|_| "Cannot save the imported voice")?;
        self.public(&id)
            .ok_or_else(|| "Cannot read the imported voice".into())
    }

    pub(crate) fn update(
        &self,
        id: &str,
        changes: VoiceEdit,
    ) -> Result<Option<SpeechVoice>, String> {
        if self.clip(id).is_none() {
            return Ok(None);
        }
        let mut meta = self.stored(id);
        change(&mut meta.label, changes.name);
        change(&mut meta.language, changes.language);
        change(&mut meta.clip_text, changes.text);
        self.save(id, &meta)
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
    (!id.is_empty()).then(|| id.chars().take(48).collect())
}
