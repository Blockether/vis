//! Local speech engines: synthesize a line, transcribe audio, and keep voices.
//!
//! The gateway prepares the model, runs the job and waits for it. A call gives the
//! options that the contract's `speech` service names; an absent option keeps the
//! engine default.

use std::time::Duration;

use serde::Deserialize;
use serde_json::{Map, Value, json};

use crate::{CallContext, Error, Result, base64};

/// The options of one speech call. Build it with [`Speech::speak`] and its setters.
#[derive(Clone, Debug, Default)]
pub struct Speak {
    text: String,
    engine: Option<String>,
    voice: Option<String>,
    seed: Option<u32>,
    language: Option<String>,
    timeout: Option<Duration>,
}

impl Speak {
    /// Speak this text.
    #[must_use]
    pub fn new(text: impl Into<String>) -> Self {
        Self {
            text: text.into(),
            ..Self::default()
        }
    }

    /// Use this engine, for example `supertonic-local`.
    #[must_use]
    pub fn engine(mut self, engine: impl Into<String>) -> Self {
        self.engine = Some(engine.into());
        self
    }

    /// Use this voice of the engine.
    #[must_use]
    pub fn voice(mut self, voice: impl Into<String>) -> Self {
        self.voice = Some(voice.into());
        self
    }

    /// Fix the sampler seed, so the same text gives the same audio.
    #[must_use]
    pub fn seed(mut self, seed: u32) -> Self {
        self.seed = Some(seed);
        self
    }

    /// Say the text in this language: lowercase BCP 47 such as `pl`, or `auto`.
    #[must_use]
    pub fn language(mut self, language: impl Into<String>) -> Self {
        self.language = Some(language.into());
        self
    }

    /// Wait at most this long for the audio. The gateway waits 600 seconds by default.
    #[must_use]
    pub fn timeout(mut self, timeout: Duration) -> Self {
        self.timeout = Some(timeout);
        self
    }

    fn options(self) -> Map<String, Value> {
        let mut options = options(self.engine, self.timeout);
        insert(&mut options, "voice", self.voice);
        insert(&mut options, "seed", self.seed.map(Value::from));
        insert(&mut options, "language", self.language);
        options.insert("text".into(), Value::String(self.text));
        options
    }
}

/// Audio to transcribe. Build it with [`Speech::transcribe`] and its setters.
#[derive(Clone, Debug)]
pub struct Transcribe {
    preserve_audio: bool,
    wav: Vec<u8>,
    engine: Option<String>,
    timeout: Option<Duration>,
}

impl Transcribe {
    /// Transcribe this WAV audio.
    #[must_use]
    pub fn new(wav: impl Into<Vec<u8>>) -> Self {
        Self {
            wav: wav.into(),
            preserve_audio: false,
            engine: None,
            timeout: None,
        }
    }

    /// Decode the whole recording for quality checks, still reporting speech intervals.
    #[must_use]
    pub fn preserve_audio(mut self) -> Self {
        self.preserve_audio = true;
        self
    }

    /// Hear the audio with this engine, for example `gigaam-local`.
    #[must_use]
    pub fn engine(mut self, engine: impl Into<String>) -> Self {
        self.engine = Some(engine.into());
        self
    }

    /// Wait at most this long for the text. The gateway waits 600 seconds by default.
    #[must_use]
    pub fn timeout(mut self, timeout: Duration) -> Self {
        self.timeout = Some(timeout);
        self
    }

    fn options(self) -> Map<String, Value> {
        let mut options = options(self.engine, self.timeout);
        if self.preserve_audio {
            options.insert("preserve_audio".into(), Value::Bool(true));
        }
        options.insert("base64".into(), Value::String(base64::encode(&self.wav)));
        options
    }
}

/// A voice to clone from a recording.
#[derive(Clone, Debug, Default)]
pub struct AddVoice {
    recording: Vec<u8>,
    name: String,
    engine: Option<String>,
    language: Option<String>,
    transcript: Option<String>,
    timeout: Option<Duration>,
}

impl AddVoice {
    /// Clone a voice from this WAV recording, under this name.
    #[must_use]
    pub fn new(recording: impl Into<Vec<u8>>, name: impl Into<String>) -> Self {
        Self {
            recording: recording.into(),
            name: name.into(),
            ..Self::default()
        }
    }

    /// Give the voice to this engine. It must learn voices from a recording.
    #[must_use]
    pub fn engine(mut self, engine: impl Into<String>) -> Self {
        self.engine = Some(engine.into());
        self
    }

    /// Say which language the voice speaks.
    #[must_use]
    pub fn language(mut self, language: impl Into<String>) -> Self {
        self.language = Some(language.into());
        self
    }

    /// Say what the recording says. The engine clones better with it; else it transcribes the clip.
    #[must_use]
    pub fn transcript(mut self, transcript: impl Into<String>) -> Self {
        self.transcript = Some(transcript.into());
        self
    }

    /// Wait at most this long. The gateway waits 600 seconds by default.
    #[must_use]
    pub fn timeout(mut self, timeout: Duration) -> Self {
        self.timeout = Some(timeout);
        self
    }

    fn options(self) -> Map<String, Value> {
        let mut options = options(self.engine, self.timeout);
        options.insert("name".into(), Value::String(self.name));
        insert(&mut options, "language", self.language);
        insert(&mut options, "transcript", self.transcript);
        options.insert(
            "base64".into(),
            Value::String(base64::encode(&self.recording)),
        );
        options
    }
}

/// The changes of one voice. Build it with [`Speech::update_voice`] and its setters.
#[derive(Clone, Debug, Default)]
pub struct UpdateVoice {
    voice_id: String,
    engine: Option<String>,
    name: Option<String>,
    language: Option<String>,
    /// Whether the call tells the engine to forget the language: the wire carries null.
    forgets_language: bool,
    transcript: Option<String>,
    timeout: Option<Duration>,
}

impl UpdateVoice {
    /// Change the voice with this ID.
    #[must_use]
    pub fn new(voice_id: impl Into<String>) -> Self {
        Self {
            voice_id: voice_id.into(),
            ..Self::default()
        }
    }

    /// The engine that keeps the voice.
    #[must_use]
    pub fn engine(mut self, engine: impl Into<String>) -> Self {
        self.engine = Some(engine.into());
        self
    }

    /// Rename the voice.
    #[must_use]
    pub fn name(mut self, name: impl Into<String>) -> Self {
        self.name = Some(name.into());
        self
    }

    /// Set the spoken language.
    #[must_use]
    pub fn language(mut self, language: impl Into<String>) -> Self {
        self.language = Some(language.into());
        self.forgets_language = false;
        self
    }

    /// Forget the language of the voice. The wire carries null.
    #[must_use]
    pub fn forget_language(mut self) -> Self {
        self.language = None;
        self.forgets_language = true;
        self
    }

    /// Set what the recording says.
    #[must_use]
    pub fn transcript(mut self, transcript: impl Into<String>) -> Self {
        self.transcript = Some(transcript.into());
        self
    }

    /// Wait at most this long. The gateway waits 600 seconds by default.
    #[must_use]
    pub fn timeout(mut self, timeout: Duration) -> Self {
        self.timeout = Some(timeout);
        self
    }

    fn options(self) -> Map<String, Value> {
        let mut options = options(self.engine, self.timeout);
        options.insert("voice_id".into(), Value::String(self.voice_id));
        insert(&mut options, "name", self.name);
        if self.forgets_language {
            options.insert("language".into(), Value::Null);
        } else {
            insert(&mut options, "language", self.language);
        }
        insert(&mut options, "transcript", self.transcript);
        options
    }
}

/// A voice of one engine.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq)]
pub struct Voice {
    pub id: String,
    /// The name that a person reads. Engines without one repeat the ID.
    #[serde(default)]
    pub label: Option<String>,
    /// The language of the voice, when it has one.
    #[serde(default)]
    pub language: Option<String>,
    /// Whether a person cloned the voice from a recording.
    #[serde(default)]
    pub is_imported: bool,
}

impl Voice {
    /// The label, or the ID when the engine has no label.
    #[must_use]
    pub fn name(&self) -> &str {
        self.label.as_deref().unwrap_or(&self.id)
    }
}

/// Synthesized audio, as the engine wrote it: WAV for the local engines.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Audio {
    pub bytes: Vec<u8>,
}

/// Detected speech in milliseconds on the input recording, excluding the end.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, serde::Serialize)]
pub struct SpeechSpan {
    pub start_ms: u64,
    pub end_ms: u64,
}

/// What an engine heard.
#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, serde::Serialize)]
pub struct Transcription {
    pub speech_spans: Vec<SpeechSpan>,
    #[serde(default)]
    pub text: String,
}

impl CallContext {
    /// Local speech engines, on the calling session's inference.
    pub fn speech(&self) -> Speech<'_> {
        Speech { cx: self }
    }
}

/// Speech calls for one tool call. The host checks the session and the engine.
#[derive(Clone, Copy, Debug)]
pub struct Speech<'a> {
    cx: &'a CallContext,
}

impl Speech<'_> {
    /// The voices of one engine, or of the selected engine.
    pub async fn voices(&self, engine: Option<&str>) -> Result<Vec<Voice>> {
        let mut options = Map::new();
        insert(&mut options, "engine", engine.map(str::to_owned));
        let value = self.call("voices", options).await?;
        serde_json::from_value(value).map_err(|_| Error::InvalidResult)
    }

    /// Speak text.
    pub async fn speak(&self, speak: Speak) -> Result<Audio> {
        let value = self.call("speak", speak.options()).await?;
        let encoded = value
            .get("base64")
            .and_then(Value::as_str)
            .unwrap_or_default();
        base64::decode(encoded)
            .map(|bytes| Audio { bytes })
            .ok_or(Error::InvalidResult)
    }

    /// Transcribe WAV audio.
    pub async fn transcribe(&self, transcribe: Transcribe) -> Result<Transcription> {
        let value = self.call("transcribe", transcribe.options()).await?;
        serde_json::from_value(value).map_err(|_| Error::InvalidResult)
    }

    /// Clone a voice from a recording.
    pub async fn add_voice(&self, voice: AddVoice) -> Result<Voice> {
        let value = self.call("add-voice", voice.options()).await?;
        serde_json::from_value(value).map_err(|_| Error::InvalidResult)
    }

    /// Change a cloned voice.
    pub async fn update_voice(&self, voice: UpdateVoice) -> Result<Voice> {
        let value = self.call("update-voice", voice.options()).await?;
        serde_json::from_value(value).map_err(|_| Error::InvalidResult)
    }

    /// Delete a cloned voice. False means that the engine had no such voice.
    pub async fn remove_voice(&self, voice_id: &str, engine: Option<&str>) -> Result<bool> {
        let mut options = Map::new();
        insert(&mut options, "engine", engine.map(str::to_owned));
        options.insert("voice_id".into(), Value::String(voice_id.to_owned()));
        let value = self.call("remove-voice", options).await?;
        value.as_bool().ok_or(Error::InvalidResult)
    }

    async fn call(&self, op: &str, options: Map<String, Value>) -> Result<Value> {
        self.cx
            .host_call("speech", json!([op, Value::Object(options)]))
            .await
    }
}

fn options(engine: Option<String>, timeout: Option<Duration>) -> Map<String, Value> {
    let mut options = Map::new();
    insert(&mut options, "engine", engine);
    insert(
        &mut options,
        "timeout",
        timeout.map(|timeout| Value::from(timeout.as_secs_f64())),
    );
    options
}

fn insert<T: Into<Value>>(options: &mut Map<String, Value>, key: &str, value: Option<T>) {
    if let Some(value) = value {
        options.insert(key.to_owned(), value.into());
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn an_update_keeps_language_changes_on_the_wire() {
        let set = UpdateVoice::new("ada").language("pl").options();
        assert_eq!(set.get("language"), Some(&Value::String("pl".to_owned())));
        let forgot = UpdateVoice::new("ada").forget_language().options();
        assert_eq!(forgot.get("language"), Some(&Value::Null));
        let untouched = UpdateVoice::new("ada").name("Ada").options();
        assert!(!untouched.contains_key("language"));
    }
}
