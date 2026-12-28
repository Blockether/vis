//! Local speech engines: synthesize a line, transcribe audio, and keep voices.
//!
//! The gateway prepares the model, runs the job and waits for it. A call gives the
//! options that the contract's `speech` service names; an absent option keeps the
//! engine default.

use std::time::Duration;

use serde::{Deserialize, Serialize, Serializer};
use serde_json::{Value, json};

use crate::{CallContext, Error, Result, base64};

/// The options of one speech call. Build it with [`Speech::speak`] and its setters.
#[derive(Clone, Debug, Default, Serialize)]
pub struct Speak {
    #[serde(skip_serializing_if = "Option::is_none")]
    engine: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none", serialize_with = "seconds")]
    timeout: Option<Duration>,
    #[serde(skip_serializing_if = "Option::is_none")]
    voice: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    seed: Option<u32>,
    #[serde(skip_serializing_if = "Option::is_none")]
    language: Option<String>,
    text: String,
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

    /// Use this engine, for example `pokka-local`.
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
}

/// Audio to transcribe. Build it with [`Speech::transcribe`] and its setters.
#[derive(Clone, Debug, Serialize)]
pub struct Transcribe {
    #[serde(skip_serializing_if = "Option::is_none")]
    engine: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none", serialize_with = "seconds")]
    timeout: Option<Duration>,
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    preserve_audio: bool,
    #[serde(rename = "base64", serialize_with = "encoded")]
    wav: Vec<u8>,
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
}

/// A voice to clone from a recording.
#[derive(Clone, Debug, Default, Serialize)]
pub struct AddVoice {
    #[serde(skip_serializing_if = "Option::is_none")]
    engine: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none", serialize_with = "seconds")]
    timeout: Option<Duration>,
    name: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    language: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    transcript: Option<String>,
    #[serde(rename = "base64", serialize_with = "encoded")]
    recording: Vec<u8>,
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
}

/// The new language of a voice. The wire carries null to forget it.
#[derive(Clone, Debug, Serialize)]
#[serde(untagged)]
enum SpokenLanguage {
    Set(String),
    Forget,
}

/// The changes of one voice. Build it with [`Speech::update_voice`] and its setters.
#[derive(Clone, Debug, Default, Serialize)]
pub struct UpdateVoice {
    #[serde(skip_serializing_if = "Option::is_none")]
    engine: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none", serialize_with = "seconds")]
    timeout: Option<Duration>,
    voice_id: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    name: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    language: Option<SpokenLanguage>,
    #[serde(skip_serializing_if = "Option::is_none")]
    transcript: Option<String>,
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
        self.language = Some(SpokenLanguage::Set(language.into()));
        self
    }

    /// Forget the language of the voice. The wire carries null.
    #[must_use]
    pub fn forget_language(mut self) -> Self {
        self.language = Some(SpokenLanguage::Forget);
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

#[derive(Serialize)]
struct Voices<'a> {
    #[serde(skip_serializing_if = "Option::is_none")]
    engine: Option<&'a str>,
}

#[derive(Serialize)]
struct RemoveVoice<'a> {
    #[serde(skip_serializing_if = "Option::is_none")]
    engine: Option<&'a str>,
    voice_id: &'a str,
}

/// The answer to `speak`.
#[derive(Deserialize)]
struct Spoken {
    base64: String,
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
        let value = self.call("voices", Voices { engine }).await?;
        serde_json::from_value(value).map_err(|_| Error::InvalidResult)
    }

    /// Speak text.
    pub async fn speak(&self, speak: Speak) -> Result<Audio> {
        let value = self.call("speak", speak).await?;
        let spoken: Spoken = serde_json::from_value(value).map_err(|_| Error::InvalidResult)?;
        base64::decode(&spoken.base64)
            .map(|bytes| Audio { bytes })
            .ok_or(Error::InvalidResult)
    }

    /// Transcribe WAV audio.
    pub async fn transcribe(&self, transcribe: Transcribe) -> Result<Transcription> {
        let value = self.call("transcribe", transcribe).await?;
        serde_json::from_value(value).map_err(|_| Error::InvalidResult)
    }

    /// Clone a voice from a recording.
    pub async fn add_voice(&self, voice: AddVoice) -> Result<Voice> {
        let value = self.call("add-voice", voice).await?;
        serde_json::from_value(value).map_err(|_| Error::InvalidResult)
    }

    /// Change a cloned voice.
    pub async fn update_voice(&self, voice: UpdateVoice) -> Result<Voice> {
        let value = self.call("update-voice", voice).await?;
        serde_json::from_value(value).map_err(|_| Error::InvalidResult)
    }

    /// Delete a cloned voice. False means that the engine had no such voice.
    pub async fn remove_voice(&self, voice_id: &str, engine: Option<&str>) -> Result<bool> {
        let voice = RemoveVoice { engine, voice_id };
        let value = self.call("remove-voice", voice).await?;
        value.as_bool().ok_or(Error::InvalidResult)
    }

    async fn call(&self, op: &str, options: impl Serialize) -> Result<Value> {
        self.cx.host_call("speech", json!((op, options))).await
    }
}

/// Wire a time limit as seconds.
#[expect(clippy::ref_option, reason = "serde gives a reference to the field")]
fn seconds<S: Serializer>(
    timeout: &Option<Duration>,
    to: S,
) -> std::result::Result<S::Ok, S::Error> {
    timeout.map(|timeout| timeout.as_secs_f64()).serialize(to)
}

/// Wire bytes as base64.
fn encoded<S: Serializer>(bytes: &[u8], to: S) -> std::result::Result<S::Ok, S::Error> {
    to.serialize_str(&base64::encode(bytes))
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The wire text of the options.
    fn sent(options: impl Serialize) -> String {
        json!(options).to_string()
    }

    #[test]
    fn an_update_keeps_language_changes_on_the_wire() {
        let set = UpdateVoice::new("ada").language("pl");
        assert_eq!(sent(set), r#"{"voice_id":"ada","language":"pl"}"#);
        let forgot = UpdateVoice::new("ada").language("pl").forget_language();
        assert_eq!(sent(forgot), r#"{"voice_id":"ada","language":null}"#);
        let untouched = UpdateVoice::new("ada").name("Ada").transcript("Hi.");
        assert_eq!(
            sent(untouched),
            r#"{"voice_id":"ada","name":"Ada","transcript":"Hi."}"#
        );
    }

    #[test]
    fn the_options_keep_their_wire_form() {
        let speak = Speak::new("Hi.").engine("pokka-local").voice("ada");
        let speak = speak.seed(7).language("pl");
        assert_eq!(
            sent(speak.timeout(Duration::from_millis(1500))),
            r#"{"engine":"pokka-local","timeout":1.5,"voice":"ada","seed":7,"language":"pl","text":"Hi."}"#
        );
        assert_eq!(sent(Speak::new("Hi.")), r#"{"text":"Hi."}"#);
        assert_eq!(sent(Transcribe::new("hi")), r#"{"base64":"aGk="}"#);
        let kept = Transcribe::new("hi").preserve_audio();
        assert_eq!(sent(kept), r#"{"preserve_audio":true,"base64":"aGk="}"#);
        let voice = AddVoice::new("hi", "Ada").language("pl").transcript("Hi.");
        assert_eq!(
            sent(voice.timeout(Duration::from_secs(2))),
            r#"{"timeout":2.0,"name":"Ada","language":"pl","transcript":"Hi.","base64":"aGk="}"#
        );
    }
}
