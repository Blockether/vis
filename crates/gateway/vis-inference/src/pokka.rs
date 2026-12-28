//! Pokka in the Vis engine: one model speaks many languages, each with its own voice.

use crate::{
    catalog::{Asset, Voice},
    live_language::detect,
    speech::{Worker, wav_with},
};
use pokka_core::{
    PokkaFrontend, SilenceStopMonitor, apply_edge_fade, default_chunk_max_steps,
    safetensors::SafeTensors, short_chunk_silence_samples, trim_chunk_silence,
};
use std::{
    collections::HashMap,
    fmt, fs,
    path::{Path, PathBuf},
};
use vis_contract::voice::SpeechVoice;
use vis_gateway_core::ports::{Audio, SpeechWork};
use vis_inference_c::{
    Model,
    speaker::{SPEECH_RATE, Speaker, VOICE_WIDTH},
};

pub(crate) const ENGINE: &str = "pokka-local";
pub(crate) const ASSET: &str = "pokka-q8";
pub(crate) const RATE: u32 = SPEECH_RATE;
const MODEL: &str = "pokka.q8.tstt";
/// The model reads slowly. This tempo sounds like a person who talks.
const TEMPO: f64 = 1.1;
/// The model learned single sentences up to this length.
const MAX_TOKENS: usize = 280;
/// 120 ms between sentences.
const PAUSE: usize = 2_880;
/// 5 ms.
const FADE: usize = 120;
const SEED: u32 = 470;
const TAKES: u32 = 3;
const DEFAULT_LANGUAGE: &str = "en";
/// A shorter sentence is not enough proof that the language changed.
const SWITCH_LETTERS: usize = 20;

/// The open model.
pub(crate) struct Pokka {
    speaker: Speaker,
    frontend: PokkaFrontend,
    dir: PathBuf,
    /// The voices that spoke since the model opened.
    voices: HashMap<String, Vec<f32>>,
}

impl fmt::Debug for Pokka {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("Pokka")
    }
}

impl Pokka {
    fn open(dir: &Path) -> Result<Self, String> {
        const FAILED: &str = "Cannot open the Pokka model";
        let model = Model::open(&dir.join(MODEL)).map_err(|_| FAILED)?;
        Ok(Self {
            speaker: Speaker::new(&model, crate::asr::threads::full()).map_err(|_| FAILED)?,
            frontend: PokkaFrontend::from_bundle_dir(dir).map_err(|_| FAILED)?,
            dir: dir.to_owned(),
            voices: HashMap::new(),
        })
    }

    fn load_voice(&self, id: &str) -> Result<Vec<f32>, String> {
        let failed = || format!("Cannot read the Pokka voice {id:?}");
        let path = self.dir.join(format!("voices/presets/{id}.safetensors"));
        let bytes = fs::read(path).map_err(|_| failed())?;
        let (shape, latents) = SafeTensors::parse(&bytes)
            .and_then(|file| file.load_f32("voice_latents"))
            .map_err(|_| failed())?;
        match shape.as_slice() {
            [frames, VOICE_WIDTH] if *frames > 0 => Ok(latents),
            _ => Err(failed()),
        }
    }

    /// Speak one sentence. `cancelled` ends it early.
    fn say(
        &mut self,
        voice: &str,
        language: &str,
        text: &str,
        seed: u32,
        cancelled: &dyn Fn() -> bool,
    ) -> Result<Vec<f32>, String> {
        if !self.voices.contains_key(voice) {
            let latents = self.load_voice(voice)?;
            self.voices.insert(voice.to_owned(), latents);
        }
        let tokens = self.frontend.encode(language, text, None);
        let expected = expected_samples(language, &self.frontend.normalize(language, text, None));
        // Some takes stop after a word or go on with invented sounds. Another seed repairs them.
        let mut best: Option<(usize, Vec<f32>)> = None;
        for take in 0..TAKES {
            let pcm = self.take(&tokens, voice, text, seed.wrapping_add(take), cancelled)?;
            if cancelled() {
                return Ok(Vec::new());
            }
            let miss = expected.start().saturating_sub(pcm.len())
                + pcm.len().saturating_sub(*expected.end());
            if best.as_ref().is_none_or(|(least, _)| miss < *least) {
                best = Some((miss, pcm));
            }
            if miss == 0 {
                break;
            }
        }
        let mut pcm = crate::tempo::faster(best.map(|(_, pcm)| pcm).unwrap_or_default(), TEMPO);
        apply_edge_fade(&mut pcm, FADE);
        Ok(pcm)
    }

    fn take(
        &mut self,
        tokens: &[u32],
        voice: &str,
        text: &str,
        seed: u32,
        cancelled: &dyn Fn() -> bool,
    ) -> Result<Vec<f32>, String> {
        let latents = self.voices.get(voice).ok_or("The speech worker failed")?;
        let steps = default_chunk_max_steps(tokens.len());
        // A short sentence can miss its end and go on with invented words.
        let mut end = short_chunk_silence_samples(text, tokens.len()).map(SilenceStopMonitor::new);
        let mut pcm = Vec::new();
        self.speaker
            .say(tokens, latents, u64::from(seed), steps, |part| {
                if let Some(keep) = end.as_mut().and_then(|end| end.check(part)) {
                    pcm.extend_from_slice(&part[..keep]);
                    return false;
                }
                pcm.extend_from_slice(part);
                !cancelled()
            })
            .map_err(|_| "Pokka cannot speak this text")?;
        Ok(crate::tempo::shorter_pauses(&trim_chunk_silence(&pcm)))
    }
}

/// The length that speech of `text` can have. The limits are wide: they find failed takes only.
fn expected_samples(language: &str, text: &str) -> std::ops::RangeInclusive<usize> {
    let letters = text.chars().filter(|c| c.is_alphanumeric()).count();
    if letters < 10 {
        return 0..=usize::MAX;
    }
    let rate = RATE as usize;
    // One sign of these languages is a syllable.
    let slowest = if matches!(language, "zh" | "yue" | "ko") {
        3
    } else {
        9
    };
    letters * rate / 25..=letters * rate / slowest + rate
}

/// Text in one language.
#[derive(Debug, PartialEq, Eq)]
struct Run {
    language: String,
    text: String,
}

/// Split `text` where its language changes. A name or a term of another language changes nothing.
fn runs(text: &str, base: &str, speaks: &dyn Fn(&str) -> bool) -> Vec<Run> {
    let mut runs: Vec<Run> = Vec::new();
    for sentence in crate::tts::sentences(text) {
        let letters = sentence.chars().filter(|c| c.is_alphabetic()).count();
        let language = (letters >= SWITCH_LETTERS)
            .then(|| detect(sentence))
            .flatten()
            .filter(|code| speaks(code))
            .unwrap_or_else(|| base.to_owned());
        match runs.last_mut() {
            // The model reads each line on its own, and a short greeting alone fails often.
            // Only a line without an end mark, such as a heading, stays a line.
            Some(run) if run.language == language => {
                let is_ended = run.text.ends_with(['.', '!', '?', '…']);
                run.text.push(if is_ended { ' ' } else { '\n' });
                run.text.push_str(sentence);
            }
            _ => runs.push(Run {
                language,
                text: sentence.to_owned(),
            }),
        }
    }
    runs
}

/// What a voice says when a person tries it.
fn sample_text(language: &str) -> &'static str {
    match language {
        "ar" => "مرحبا! هكذا يبدو صوتي عندما أقرأ لك.",
        "bn" => "নমস্কার! আমি যখন পড়ি, আমার কণ্ঠ এমন শোনায়।",
        "cs" => "Dobrý den! Takhle zní můj hlas, když vám čtu.",
        "de" => "Hallo! So klingt meine Stimme, wenn ich dir etwas vorlese.",
        "es" => "¡Hola! Así suena mi voz cuando te leo un texto.",
        "fa" => "سلام! صدای من وقتی برایتان می‌خوانم این‌طور است.",
        "fr" => "Bonjour ! Voici ma voix quand je vous lis un texte.",
        "hi" => "नमस्ते! जब मैं पढ़ता हूँ, मेरी आवाज़ ऐसी लगती है।",
        "id" => "Halo! Beginilah suara saya saat membaca untuk Anda.",
        "it" => "Ciao! Ecco la mia voce quando ti leggo un testo.",
        "ko" => "안녕하세요! 제가 글을 읽을 때 목소리는 이렇습니다.",
        "nl" => "Hallo! Zo klinkt mijn stem als ik je iets voorlees.",
        "pl" => "Cześć! Tak brzmi mój głos, kiedy czytam ci tekst.",
        "pt" => "Olá! É assim que soa a minha voz quando leio um texto.",
        "ru" => "Привет! Так звучит мой голос, когда я читаю текст.",
        "sv" => "Hej! Så här låter min röst när jag läser för dig.",
        "th" => "สวัสดี นี่คือเสียงของฉันเวลาอ่านให้คุณฟัง",
        "tr" => "Merhaba! Size bir metin okurken sesim böyle çıkıyor.",
        "uk" => "Привіт! Так звучить мій голос, коли я читаю текст.",
        "ur" => "سلام! جب میں پڑھتا ہوں تو میری آواز ایسی لگتی ہے۔",
        "vi" => "Xin chào! Đây là giọng của tôi khi đọc cho bạn nghe.",
        "yue" => "你好！我讀嘢畀你聽嗰陣，把聲就係咁樣。",
        "zh" => "你好！这就是我为你朗读时的声音。",
        _ => "Hi! This is how I sound when I read a text to you.",
    }
}

/// `pt-br` and `pt` name the same language.
fn primary(tag: &str) -> &str {
    tag.split(['-', '_']).next().unwrap_or(tag)
}

impl Worker {
    pub(crate) fn required(&self, engine: &str, _id: Option<&str>) -> Result<Vec<&Asset>, String> {
        if engine == ENGINE {
            Ok(vec![self.assets.entry(ASSET)])
        } else {
            self.assets.required(engine)
        }
    }

    fn pokka_presets(&self) -> &[Voice] {
        &self.assets.entry(ASSET).voices
    }

    fn pokka_ready(&self) -> bool {
        self.assets.installed(self.assets.entry(ASSET))
    }

    fn speaks(&self, language: &str) -> bool {
        self.pokka_presets()
            .iter()
            .any(|voice| voice.language == language)
    }

    /// The wanted voice for its own language. Another language gets its own voice.
    fn voice_for<'a>(
        &'a self,
        language: &str,
        wanted: Option<&'a Voice>,
    ) -> Result<&'a str, String> {
        if let Some(voice) = wanted.filter(|voice| voice.language == language) {
            return Ok(&voice.id);
        }
        self.pokka_presets()
            .iter()
            .find(|voice| voice.language == language)
            .map(|voice| voice.id.as_str())
            .ok_or_else(|| format!("Pokka has no voice for {language:?}"))
    }

    /// The main language of a text. A text without evidence keeps the language of the last one.
    fn main_language(&self, text: &str, named: Option<&str>) -> String {
        let known = named
            .map(|tag| primary(tag).to_owned())
            .filter(|code| self.speaks(code))
            .or_else(|| detect(text).filter(|code| self.speaks(code)));
        let Ok(mut last) = self.spoken.lock() else {
            return known.unwrap_or_else(|| DEFAULT_LANGUAGE.to_owned());
        };
        match known {
            Some(code) => {
                last.replace(code.clone());
                code
            }
            None => last.clone().unwrap_or_else(|| DEFAULT_LANGUAGE.to_owned()),
        }
    }

    pub(crate) fn pokka_voices(&self) -> Vec<SpeechVoice> {
        let model = self.assets.state(&[self.assets.entry(ASSET)], false);
        let is_ready = self.pokka_ready();
        self.pokka_presets()
            .iter()
            .map(|voice| {
                let is_spoken = self.pokka_sample_path(&voice.id).is_file();
                SpeechVoice {
                    language: Some(voice.language.clone()),
                    gender: voice.gender,
                    is_sample_ready: is_spoken.then_some(true),
                    is_sample_preparable: (!is_spoken && is_ready).then_some(true),
                    model: Some(model.clone()),
                    ..SpeechVoice::new(voice.id.clone(), voice.label.clone())
                }
            })
            .collect()
    }

    /// Speak `text`, one sentence after the other. `sink` returns false to stop.
    pub(crate) fn pokka_speak(
        &self,
        work: &SpeechWork,
        cancelled: &dyn Fn() -> bool,
        sink: &mut dyn FnMut(&str, &[f32]) -> bool,
    ) -> Result<(), String> {
        let wanted = match work.voice.as_deref() {
            Some(id) => Some(
                self.pokka_presets()
                    .iter()
                    .find(|voice| voice.id == id)
                    .ok_or_else(|| format!("No Pokka voice named {id:?}"))?,
            ),
            None => None,
        };
        let base = self.main_language(&work.text, work.language.as_deref());
        let seed = work.seed.unwrap_or(SEED);
        for run in runs(&work.text, &base, &|code| self.speaks(code)) {
            let voice = self.voice_for(&run.language, wanted)?;
            let spelling = self.lexicon.spelling(&run.text);
            let parts = self.with_pokka(|pokka| {
                Ok(pokka
                    .frontend
                    .split_text_for_tts(&spelling, &run.language, None, MAX_TOKENS))
            })?;
            for (part, _) in parts {
                if cancelled() {
                    return Ok(());
                }
                let mut pcm = self
                    .with_pokka(|pokka| pokka.say(voice, &run.language, &part, seed, cancelled))?;
                if cancelled() {
                    return Ok(());
                }
                pcm.resize(pcm.len() + PAUSE, 0.0);
                if !sink(&part, &pcm) {
                    return Ok(());
                }
            }
        }
        Ok(())
    }

    pub(crate) fn pokka_synthesize(&self, work: &SpeechWork) -> Result<(u32, Audio), String> {
        let mut samples = Vec::new();
        self.pokka_speak(work, &|| false, &mut |_, pcm| {
            samples.extend_from_slice(pcm);
            true
        })?;
        if samples.is_empty() {
            return Err("The text has no words to speak".into());
        }
        self.listen_back(&work.text, &samples, RATE);
        Ok((RATE, wave(&samples)?))
    }

    pub(crate) fn with_pokka<T>(
        &self,
        run: impl FnOnce(&mut Pokka) -> Result<T, String>,
    ) -> Result<T, String> {
        if !self.pokka_ready() {
            return Err("The Pokka model is not installed".into());
        }
        let mut slot = self.pokka.lock().map_err(|_| "The speech worker failed")?;
        if slot.is_none() {
            let pokka = Pokka::open(&self.assets.dir(self.assets.entry(ASSET)))?;
            *slot = Some((pokka, std::time::Instant::now()));
        }
        let (pokka, used) = slot.as_mut().ok_or("The speech worker failed")?;
        let result = run(pokka);
        *used = std::time::Instant::now();
        result
    }

    fn pokka_sample_path(&self, id: &str) -> std::path::PathBuf {
        self.assets.spoken_sample("pokka", &format!("{id}.wav"))
    }

    pub(crate) fn pokka_sample(&self, id: &str) -> Result<Option<Audio>, String> {
        let Some(voice) = self.pokka_presets().iter().find(|voice| voice.id == id) else {
            return Ok(None);
        };
        let path = self.pokka_sample_path(id);
        if path.is_file() {
            let bytes = fs::read(path).map_err(|_| "Cannot read the Pokka sample")?;
            return Ok(Some(Audio {
                bytes,
                media_type: Some("audio/wav".into()),
            }));
        }
        if !self.pokka_ready() {
            return Ok(None);
        }
        let mut samples = self.with_pokka(|pokka| {
            let text = sample_text(&voice.language);
            pokka.say(id, &voice.language, text, SEED, &|| false)
        })?;
        let peak = samples.iter().fold(0.0_f32, |peak, n| peak.max(n.abs()));
        if peak >= 1.0e-6 {
            samples.iter_mut().for_each(|n| *n *= 0.7 / peak);
        }
        let audio = wave(&samples)?;
        fs::create_dir_all(path.parent().ok_or("Cannot save the Pokka sample")?)
            .and_then(|()| crate::assets::write_atomic(&path, &audio.bytes))
            .map_err(|_| "Cannot save the Pokka sample")?;
        Ok(Some(audio))
    }
}

fn wave(samples: &[f32]) -> Result<Audio, String> {
    wav_with(RATE, samples, |n| {
        (0.5 + 32767.0 * f64::from(n.clamp(-1.0, 1.0))).floor() as i16
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    fn languages(text: &str, base: &str) -> Vec<String> {
        runs(text, base, &|code| ["en", "pl", "de"].contains(&code))
            .into_iter()
            .map(|run| run.language)
            .collect()
    }

    #[test]
    fn a_sentence_in_another_language_gets_its_own_run() {
        let text = "Znalazłem błąd w ustawieniach głosu i już go naprawiłem. \
                    The voice settings screen now shows the right language for everyone.";
        assert_eq!(languages(text, "pl"), ["pl", "en"]);
    }

    #[test]
    fn a_sentence_with_foreign_terms_keeps_the_voice() {
        for text in [
            "Zrobiłem commit i push na branch main, a pipeline w GitHub Actions jeszcze trwa.",
            "Plik SessionScreen.tsx renderuje teraz komponent LiveVoicePanel w trybie dark.",
            "Uruchomiłem cargo test i wszystkie testy przeszły bez błędów.",
        ] {
            assert_eq!(languages(text, "pl"), ["pl"], "{text}");
        }
    }

    #[test]
    fn a_greeting_stays_in_the_line_of_the_next_sentence() {
        let text = |text: &str| runs(text, "pl", &|code| code == "pl").remove(0).text;
        assert_eq!(text("Cześć! Testy przeszły."), "Cześć! Testy przeszły.");
        assert_eq!(text("Wyniki\nTesty przeszły."), "Wyniki\nTesty przeszły.");
    }

    #[test]
    fn a_short_term_or_an_unknown_language_keeps_the_voice() {
        assert_eq!(
            languages("Uruchomiłem testy. Pull request. Gotowe.", "pl"),
            ["pl"]
        );
        let japanese = "これは日本語で書かれたとても長い文章なので、声は変わりません。";
        assert_eq!(languages(japanese, "en"), ["en"]);
    }

    #[test]
    fn every_language_has_a_voice_and_its_own_sample() {
        let manifest = crate::catalog::speech();
        let pokka = manifest.iter().find(|asset| asset.id == ASSET).unwrap();
        for voice in &pokka.voices {
            let is_english = voice.language == "en";
            let is_fallback = sample_text(&voice.language) == sample_text("en");
            assert_eq!(is_english, is_fallback, "{}", voice.id);
        }
    }

    #[test]
    fn a_failed_take_has_the_wrong_length() {
        let seconds = |language: &str, seconds: f64| {
            expected_samples(language, sample_text(language))
                .contains(&((seconds * f64::from(RATE)) as usize))
        };
        for (language, length) in [
            ("cs", 2.9),
            ("hi", 4.1),
            ("pl", 3.1),
            ("zh", 3.2),
            ("ko", 4.4),
        ] {
            assert!(seconds(language, length), "{language}");
            assert!(!seconds(language, 0.5), "{language}");
        }
        assert!(!seconds("cs", 6.0));
        assert!(expected_samples("en", "Yes.").contains(&12_000));
    }

    /// Speak every language with the installed model and keep the waves for a listener.
    #[test]
    fn offline_pokka_speaks_every_language() {
        if std::env::var("VIS_INFERENCE_TEST_LIVE_POKKA").as_deref() != Ok("1") {
            return;
        }
        let home = crate::env_path("VIS_INFERENCE_TEST_HOME").unwrap();
        let out = crate::env_path("VIS_INFERENCE_TEST_OUT").unwrap();
        let port = crate::NativeInference::open(&home);
        let mixed = "Cześć! Testy przeszły, a zmiana jest już na głównej gałęzi. \
                     The voice settings screen now shows the right language for everyone. \
                     Czy mam teraz naprawić drugi błąd?";
        let mut lines = vec![("mixed".to_owned(), mixed.to_owned())];
        for voice in port.work.pokka_presets() {
            if !lines.iter().any(|(name, _)| *name == voice.language) {
                let text = sample_text(&voice.language);
                lines.push((voice.language.clone(), text.to_owned()));
            }
        }
        for (name, text) in lines {
            let started = std::time::Instant::now();
            let work = SpeechWork {
                engine: ENGINE.into(),
                voice: None,
                text: text.clone(),
                seed: None,
                language: None,
            };
            let base = port.work.main_language(&text, None);
            let (_, audio) = port.work.pokka_synthesize(&work).unwrap();
            let seconds = audio.bytes.len() as f64 / 2.0 / f64::from(RATE);
            println!(
                "{name} {base} {seconds:.1} {:.1}",
                started.elapsed().as_secs_f64()
            );
            fs::write(out.join(format!("{name}.wav")), &audio.bytes).unwrap();
            // A lost part makes a wave too short. A long pause makes it too long.
            assert!(
                name == "mixed" || (2.0..5.5).contains(&seconds),
                "{name}: {seconds:.1} s"
            );
        }
    }
}
