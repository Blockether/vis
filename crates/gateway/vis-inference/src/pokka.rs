//! Pokka in the Vis engine: one model speaks many languages, each with its own voice.

use crate::{
    asr::threads,
    catalog::{Asset, Voice},
    live_language::detect,
    speech::{Worker, wav_with},
    speech_cores::{Need, SpeechCores, Turn},
};
use pokka_core::{
    PokkaFrontend, default_chunk_max_steps, safetensors::SafeTensors, short_chunk_silence_samples,
};
use std::{
    collections::HashMap,
    fmt, fs,
    path::{Path, PathBuf},
    sync::{
        Arc, Condvar, Mutex, MutexGuard, PoisonError,
        atomic::{AtomicBool, Ordering},
    },
    time::{Duration, Instant},
};
use vis_contract::voice::SpeechVoice;
use vis_gateway_core::ports::{Audio, SpeechWork};
use vis_inference_c::{
    Model,
    speaker::{Line, SPEECH_RATE, Speaker, VOICE_WIDTH},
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
const SEED: u32 = 470;
const TAKES: u32 = 3;
/// A shorter phrase needs its neighbour and has no reliable duration bound.
const MIN_LETTERS: usize = 10;
/// Sentences that are ready or in work before the listener needs them.
const AHEAD: usize = 8;
/// With less sound than this left, a reading goes before the others.
const LOW: Duration = Duration::from_secs(1);
/// The speakers for several sentences at once leave memory after this silence.
pub(crate) const REST: Duration = Duration::from_secs(30);
const DEFAULT_LANGUAGE: &str = "en";
/// A shorter sentence is not enough proof that the language changed.
const SWITCH_LETTERS: usize = 20;

/// The open model. All readings share it, and each sentence borrows a speaker.
pub(crate) struct Pokka {
    model: Model,
    /// Speakers without a sentence now.
    speakers: Mutex<Vec<(Crew, Speaker)>>,
    frontend: PokkaFrontend,
    dir: PathBuf,
    /// The voices that spoke since the model opened.
    voices: Mutex<HashMap<String, Arc<Vec<f32>>>>,
    warmed_voice: Mutex<Option<String>>,
}

impl fmt::Debug for Pokka {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("Pokka")
    }
}

const FAILED: &str = "The speech worker failed";

impl Pokka {
    fn open(dir: &Path) -> Result<Self, String> {
        const CLOSED: &str = "Cannot open the Pokka model";
        Ok(Self {
            model: Model::open(&dir.join(MODEL)).map_err(|_| CLOSED)?,
            speakers: Mutex::default(),
            frontend: PokkaFrontend::from_bundle_dir(dir).map_err(|_| CLOSED)?,
            dir: dir.to_owned(),
            voices: Mutex::default(),
            warmed_voice: Mutex::default(),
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

    fn voice(&self, id: &str) -> Result<Arc<Vec<f32>>, String> {
        let mut voices = self.voices.lock().map_err(|_| FAILED)?;
        if let Some(latents) = voices.get(id) {
            return Ok(Arc::clone(latents));
        }
        let latents = Arc::new(self.load_voice(id)?);
        voices.insert(id.to_owned(), Arc::clone(&latents));
        Ok(latents)
    }

    /// Lend a speaker to `run` and keep it for the next sentence.
    fn with_speaker<T>(
        &self,
        crew: Crew,
        run: impl FnOnce(&mut Speaker) -> Result<T, String>,
    ) -> Result<T, String> {
        let kept = {
            let mut speakers = self.speakers.lock().map_err(|_| FAILED)?;
            let at = speakers.iter().position(|(kept, _)| *kept == crew);
            at.map(|at| speakers.swap_remove(at).1)
        };
        let mut speaker = match kept {
            Some(speaker) => speaker,
            None => Speaker::new(&self.model, crew.threads())
                .map_err(|_| "Cannot open a Pokka voice")?,
        };
        let result = run(&mut speaker);
        let mut speakers = self.speakers.lock().map_err(|_| FAILED)?;
        speakers.push((crew, speaker));
        result
    }

    /// Free the speakers that only several sentences at once need.
    pub(crate) fn rest(&self) {
        if let Ok(mut speakers) = self.speakers.lock() {
            speakers.retain(|(crew, _)| *crew == Crew::Alone);
        }
    }

    /// Load the voice, the dictionary and the weights before a person waits for them.
    fn warm(&self, cores: &SpeechCores, voice: &str, language: &str) -> Result<usize, String> {
        let part = Part {
            language: language.to_owned(),
            voice: voice.to_owned(),
            // Exercise the full audio path with a short, complete phrase.
            text: match language {
                "en" => "Ready to speak.",
                "pl" => "Głos jest gotowy.",
                _ => sample_text(language),
            }
            .to_owned(),
            seed: SEED,
        };
        let turns = Turns {
            cores,
            crew: Crew::Alone,
            need: &|| Need::Ahead,
            cancelled: &|| false,
        };
        let mut samples = 0_usize;
        self.say(&part, true, &turns, &mut |pcm| {
            samples = samples.saturating_add(pcm.len());
            true
        })?;
        Ok(samples)
    }

    /// Speak one sentence. `sink` returns false to stop. It runs while the sentence holds no cores.
    ///
    /// Some takes stop after a word or go on with invented sounds. Another seed repairs them.
    /// With `is_live` the sound starts as soon as the take cannot be too short any more.
    fn say(
        &self,
        part: &Part,
        is_live: bool,
        turns: &Turns<'_>,
        sink: &mut dyn FnMut(&[f32]) -> bool,
    ) -> Result<(), String> {
        let (language, text) = (part.language.as_str(), part.text.as_str());
        let latents = self.voice(&part.voice)?;
        let tokens = self.frontend.encode(language, text, None);
        let expected = expected_samples(language, &self.frontend.normalize(language, text, None));
        let line = Line {
            tokens: &tokens,
            latents: &latents,
            seed: u64::from(part.seed),
            max_steps: default_chunk_max_steps(tokens.len()),
            speed: TEMPO,
            // A short sentence can miss its end and go on with invented words.
            silence: short_chunk_silence_samples(text, tokens.len()),
        };
        self.with_speaker(turns.crew, |speaker| {
            speak_takes(speaker, line, part.seed, expected, is_live, turns, sink)
        })
    }

    fn sentence(&self, part: &Part, turns: &Turns<'_>) -> Result<Vec<f32>, String> {
        let mut sound = Vec::new();
        self.say(part, false, turns, &mut |pcm| {
            sound.extend_from_slice(pcm);
            true
        })?;
        Ok(sound)
    }

    /// Speak sentences beside each other. `sink` gets each one in order, as soon as it is ready.
    fn say_all(
        &self,
        parts: &[Part],
        is_live: bool,
        cores: &SpeechCores,
        need: &(dyn Fn(bool) -> Need + Sync),
        cancelled: &(dyn Fn() -> bool + Sync),
        sink: &mut dyn FnMut(&Part, &[f32]) -> bool,
    ) -> Result<(), String> {
        let ahead = Ahead::default();
        let stopped = AtomicBool::new(false);
        // One sentence of the only reading gets all cores. No other one needs them.
        let crew = if parts.len() == 1 && cores.share() == cores.slots() {
            Crew::Alone
        } else if is_live && threads::heard() != threads::beside() {
            // With equal counts both kinds of reading share their speakers.
            Crew::Heard
        } else {
            Crew::Beside
        };
        let is_over = || stopped.load(Ordering::Acquire) || cancelled();
        let speak = || {
            let _worker = AheadWorker(&ahead);
            while let Some((at, part)) = ahead.next(parts, &is_over) {
                let turns = Turns {
                    cores,
                    crew,
                    need: &|| need(ahead.is_awaited(at)),
                    cancelled: &is_over,
                };
                ahead.finish(at, self.sentence(part, &turns));
            }
        };
        std::thread::scope(|scope| {
            for _ in 0..cores.share().min(crew.speakers()).min(parts.len()) {
                ahead.state().workers += 1;
                scope.spawn(speak);
            }
            let result = ahead.play(parts, cancelled, sink);
            stopped.store(true, Ordering::Release);
            ahead.wake();
            result
        })
    }
}

fn send_ready(
    pcm: &[f32],
    sent: &mut usize,
    limit: usize,
    sink: &mut dyn FnMut(&[f32]) -> bool,
) -> bool {
    let ready = pcm.get(*sent..).unwrap_or_default();
    *sent = pcm.len();
    // Sound past the longest speech is invented.
    sink(ready) && *sent <= limit
}

fn speak_takes(
    speaker: &mut Speaker,
    mut line: Line<'_>,
    seed: u32,
    expected: std::ops::RangeInclusive<usize>,
    is_live: bool,
    turns: &Turns<'_>,
    sink: &mut dyn FnMut(&[f32]) -> bool,
) -> Result<(), String> {
    let mut best: Option<(usize, Vec<f32>)> = None;
    for take in 0..TAKES {
        line.seed = u64::from(seed.wrapping_add(take));
        let mut pcm = Vec::new();
        let mut sent = 0;
        let mut turn = turns.next();
        if turn.is_none() {
            return Ok(());
        }
        speaker
            .say_line(&line, |piece| {
                turn = None;
                pcm.extend_from_slice(piece);
                let ready = is_live && pcm.len() >= *expected.start();
                if ready && !send_ready(&pcm, &mut sent, *expected.end(), sink) {
                    return false;
                }
                turn = turns.next();
                turn.is_some()
            })
            .map_err(|_| "Pokka cannot speak this text")?;
        drop(turn);
        if (turns.cancelled)() || sent > 0 {
            return Ok(());
        }
        let miss =
            expected.start().saturating_sub(pcm.len()) + pcm.len().saturating_sub(*expected.end());
        if best.as_ref().is_none_or(|(least, _)| miss < *least) {
            best = Some((miss, pcm));
        }
        if miss == 0 {
            break;
        }
    }
    if let Some((_, pcm)) = best {
        sink(&pcm);
    }
    Ok(())
}

/// Who says a sentence.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Crew {
    /// One speaker on all fast cores, for a sentence that is alone.
    Alone,
    /// Speakers on one slot of the cores each, for sentences beside each other.
    Beside,
    /// The same for a person who listens. They only have to stay ahead of the playback.
    Heard,
}

impl Crew {
    fn speakers(self) -> usize {
        match self {
            Self::Alone => 1,
            Self::Beside => threads::beside().0,
            Self::Heard => threads::heard().0,
        }
    }

    /// The threads of each speaker.
    fn threads(self) -> usize {
        match self {
            Self::Alone => threads::full(),
            Self::Beside => threads::beside().1,
            Self::Heard => threads::heard().1,
        }
    }
}

/// How a sentence gets its cores.
struct Turns<'a> {
    cores: &'a SpeechCores,
    crew: Crew,
    need: &'a dyn Fn() -> Need,
    cancelled: &'a dyn Fn() -> bool,
}

impl<'a> Turns<'a> {
    fn next(&self) -> Option<Turn<'a>> {
        let slots = match self.crew {
            Crew::Alone => self.cores.slots(),
            Crew::Beside | Crew::Heard => 1,
        };
        self.cores.take((self.need)(), slots, self.cancelled)
    }
}

/// The sentences of one text that are said beside each other.
#[derive(Default)]
struct Ahead {
    state: Mutex<AheadState>,
    changed: Condvar,
}

#[derive(Default)]
struct AheadState {
    next: usize,
    /// The sentence that the listener gets next.
    awaited: usize,
    workers: usize,
    is_broken: bool,
    ready: HashMap<usize, Result<Vec<f32>, String>>,
}

impl Ahead {
    fn play(
        &self,
        parts: &[Part],
        cancelled: &dyn Fn() -> bool,
        sink: &mut dyn FnMut(&Part, &[f32]) -> bool,
    ) -> Result<(), String> {
        for (at, part) in parts.iter().enumerate() {
            match self.wait(at) {
                Ok(sound) if !cancelled() && sink(part, &sound) => {}
                Ok(_) => break,
                Err(_) if cancelled() => break,
                Err(message) => return Err(message),
            }
        }
        Ok(())
    }

    fn state(&self) -> MutexGuard<'_, AheadState> {
        self.state.lock().unwrap_or_else(PoisonError::into_inner)
    }

    fn wait_change<'a>(&self, state: MutexGuard<'a, AheadState>) -> MutexGuard<'a, AheadState> {
        self.changed
            .wait(state)
            .unwrap_or_else(PoisonError::into_inner)
    }

    /// The next sentence that nobody says yet. It waits while enough sentences are ready.
    fn next<'p>(&self, parts: &'p [Part], is_over: &dyn Fn() -> bool) -> Option<(usize, &'p Part)> {
        let mut state = self.state();
        loop {
            let at = state.next;
            let part = parts.get(at).filter(|_| !is_over())?;
            if at < state.awaited + AHEAD {
                state.next += 1;
                return Some((at, part));
            }
            state = self.wait_change(state);
        }
    }

    fn is_awaited(&self, at: usize) -> bool {
        self.state().awaited == at
    }

    fn finish(&self, at: usize, sound: Result<Vec<f32>, String>) {
        self.state().ready.insert(at, sound);
        self.changed.notify_all();
    }

    fn wait(&self, at: usize) -> Result<Vec<f32>, String> {
        let mut state = self.state();
        state.awaited = at;
        self.changed.notify_all();
        loop {
            if let Some(sound) = state.ready.remove(&at) {
                return sound;
            }
            // After a cancel, nobody says the sentences that are left.
            if state.workers == 0 || state.is_broken {
                return Err(FAILED.into());
            }
            state = self.wait_change(state);
        }
    }

    fn wake(&self) {
        // The lock makes sure that nobody is between its check and its wait.
        drop(self.state());
        self.changed.notify_all();
    }
}

/// Tells the listener when a thread ends, also after a panic.
struct AheadWorker<'a>(&'a Ahead);

impl Drop for AheadWorker<'_> {
    fn drop(&mut self) {
        let mut state = self.0.state();
        state.workers -= 1;
        state.is_broken |= std::thread::panicking();
        drop(state);
        self.0.changed.notify_all();
    }
}

/// How much sound a listener still has.
#[derive(Default)]
struct Playback {
    begin: Option<Instant>,
    samples: usize,
}

impl Playback {
    fn add(&mut self, samples: usize) {
        self.begin.get_or_insert_with(Instant::now);
        self.samples += samples;
    }

    fn need(&self, is_awaited: bool) -> Need {
        let Some(begin) = self.begin else {
            return Need::First;
        };
        let end = begin + Duration::from_secs_f64(self.samples as f64 / f64::from(RATE));
        if is_awaited && end.saturating_duration_since(Instant::now()) < LOW {
            Need::Low
        } else {
            Need::Ahead
        }
    }
}

/// One sentence and how to say it.
struct Part {
    voice: String,
    language: String,
    text: String,
    seed: u32,
}

/// The length that speech of `text` can have. The limits are wide: they find failed takes only.
fn expected_samples(language: &str, text: &str) -> std::ops::RangeInclusive<usize> {
    let letters = text.chars().filter(|c| c.is_alphanumeric()).count();
    if letters < MIN_LETTERS {
        return 0..=usize::MAX;
    }
    let rate = RATE as usize;
    // One sign of these languages is a syllable.
    let slowest = if matches!(language, "zh" | "yue" | "ko") {
        3
    } else {
        9
    };
    let spoken = |samples: usize| (samples as f64 / TEMPO) as usize;
    spoken(letters * rate / 25)..=spoken(letters * rate / slowest + rate)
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
    for (index, sentence) in crate::tts::sentences(text).into_iter().enumerate() {
        let letters = sentence.chars().filter(|c| c.is_alphabetic()).count();
        let language = (letters >= SWITCH_LETTERS)
            .then(|| detect(sentence))
            .flatten()
            .filter(|code| speaks(code))
            .unwrap_or_else(|| base.to_owned());
        match runs.last_mut() {
            // A merged opening can start mid-word. Give it its own line so the
            // live duration check need not wait for the next sentence either.
            // Very short greetings still need a neighbour.
            Some(run) if run.language == language => {
                let is_ended = run.text.ends_with(['.', '!', '?', '…']);
                let separate = index == 1
                    && letters >= MIN_LETTERS
                    && run.text.chars().filter(|c| c.is_alphabetic()).count() >= MIN_LETTERS;
                run.text
                    .push(if is_ended && !separate { ' ' } else { '\n' });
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

    fn requested_voice(&self, id: Option<&str>) -> Result<Option<&Voice>, String> {
        id.map(|id| {
            self.pokka_presets()
                .iter()
                .find(|voice| voice.id == id)
                .ok_or_else(|| format!("No Pokka voice named {id:?}"))
        })
        .transpose()
    }

    /// Speak `text`, one sentence after the other. `sink` gets the sentence, its next sound and
    /// whether the sentence ends there. It returns false to stop. With `is_live` the first
    /// sentence arrives in pieces.
    pub(crate) fn pokka_speak(
        &self,
        work: &SpeechWork,
        is_live: bool,
        cancelled: &(dyn Fn() -> bool + Sync),
        sink: &mut dyn FnMut(&str, &[f32], bool) -> bool,
    ) -> Result<(), String> {
        let wanted = self.requested_voice(work.voice.as_deref())?;
        let base = self.main_language(&work.text, work.language.as_deref());
        let seed = work.seed.unwrap_or(SEED);
        let Some(_reading) = self.cores.read(cancelled) else {
            return Ok(());
        };
        let pokka = self.pokka()?;
        let mut parts = Vec::new();
        for run in runs(&work.text, &base, &|code| self.speaks(code)) {
            let voice = self.voice_for(&run.language, wanted)?;
            let spelling = self.lexicon.spelling(&run.text);
            let texts =
                pokka
                    .frontend
                    .split_text_for_tts(&spelling, &run.language, None, MAX_TOKENS);
            parts.extend(texts.into_iter().map(|(text, _)| Part {
                voice: voice.to_owned(),
                language: run.language.clone(),
                text,
                seed,
            }));
        }
        let playback = Mutex::new(Playback::default());
        let heard = |samples: usize| {
            if let Ok(mut playback) = playback.lock() {
                playback.add(samples);
            }
        };
        let need = |is_awaited: bool| match playback.lock() {
            Ok(playback) if is_live => playback.need(is_awaited),
            _ => Need::Ahead,
        };
        let mut rest = parts.as_slice();
        if let Some((first, later)) = rest.split_first().filter(|_| is_live) {
            // A reading that is alone gets all fast cores.
            let is_alone = self.cores.share() == self.cores.slots();
            let turns = Turns {
                cores: &self.cores,
                crew: if is_alone { Crew::Alone } else { Crew::Beside },
                need: &|| need(true),
                cancelled,
            };
            let mut is_wanted = true;
            pokka.say(first, true, &turns, &mut |pcm| {
                heard(pcm.len());
                is_wanted = sink(&first.text, pcm, false);
                is_wanted
            })?;
            heard(PAUSE);
            if cancelled() || !is_wanted || !sink(&first.text, &[0.0; PAUSE], true) {
                return Ok(());
            }
            rest = later;
        }
        let mut next = |part: &Part, pcm: &[f32]| {
            heard(pcm.len() + PAUSE);
            sink(&part.text, pcm, false) && sink(&part.text, &[0.0; PAUSE], true)
        };
        let said = pokka.say_all(rest, is_live, &self.cores, &need, cancelled, &mut next);
        self.pokka()?;
        said
    }

    /// Only the background loader waits for missing file pages.
    pub(crate) fn preload_pokka(&self) -> Result<(), String> {
        let pokka = self.pokka()?;
        pokka.model.prefetch();
        self.warm_voice(&pokka)
    }

    /// The live connection can use a speaker that is already warm.
    pub(crate) fn warm_pokka(&self) -> Result<(), String> {
        self.warm_voice(self.pokka()?.as_ref())
    }

    fn warm_voice(&self, pokka: &Pokka) -> Result<(), String> {
        let language = self.main_language("", None);
        let voice = self.voice_for(&language, None)?;
        let mut warmed = pokka.warmed_voice.lock().map_err(|_| FAILED)?;
        if warmed.as_deref() != Some(voice) {
            if pokka.warm(&self.cores, voice, &language)? == 0 {
                return Err("Pokka produced no sound".into());
            }
            *warmed = Some(voice.to_owned());
        }
        Ok(())
    }

    pub(crate) fn pokka_synthesize(&self, work: &SpeechWork) -> Result<(u32, Audio), String> {
        let mut samples = Vec::new();
        self.pokka_speak(work, false, &|| false, &mut |_, pcm, _| {
            samples.extend_from_slice(pcm);
            true
        })?;
        if samples.is_empty() {
            return Err("The text has no words to speak".into());
        }
        self.listen_back(&work.text, &samples, RATE);
        Ok((RATE, wave(&samples)?))
    }

    /// The open model. It counts as used now.
    pub(crate) fn pokka(&self) -> Result<Arc<Pokka>, String> {
        if !self.pokka_ready() {
            return Err("The Pokka model is not installed".into());
        }
        let mut slot = self.pokka.lock().map_err(|_| FAILED)?;
        if slot.is_none() {
            let pokka = Pokka::open(&self.assets.dir(self.assets.entry(ASSET)))?;
            *slot = Some((Arc::new(pokka), Instant::now()));
        }
        let (pokka, used) = slot.as_mut().ok_or(FAILED)?;
        *used = Instant::now();
        Ok(Arc::clone(pokka))
    }

    fn pokka_sample_path(&self, id: &str) -> PathBuf {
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
        let line = Part {
            voice: id.to_owned(),
            language: voice.language.clone(),
            text: sample_text(&voice.language).to_owned(),
            seed: SEED,
        };
        let mut samples = Vec::new();
        let turns = Turns {
            cores: &self.cores,
            crew: Crew::Alone,
            need: &|| Need::First,
            cancelled: &|| false,
        };
        self.pokka()?.say(&line, false, &turns, &mut |pcm| {
            samples.extend_from_slice(pcm);
            true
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
        assert_eq!(
            text("Jasne, sprawdź. Testy przeszły."),
            "Jasne, sprawdź.\nTesty przeszły."
        );
        assert_eq!(text("Testy przeszły. Tak."), "Testy przeszły. Tak.");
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

    #[test]
    fn offline_pokka_preloads_before_voice_without_extending_idle_time() {
        use vis_contract::voice::{SpeechDirection, SpeechModelStatus};
        use vis_gateway_core::ports::{Inference, SpeechModel};

        if std::env::var("VIS_INFERENCE_TEST_LIVE_POKKA").as_deref() != Ok("1") {
            return;
        }
        let home = crate::env_path("VIS_INFERENCE_TEST_HOME").unwrap();
        let port = crate::NativeInference::open(&home);
        let runtime = tokio::runtime::Builder::new_current_thread()
            .build()
            .unwrap();
        let probe = || {
            runtime.block_on(port.speech_readiness(SpeechModel {
                engine: ENGINE.into(),
                direction: SpeechDirection::Synthesize,
                voice: None,
                license_accepted: false,
            }))
        };
        let start = Instant::now();
        assert_eq!(probe().unwrap().status, SpeechModelStatus::Ready);
        let requested = start.elapsed();
        let ready = || {
            let slot = port.work.pokka.try_lock().ok()?;
            let (model, used) = slot.as_ref()?;
            model.warmed_voice.try_lock().ok()?.as_ref()?;
            Some(*used)
        };
        let used = loop {
            if let Some(used) = ready() {
                break used;
            }
            assert!(start.elapsed() < Duration::from_secs(10), "no warm speaker");
            std::thread::sleep(Duration::from_millis(10));
        };
        let warmed = start.elapsed();
        probe().unwrap();
        assert_eq!(ready(), Some(used));
        let before = Instant::now();
        port.work.live_tts().unwrap();
        println!(
            "probe {requested:?}, ready {warmed:?}, start {:?}",
            before.elapsed()
        );
    }

    #[test]
    fn offline_pokka_warms_a_whole_phrase_before_listening() {
        if std::env::var("VIS_INFERENCE_TEST_LIVE_POKKA").as_deref() != Ok("1") {
            return;
        }
        let home = crate::env_path("VIS_INFERENCE_TEST_HOME").unwrap();
        let port = crate::NativeInference::open(&home);
        let work = &port.work;
        let voice = work.voice_for("pl", None).unwrap();
        let open = Instant::now();
        let pokka = work.pokka().unwrap();
        let opened = open.elapsed();
        let preset = Instant::now();
        pokka.voice(voice).unwrap();
        let loaded = preset.elapsed();
        let now = Instant::now();
        let samples = pokka.warm(&work.cores, voice, "pl").unwrap();
        let warmed = now.elapsed();
        work.tts_stream(
            "Jasne, sprawdź. Nowy pasek jest już gotowy.",
            &|| false,
            &mut |_| false,
        )
        .unwrap();
        println!(
            "model {opened:?}, voice {loaded:?}, warm {warmed:?}, first sound {:?}, {samples} samples",
            now.elapsed().saturating_sub(warmed)
        );
        assert!(samples >= RATE as usize / 2);
    }

    #[test]
    fn offline_pokka_keeps_the_start_of_a_polish_reply() {
        if std::env::var("VIS_INFERENCE_TEST_LIVE_POKKA").as_deref() != Ok("1") {
            return;
        }
        let home = crate::env_path("VIS_INFERENCE_TEST_HOME").unwrap();
        let port = crate::NativeInference::open(&home);
        let text = "Jasne, sprawdź. Nowy pasek i osobny tor mikrofonu są w aplikacji.";
        let mut start = Vec::new();
        port.work
            .tts_stream(text, &|| false, &mut |pcm| {
                start.extend_from_slice(pcm);
                start.len() < RATE as usize / 5
            })
            .unwrap();
        let hop = RATE as usize / 100;
        let rms =
            |samples: &[f32]| (samples.iter().map(|x| x * x).sum::<f32>() / hop as f32).sqrt();
        assert!(
            rms(&start[..hop]) < 0.005,
            "speech already active at the first frame"
        );
        assert!(start.chunks_exact(hop).any(|frame| rms(frame) > 0.01));
    }

    /// The time that a person waits for the first sound and for the whole text.
    #[test]
    fn offline_pokka_reports_its_speed() {
        if std::env::var("VIS_INFERENCE_TEST_LIVE_POKKA").as_deref() != Ok("1") {
            return;
        }
        let home = crate::env_path("VIS_INFERENCE_TEST_HOME").unwrap();
        let texts = [
            "Testy przeszły, a zmiana jest już na głównej gałęzi. Znalazłem jeszcze jeden błąd \
             w ustawieniach głosu. Czy mam go teraz naprawić?",
            "All tests pass and the change is on the main branch. I found one more error in the \
             voice settings. Do you want me to fix it now?",
        ];
        for text in texts {
            let port = crate::NativeInference::open(&home);
            let mut warm = Vec::new();
            for round in 0..8 {
                let started = std::time::Instant::now();
                let (mut first, mut samples) = (None, 0);
                port.work
                    .tts_stream(text, &|| false, &mut |pcm| {
                        first.get_or_insert_with(|| started.elapsed().as_millis());
                        samples += pcm.len();
                        true
                    })
                    .unwrap();
                let row = (first.unwrap(), started.elapsed().as_millis());
                if round == 0 {
                    println!("cold: first {} ms, all {} ms", row.0, row.1);
                } else {
                    warm.push(row);
                }
                assert!(samples > RATE as usize, "{samples}");
            }
            let median = |mut times: Vec<u128>| {
                times.sort_unstable();
                times[times.len() / 2]
            };
            println!(
                "warm: first {} ms, all {} ms",
                median(warm.iter().map(|row| row.0).collect()),
                median(warm.iter().map(|row| row.1).collect())
            );
        }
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
