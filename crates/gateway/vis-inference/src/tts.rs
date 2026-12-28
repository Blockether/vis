//! Live synthesis speaks one sentence at a time.

use crate::pokka;
use vis_gateway_core::ports::SpeechWork;

/// Splits after `.`, `!`, `?` or `…` followed by space, and at line breaks; drops empty parts.
pub(crate) fn sentences(text: &str) -> Vec<&str> {
    let mut parts = Vec::new();
    let mut start = 0;
    let mut prev_end = false;
    for (at, ch) in text.char_indices() {
        let cut = ch == '\n' || (prev_end && ch.is_whitespace());
        if cut {
            parts.push(text.get(start..at).unwrap_or_default());
            start = at;
        }
        prev_end = matches!(ch, '.' | '!' | '?' | '…');
    }
    parts.push(text.get(start..).unwrap_or_default());
    parts
        .into_iter()
        .map(str::trim)
        .filter(|part| !part.is_empty())
        .collect()
}

impl crate::speech::Worker {
    pub(crate) fn live_tts(&self) -> Result<(), String> {
        self.warm_pokka()
    }

    /// Speaks live text sentence by sentence at `pokka::RATE`.
    pub(crate) fn tts_stream(
        &self,
        text: &str,
        cancelled: &(dyn Fn() -> bool + Sync),
        sink: &mut dyn FnMut(&[f32]) -> bool,
    ) -> Result<(), String> {
        let work = SpeechWork {
            engine: pokka::ENGINE.into(),
            voice: None,
            text: text.into(),
            seed: None,
            language: None,
        };
        let mut spoken = Vec::new();
        self.pokka_speak(&work, true, cancelled, &mut |sentence, pcm, is_end| {
            if !sink(pcm) {
                return false;
            }
            spoken.extend_from_slice(pcm);
            if is_end {
                if !cancelled() {
                    self.listen_back(sentence, &spoken, pokka::RATE);
                }
                spoken.clear();
            }
            true
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn sentences_split_at_ends_and_lines() {
        assert_eq!(
            sentences("Dzień dobry! Jest 14:30. Co dalej?\nNic…  koniec"),
            ["Dzień dobry!", "Jest 14:30.", "Co dalej?", "Nic…", "koniec"]
        );
    }

    #[test]
    fn offline_pokka_readings_do_not_change_each_other() {
        const TEXTS: [&str; 3] = [
            "Testy przeszły, a zmiana jest już na głównej gałęzi. Znalazłem jeszcze jeden błąd.",
            "All tests pass and the change is on the main branch. I found one more error.",
            "Alle Tests sind grün, und die Änderung liegt auf dem Hauptzweig. Ich prüfe noch etwas.",
        ];
        if std::env::var("VIS_INFERENCE_TEST_LIVE_POKKA").as_deref() != Ok("1") {
            return;
        }
        let home = crate::env_path("VIS_INFERENCE_TEST_HOME").unwrap();
        let port = crate::NativeInference::open(&home);
        let read = &|text: &str, pieces: usize| {
            let (mut sound, mut count) = (Vec::new(), 0);
            port.work
                .tts_stream(text, &|| false, &mut |pcm| {
                    sound.extend_from_slice(pcm);
                    count += 1;
                    count < pieces
                })
                .unwrap();
            sound
        };
        let alone = TEXTS.map(|text| read(text, usize::MAX));
        assert!(alone.iter().all(|sound| sound.len() > 48_000));
        // The second reading stops after its first piece in the later rounds.
        for pieces in [usize::MAX, 1, 1] {
            let beside = std::thread::scope(|scope| {
                [(0, usize::MAX), (1, pieces), (2, usize::MAX)]
                    .map(|(at, pieces)| scope.spawn(move || read(TEXTS[at], pieces)))
                    .map(|run| run.join().unwrap())
            });
            assert!(beside[0] == alone[0], "the first reading changed");
            assert!(beside[2] == alone[2], "the third reading changed");
            assert!(
                alone[1].starts_with(&beside[1]),
                "the second reading changed"
            );
            assert_eq!(beside[1].len() == alone[1].len(), pieces == usize::MAX);
        }
    }

    /// Several readings at once: the first sound, the whole text, the worst stop in the sound.
    #[test]
    fn offline_pokka_readings_share_the_cores() {
        use std::time::{Duration, Instant};
        const TEXT: &str = "Testy przeszły, a zmiana jest już na głównej gałęzi. \
            Znalazłem jeszcze jeden błąd w ustawieniach głosu. Naprawiłem go i dodałem nowy test. \
            Teraz sprawdzam, czy wszystko działa także na telefonie. \
            Na koniec opiszę zmianę w dokumentacji i wyślę ją do sprawdzenia.";
        if std::env::var("VIS_INFERENCE_TEST_LIVE_POKKA").as_deref() != Ok("1") {
            return;
        }
        let home = crate::env_path("VIS_INFERENCE_TEST_HOME").unwrap();
        let port = crate::NativeInference::open(&home);
        let worker = &port.work;
        worker.live_tts().unwrap();
        // A listener starts at the first sound and hears a stop when the next sound is late.
        let read = |text: &str| {
            let started = Instant::now();
            let (mut first, mut heard, mut stop) = (None, 0_usize, Duration::ZERO);
            worker
                .tts_stream(text, &|| false, &mut |pcm| {
                    let now = started.elapsed();
                    let begin = *first.get_or_insert(now);
                    let due = begin + stop + Duration::from_secs_f64(heard as f64 / 24_000.0);
                    stop += now.saturating_sub(due);
                    heard += pcm.len();
                    true
                })
                .unwrap();
            (first.unwrap(), started.elapsed(), stop)
        };
        let memory = || {
            let id = std::process::id().to_string();
            let out = std::process::Command::new("ps")
                .args(["-o", "rss=", "-p", &id])
                .output()
                .unwrap();
            let text = String::from_utf8(out.stdout).unwrap();
            text.trim().parse::<u64>().unwrap() / 1024
        };
        read(TEXT);
        for count in [1, 2, 3, 4, 6] {
            let mut all = Vec::new();
            for _ in 0..5 {
                std::thread::scope(|scope| {
                    let runs: Vec<_> = (0..count).map(|_| scope.spawn(|| read(TEXT))).collect();
                    all.extend(runs.into_iter().map(|run| run.join().unwrap()));
                });
            }
            let show = |name: &str, of: &dyn Fn(&(Duration, Duration, Duration)) -> Duration| {
                let mut ms: Vec<_> = all.iter().map(|run| of(run).as_millis()).collect();
                ms.sort_unstable();
                format!(
                    "{name} median {} worst {}",
                    ms[ms.len() / 2],
                    ms[ms.len() - 1]
                )
            };
            println!(
                "{count} readings: {}, {}, {}, memory {} MB",
                show("first", &|run| run.0),
                show("all", &|run| run.1),
                show("stop", &|run| run.2),
                memory()
            );
        }
        let long = [TEXT; 4].join(" ");
        let mut late: Vec<_> = (0..5)
            .map(|_| {
                std::thread::scope(|scope| {
                    let run = scope.spawn(|| read(&long));
                    std::thread::sleep(Duration::from_millis(400));
                    let first = read("Gotowe, wszystkie testy przeszły.").0.as_millis();
                    run.join().unwrap();
                    first
                })
            })
            .collect();
        late.sort_unstable();
        println!(
            "short text beside a long one: first median {} worst {}",
            late[2], late[4]
        );
    }
}
