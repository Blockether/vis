//! One socket per recording. The client sends audio as it arrives. The gateway sends text when it changes.
//! Only one reading runs at a time, always up to the newest sample. A final runs beside the readings of the
//! next phrase: the speaker does not wait, so the text must not wait.
use super::{
    Lease,
    socket::{self, Frames, Message},
};
use std::{collections::VecDeque, io, sync::Arc, time::Duration};
use tokio::{
    io::{AsyncRead, AsyncWrite},
    task::JoinHandle,
};
use vis_contract::voice::{DictationCut, DictationText, SpeechJobSpeechSpans};
use vis_gateway_core::ports::{Inference, SpeechSession};
use vis_inference::{Draft, NativeInference};

const LIMIT: usize = 30 * 16000;
/// 80 ms, the step of the live decoder. Smaller pieces cannot change the text.
const STEP: usize = 1280;

/// Less voice than this is a breath or a click, not lost words. The Companion has the same limit for a file.
const LEAST_SPEECH_MS: u64 = 500;

fn has_speech(spans: &[SpeechJobSpeechSpans]) -> bool {
    let voiced = spans
        .iter()
        .map(|span| span.end_ms.saturating_sub(span.start_ms));
    voiced.sum::<u64>() >= LEAST_SPEECH_MS
}

/// The sample offset a reading covers, and its text.
type Reading<'a> = vis_codec::future::BoxFuture<'a, io::Result<(usize, String)>>;

/// The reply to a cut.
type Final<'a> = vis_codec::future::BoxFuture<'a, io::Result<DictationText>>;

/// With this many finals the gateway reads no more audio until one is done.
const MAX_FINALS: usize = 2;

/// 2 s of the phrase before. More context costs time and gives hardly better words.
const LEAD: usize = 2 * 16000;

// The client cuts by these rules (`pauseCut` and `silenceCut` in voice.ts). The gateway has the same
// audio first, so it can read a phrase before its cut arrives.
/// The samples of one step of 20 ms.
const FRAME: usize = 320;
/// Quiet steps that make a pause: 300 ms.
const PAUSE: usize = 15;
/// A pause ends a phrase only this many steps after its first word: 6 s.
const PHRASE: usize = 300;
/// The speaker is done after this many quiet steps, 1.5 s. The client cuts in their middle.
const DONE: usize = 75;
/// Read before that cut after this many quiet steps: 300 ms early. A shorter wait reads too often in vain.
const LIKELY_DONE: usize = 60;

/// The final of a phrase that has no cut yet.
struct Early {
    index: usize,
    samples: usize,
    work: JoinHandle<Option<Draft>>,
}

#[derive(Default)]
struct Phrase {
    /// The cuts before this phrase. The client drops text from before its last cut.
    index: usize,
    /// The end of the phrase before this one, as context for its final.
    lead: Vec<i16>,
    pcm: Vec<i16>,
    read: usize,
    shown: String,
    /// The energy of each full step of `pcm`, and their sum.
    energy: Vec<u64>,
    total: u64,
}

impl Phrase {
    fn append(&mut self, bytes: &[u8]) -> io::Result<()> {
        if bytes.is_empty()
            || !bytes.len().is_multiple_of(2)
            || bytes.len() / 2 > LIMIT.saturating_sub(self.pcm.len())
        {
            return Err(io::ErrorKind::InvalidData.into());
        }
        self.pcm.extend(
            bytes
                .as_chunks::<2>()
                .0
                .iter()
                .map(|b| i16::from_le_bytes(*b)),
        );
        Ok(())
    }

    /// All audio that no reading covers yet, and its offset.
    fn unread(&mut self) -> Option<(usize, Vec<i16>)> {
        let pcm = self.pcm.get(self.read..).filter(|p| p.len() >= STEP)?;
        let row = (self.read, pcm.to_vec());
        self.read = self.pcm.len();
        Some(row)
    }

    /// The samples that the next cut will take, when the audio so far already tells.
    fn early_cut(&mut self) -> Option<usize> {
        let known = self.energy.len().saturating_mul(FRAME);
        for step in self.pcm.get(known..)?.as_chunks::<FRAME>().0 {
            let energy = step
                .iter()
                .map(|v| u64::from(v.unsigned_abs()).pow(2))
                .sum();
            self.energy.push(energy);
            self.total = self.total.saturating_add(energy);
        }
        // Quiet is a hundredth of the mean energy.
        let scale = u64::try_from(self.energy.len()).ok()?.saturating_mul(100);
        let (mut first, mut voiced, mut run) = (None, 0_usize, 0_usize);
        // The middle of the last pause that can end the phrase, and of the last one that ended.
        let (mut pause, mut ended) = (0, 0);
        for (i, &energy) in self.energy.iter().enumerate() {
            if energy.saturating_mul(scale) > self.total {
                first.get_or_insert(i);
                voiced = voiced.saturating_add(1);
                run = 0;
                ended = pause;
                continue;
            }
            run = run.saturating_add(1);
            let centre = i.saturating_sub(run / 2);
            let is_phrase = first.is_some_and(|first| centre >= PHRASE.saturating_add(first));
            if run >= PAUSE && is_phrase {
                pause = centre;
            }
        }
        let steps = if run >= LIKELY_DONE && voiced >= 5 {
            let spoken = self.energy.len().saturating_sub(run);
            spoken.saturating_add(DONE / 2)
        } else {
            ended
        };
        // A cut has at least a second.
        Some(steps.saturating_mul(FRAME)).filter(|&samples| samples >= 16000)
    }

    /// Takes the audio of a final and its lead. The rest starts the next phrase.
    fn cut(&mut self, request: &[u8]) -> io::Result<(Vec<i16>, Vec<i16>)> {
        let cut: DictationCut = serde_json::from_slice(request)?;
        let end = usize::try_from(cut.sample_offset).unwrap_or(usize::MAX);
        if end == 0 || end > self.pcm.len() || !cut.r#final {
            return Err(io::ErrorKind::InvalidData.into());
        }
        self.index = self.index.saturating_add(1);
        self.read = 0;
        self.shown.clear();
        self.energy.clear();
        self.total = 0;
        let pcm: Vec<i16> = self.pcm.drain(..end).collect();
        let tail = pcm.get(end.saturating_sub(LEAD)..).unwrap_or_default();
        let lead = std::mem::replace(&mut self.lead, tail.to_vec());
        Ok((lead, pcm))
    }
}

/// Each phrase has its own decoder stream.
fn phrase_id(lease: &str, index: usize) -> String {
    format!("{lease}/{index}")
}

async fn finish(
    (lead, pcm): (Vec<i16>, Vec<i16>),
    early: Option<Early>,
    port: &NativeInference,
    (lease, index): (&str, usize),
    session: SpeechSession,
    has_rest: bool,
) -> io::Result<DictationText> {
    let end = pcm.len();
    let next = has_rest.then(|| phrase_id(lease, index.saturating_add(1)));
    let draft = match early {
        Some(early) => early.work.await.ok().flatten(),
        None => None,
    };
    let row = port
        .finish_dictation(phrase_id(lease, index), (lead, pcm), session, next, draft)
        .await
        .map_err(|_| io::ErrorKind::Other)?;
    let speech = row.speech_spans.is_some_and(|spans| has_speech(&spans));
    Ok(DictationText {
        sample_offset: count(end),
        phrase: count(index),
        r#final: true,
        text: row.text,
        speech_detected: speech,
    })
}

fn count(items: usize) -> u64 {
    u64::try_from(items).unwrap_or(u64::MAX)
}

async fn send_text(io: &mut (impl AsyncWrite + Unpin), text: &DictationText) -> io::Result<()> {
    socket::send(io, 1, &vis_codec::json::to_vec(text)?).await
}

pub(super) async fn run(
    mut io: impl AsyncRead + AsyncWrite + Unpin,
    lease: Arc<Lease>,
    port: Arc<NativeInference>,
) {
    // The first words must not wait for the disk.
    port.preload_recognizer();
    let session = lease.speech_session();
    let mut frames = Frames::default();
    let mut phrase = Phrase::default();
    let mut reading: Option<Reading<'_>> = None;
    let mut finals: VecDeque<Final<'_>> = VecDeque::new();
    let mut early: Option<Early> = None;
    let mut closed = lease.closed.subscribe();
    let mut code = 1000_u16;
    loop {
        if reading.is_none()
            && let Some((offset, pcm)) = phrase.unread()
        {
            let end = offset + pcm.len();
            let work = port.dictation(
                phrase_id(&lease.id, phrase.index),
                offset,
                pcm,
                session.clone(),
            );
            reading = Some(Box::pin(async move {
                let text = work.await.map_err(|_| io::ErrorKind::Other)?;
                Ok((end, text))
            }));
        }
        if let Some(samples) = phrase.early_cut()
            && early.as_ref().is_none_or(|early| {
                (early.index, early.samples) != (phrase.index, samples) && early.work.is_finished()
            })
            && let Some(pcm) = phrase.pcm.get(..samples).map(<[i16]>::to_vec)
        {
            let (port, session) = (port.clone(), session.clone());
            let (id, lead) = (phrase_id(&lease.id, phrase.index), phrase.lead.clone());
            early = Some(Early {
                index: phrase.index,
                samples,
                work: tokio::spawn(async move {
                    port.draft_dictation(id, (lead, pcm), session).await.ok()
                }),
            });
        }
        let message = tokio::select! {
            _ = closed.changed() => break,
            row = async {
                match finals.front_mut() {
                    Some(work) => work.await,
                    None => std::future::pending().await,
                }
            } => {
                finals.pop_front();
                let sent = match row {
                    Ok(row) => send_text(&mut io, &row).await,
                    Err(error) => Err(error),
                };
                if sent.is_err() {
                    code = 1011;
                    break;
                }
                continue;
            },
            row = async {
                match reading.as_mut() {
                    Some(work) => work.await,
                    None => std::future::pending().await,
                }
            } => {
                reading = None;
                let sent = match row {
                    Ok((_, text)) if text == phrase.shown => Ok(()),
                    Ok((end, text)) => {
                        let row = DictationText {
                            sample_offset: count(end),
                            phrase: count(phrase.index),
                            r#final: false,
                            speech_detected: !text.is_empty(),
                            text,
                        };
                        let sent = send_text(&mut io, &row).await;
                        phrase.shown = row.text;
                        sent
                    }
                    Err(error) => Err(error),
                };
                if sent.is_err() {
                    code = 1011;
                    break;
                }
                continue;
            },
            result = tokio::time::timeout(Duration::from_secs(30),frames.next(&mut io)), if finals.len() < MAX_FINALS => result,
        };
        let Ok(Ok(message)) = message else { break };
        lease.touch();
        let result = match message {
            Message::Audio(bytes) => phrase.append(&bytes),
            Message::Text(request) => match phrase.cut(&request) {
                Ok(pcm) => {
                    let last = reading.take();
                    let (port, lease, session) = (&port, &lease.id, session.clone());
                    let (index, has_rest) =
                        (phrase.index.saturating_sub(1), !phrase.pcm.is_empty());
                    // A reading of other audio is of no use.
                    let early =
                        early.take_if(|early| (early.index, early.samples) == (index, pcm.1.len()));
                    finals.push_back(Box::pin(async move {
                        // The final covers this audio. Let its stream end and drop the text.
                        if let Some(work) = last {
                            let _ = work.await;
                        }
                        finish(pcm, early, port, (lease, index), session, has_rest).await
                    }));
                    Ok(())
                }
                Err(error) => Err(error),
            },
            Message::Ping(data) => socket::send(&mut io, 10, &data).await,
            Message::Pong => Ok(()),
            Message::Close(_) => break,
        };
        if let Err(error) = result {
            code = if error.kind() == io::ErrorKind::InvalidData {
                1002
            } else {
                1011
            };
            break;
        }
    }
    let _ = socket::send(&mut io, 8, &code.to_be_bytes()).await;
    if let Some(work) = reading.take() {
        let _ = work.await;
    }
    drop(finals);
    let id = phrase_id(&lease.id, phrase.index);
    let _ = port
        .finish_dictation(id, Default::default(), session, None, None)
        .await;
}

#[test]
fn one_reading_covers_all_waiting_audio_and_a_cut_keeps_the_rest() {
    let mut phrase = Phrase::default();
    phrase.append(&vec![1; 2 * (STEP - 1)]).unwrap();
    assert!(phrase.unread().is_none());
    phrase.append(&vec![1; 2 * STEP]).unwrap();
    phrase.append(&vec![1; 2 * STEP]).unwrap();
    let (offset, pcm) = phrase.unread().unwrap();
    assert_eq!((offset, pcm.len()), (0, 3 * STEP - 1));
    assert!(phrase.unread().is_none());
    assert!(phrase.cut(br#"{"sample_offset":9,"final":false}"#).is_err());
    assert!(
        phrase
            .cut(br#"{"sample_offset":99999,"final":true}"#)
            .is_err()
    );
    let (lead, cut) = phrase
        .cut(br#"{"sample_offset":1000,"final":true}"#)
        .unwrap();
    assert_eq!((lead.len(), cut.len(), phrase.index), (0, 1000, 1));
    // The next final gets the end of this phrase as context.
    assert_eq!(phrase.lead, cut);
    // The next phrase starts with the audio after the cut.
    assert_eq!(phrase.unread().unwrap().0, 0);
}

#[test]
fn a_cut_is_known_before_it_arrives() {
    let mut phrase = Phrase::default();
    let mut hear = |loud: bool, steps: usize| {
        let sample: i16 = if loud { 3000 } else { 0 };
        phrase
            .append(&sample.to_le_bytes().repeat(steps * FRAME))
            .unwrap();
        phrase.early_cut()
    };
    // A short pause in a short phrase ends nothing.
    assert_eq!(hear(true, 100), None);
    assert_eq!(hear(false, 30), None);
    assert_eq!(hear(true, 220), None);
    // A pause after six seconds is a cut as soon as the speaker goes on: its middle.
    assert_eq!(hear(false, 30), None);
    assert_eq!(hear(true, 1), Some((350 + 14) * FRAME));
    // A long silence is read before the client cuts in the middle of its first 1.5 s.
    assert_eq!(hear(false, LIKELY_DONE - 1), Some((350 + 14) * FRAME));
    assert_eq!(hear(false, 1), Some((381 + DONE / 2) * FRAME));
}

#[test]
fn a_breath_is_not_speech() {
    let span = |start_ms, end_ms| SpeechJobSpeechSpans { start_ms, end_ms };
    assert!(!has_speech(&[]));
    assert!(!has_speech(&[span(0, 200), span(900, 1100)]));
    assert!(has_speech(&[span(0, 300), span(900, 1100)]));
}

#[test]
fn rejects_partial_samples_and_unbounded_phrases() {
    let mut phrase = Phrase::default();
    assert!(phrase.append(&[1]).is_err());
    phrase.append(&[1, 0, 255, 255]).unwrap();
    assert_eq!(phrase.pcm, [1, -1]);
    assert!(phrase.append(&vec![0; LIMIT * 2]).is_err());
}

#[tokio::test(flavor = "multi_thread")]
async fn the_next_phrase_has_text_before_the_final_of_the_last_one() {
    use tokio::io::{AsyncReadExt, AsyncWriteExt};
    use vis_gateway_core::{
        ports::LiveReadiness,
        services::{LiveKind, LiveStart, VoiceMedia},
    };
    let (Some(home), Some(wav)) = (
        std::env::var_os("VIS_DICTATION_TEST_HOME"),
        std::env::var_os("VIS_INFER_WAV"),
    ) else {
        return;
    };
    let port = Arc::new(NativeInference::open(std::path::Path::new(&home)));
    port.prepare_live(true, false).await.unwrap();
    let registry = super::Registry::default();
    let row = registry
        .start(LiveStart {
            session: "session".into(),
            kind: LiveKind::Dictation { title: None },
            origin: None,
            readiness: LiveReadiness::default(),
        })
        .await
        .unwrap();
    let lease = registry
        .get("session", row.voice_session_id.as_str())
        .unwrap();
    let (mut client, server) = tokio::io::duplex(1 << 21);
    let task = tokio::spawn(run(server, lease, port));
    let frame = |opcode: u8, data: &[u8]| {
        let mut bytes = vec![128 | opcode, 128 | 126];
        bytes.extend((data.len() as u16).to_be_bytes());
        bytes.extend([0; 4]);
        bytes.extend(data);
        bytes
    };
    // A long phrase has a slow final. Spaces make the cut a long frame.
    let audio = std::fs::read(wav).unwrap().split_off(44);
    let cut = format!("{:<130}", r#"{"sample_offset":400000,"final":true}"#);
    let (first, rest) = (&audio[..32_000 * 25], &audio[..32_000 * 3]);
    for part in first.chunks(8000) {
        client.write_all(&frame(2, part)).await.unwrap();
    }
    client.write_all(&frame(1, cut.as_bytes())).await.unwrap();
    // A word shows after two readings, so the audio must come in pieces, like from a microphone.
    for (index, part) in rest.chunks(2560).enumerate() {
        client.write_all(&frame(2, part)).await.unwrap();
        if index > 12 {
            tokio::time::sleep(Duration::from_millis(20)).await;
        }
    }
    let mut early = 0;
    loop {
        let [_, tag] = [
            client.read_u8().await.unwrap(),
            client.read_u8().await.unwrap(),
        ];
        let size = match tag {
            126 => usize::from(client.read_u16().await.unwrap()),
            size => usize::from(size),
        };
        let mut data = vec![0; size];
        client.read_exact(&mut data).await.unwrap();
        let row: DictationText = serde_json::from_slice(&data).unwrap();
        if row.r#final {
            assert_eq!(row.phrase, 0);
            assert_eq!(row.sample_offset, 400_000);
            assert_ne!(row.text, "");
            break;
        }
        early += usize::from(row.phrase == 1 && !row.text.is_empty());
    }
    assert!(early > 0);
    drop(client);
    task.await.unwrap();
}
