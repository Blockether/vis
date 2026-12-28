//! One socket per recording. The client sends audio as it arrives. The gateway sends text when it changes.
//! Only one reading runs at a time, always up to the newest sample. A final replaces the reading in progress.
use super::{
    Lease,
    socket::{self, Frames, Message},
};
use serde::Deserialize;
use serde_json::{Value, json};
use std::{io, sync::Arc, time::Duration};
use tokio::io::{AsyncRead, AsyncWrite};
use vis_contract::voice::SpeechJobSpeechSpans;
use vis_gateway_core::ports::{DictationSession, Inference};
use vis_inference::NativeInference;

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

/// The end of a phrase: the client heard the speaker stop here.
#[derive(Deserialize)]
struct Cut {
    sample_offset: usize,
    #[serde(rename = "final")]
    is_final: bool,
}

#[derive(Default)]
struct Phrase {
    pcm: Vec<i16>,
    read: usize,
    shown: String,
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

    /// Takes the audio of a final. The rest starts the next phrase.
    fn cut(&mut self, request: &[u8]) -> io::Result<Vec<i16>> {
        let Cut {
            sample_offset: end,
            is_final,
        } = serde_json::from_slice(request)?;
        if end == 0 || end > self.pcm.len() || !is_final {
            return Err(io::ErrorKind::InvalidData.into());
        }
        self.read = 0;
        self.shown.clear();
        Ok(self.pcm.drain(..end).collect())
    }
}

async fn finish(
    pcm: Vec<i16>,
    port: &NativeInference,
    id: &str,
    session: &DictationSession,
) -> io::Result<Value> {
    let end = pcm.len();
    let row = port
        .finish_dictation(id.to_owned(), pcm, session.clone())
        .await
        .map_err(|_| io::ErrorKind::Other)?;
    let speech = row.speech_spans.is_some_and(|spans| has_speech(&spans));
    Ok(json!({"sample_offset":end,"final":true,"text":row.text,"speech_detected":speech}))
}

pub(super) async fn run(
    mut io: impl AsyncRead + AsyncWrite + Unpin,
    lease: Arc<Lease>,
    port: Arc<NativeInference>,
) {
    let session = DictationSession {
        id: lease.sid.clone(),
        title: lease.dictation_title.clone(),
    };
    let mut frames = Frames::default();
    let mut phrase = Phrase::default();
    let mut reading: Option<Reading<'_>> = None;
    let mut closed = lease.closed.subscribe();
    let mut code = 1000_u16;
    loop {
        if reading.is_none()
            && let Some((offset, pcm)) = phrase.unread()
        {
            let end = offset + pcm.len();
            let work = port.dictation(lease.id.clone(), offset, pcm, session.clone());
            reading = Some(Box::pin(async move {
                let text = work.await.map_err(|_| io::ErrorKind::Other)?;
                Ok((end, text))
            }));
        }
        let message = tokio::select! {
            _ = closed.changed() => break,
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
                        let row = json!({"sample_offset":end,"final":false,"text":text,
                            "speech_detected":!text.is_empty()});
                        phrase.shown = text;
                        socket::send(&mut io, 1, row.to_string().as_bytes()).await
                    }
                    Err(error) => Err(error),
                };
                if sent.is_err() {
                    code = 1011;
                    break;
                }
                continue;
            },
            result = tokio::time::timeout(Duration::from_secs(30),frames.next(&mut io)) => result,
        };
        let Ok(Ok(message)) = message else { break };
        lease.touch();
        let result = match message {
            Message::Audio(bytes) => phrase.append(&bytes),
            Message::Text(request) => match phrase.cut(&request) {
                Ok(pcm) => {
                    // The final covers this audio. Let the decoder go and drop the text.
                    if let Some(work) = reading.take() {
                        let _ = work.await;
                    }
                    match finish(pcm, &port, &lease.id, &session).await {
                        Ok(row) => socket::send(&mut io, 1, row.to_string().as_bytes()).await,
                        Err(error) => Err(error),
                    }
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
    if phrase.read > 0 {
        let _ = port
            .finish_dictation(lease.id.clone(), Vec::new(), session)
            .await;
    }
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
    let cut = phrase
        .cut(br#"{"sample_offset":1000,"final":true}"#)
        .unwrap();
    assert_eq!(cut.len(), 1000);
    // The next phrase starts with the audio after the cut.
    assert_eq!(phrase.unread().unwrap().0, 0);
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
