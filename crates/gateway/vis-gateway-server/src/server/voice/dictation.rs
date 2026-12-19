//! One socket per recording. A final can cut inside the last preview.
use super::{
    Lease,
    socket::{self, Frames, Message},
};
use serde_json::{Value, json};
use std::{io, rc::Rc, time::Duration};
use tokio::io::{AsyncRead, AsyncWrite};
use vis_gateway_core::ports::{DictationSession, Inference};
use vis_inference::NativeInference;

const LIMIT: usize = 30 * 16000;

#[derive(Default)]
struct Phrase {
    pcm: Vec<i16>,
    previewed: usize,
}

impl Phrase {
    fn append(&mut self, bytes: &[u8]) -> io::Result<()> {
        if bytes.is_empty()
            || !bytes.len().is_multiple_of(2)
            || self.pcm.len() + bytes.len() / 2 > LIMIT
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

    async fn read(
        &mut self,
        request: &[u8],
        port: &NativeInference,
        id: &str,
        session: &DictationSession,
    ) -> io::Result<Value> {
        let control: Value = serde_json::from_slice(request)?;
        let end = control["sample_offset"]
            .as_u64()
            .and_then(|n| usize::try_from(n).ok())
            .filter(|&n| n > 0 && n <= self.pcm.len())
            .ok_or(io::ErrorKind::InvalidData)?;
        let finish = control["final"]
            .as_bool()
            .ok_or(io::ErrorKind::InvalidData)?;
        let (text, speech) = if finish {
            let samples = self.pcm.drain(..end).collect();
            self.previewed = 0;
            let row = port
                .finish_dictation(id.to_owned(), samples, session.clone())
                .await
                .map_err(|_| io::ErrorKind::Other)?;
            (
                row["text"].clone(),
                row["speech_spans"]
                    .as_array()
                    .is_some_and(|s| !s.is_empty()),
            )
        } else {
            if end != self.pcm.len() || end <= self.previewed {
                return Err(io::ErrorKind::InvalidData.into());
            }
            let delta = self
                .pcm
                .get(self.previewed..)
                .ok_or(io::ErrorKind::InvalidData)?;
            let text = port
                .dictation(
                    id.to_owned(),
                    self.previewed,
                    delta.to_vec(),
                    session.clone(),
                )
                .await
                .map_err(|_| io::ErrorKind::Other)?;
            self.previewed = end;
            let speech = !text.is_empty();
            (Value::String(text), speech)
        };
        Ok(json!({"sample_offset":end,"final":finish,"text":text,"speech_detected":speech}))
    }
}

pub(super) async fn run(
    mut io: impl AsyncRead + AsyncWrite + Unpin,
    lease: Rc<Lease>,
    port: Rc<NativeInference>,
) {
    let session = DictationSession {
        id: lease.sid.clone(),
        title: lease.dictation_title.clone(),
    };
    let mut frames = Frames::default();
    let mut phrase = Phrase::default();
    let mut closed = lease.closed.subscribe();
    let mut code = 1000_u16;
    loop {
        let message = tokio::select! {
            _ = closed.changed() => break,
            result = tokio::time::timeout(Duration::from_secs(30),frames.next(&mut io)) => result,
        };
        let Ok(Ok(message)) = message else { break };
        lease.touch();
        let result = match message {
            Message::Audio(bytes) => phrase.append(&bytes),
            Message::Text(request) => match phrase.read(&request, &port, &lease.id, &session).await
            {
                Ok(row) => socket::send(&mut io, 1, row.to_string().as_bytes()).await,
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
    if phrase.previewed > 0 {
        let _ = port
            .finish_dictation(lease.id.clone(), Vec::new(), session)
            .await;
    }
}

#[test]
fn rejects_partial_samples_and_unbounded_phrases() {
    let mut phrase = Phrase::default();
    assert!(phrase.append(&[1]).is_err());
    phrase.append(&[1, 0, 255, 255]).unwrap();
    assert_eq!(phrase.pcm, [1, -1]);
    assert!(phrase.append(&vec![0; LIMIT * 2]).is_err());
}
