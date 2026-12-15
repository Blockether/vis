//! Incremental SSE framing for provider responses.
use serde_json::Value;

/// Default size ceilings. Callers may set lower limits.
pub const MAX_LINE_BYTES: usize = 1024 * 1024;
pub const MAX_EVENT_BYTES: usize = 4 * MAX_LINE_BYTES;

#[derive(Clone, Debug, PartialEq)]
pub enum Event {
    Json { name: Option<String>, data: Value },
    Done,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Error {
    LineTooLong,
    EventTooLarge,
    InvalidUtf8,
    InvalidJson,
}

#[derive(Debug)]
pub struct Reader {
    line_limit: usize,
    event_limit: usize,
    line: Vec<u8>,
    data: String,
    has_data: bool,
    name: Option<String>,
    size: usize,
    saw_cr: bool,
    terminal: bool,
    error: Option<Error>,
}

impl Default for Reader {
    fn default() -> Self {
        Self::new(MAX_LINE_BYTES, MAX_EVENT_BYTES)
    }
}

impl Reader {
    pub fn new(line_limit: usize, event_limit: usize) -> Self {
        Self {
            line_limit,
            event_limit,
            line: Vec::new(),
            data: String::new(),
            has_data: false,
            name: None,
            size: 0,
            saw_cr: false,
            terminal: false,
            error: None,
        }
    }

    /// Commit complete events in order, even when a later frame is invalid.
    pub fn feed(&mut self, bytes: &[u8], mut emit: impl FnMut(Event)) -> Result<(), Error> {
        if let Some(error) = self.error {
            return Err(error);
        }
        if self.terminal {
            return Ok(());
        }
        let result = self.read_spans(bytes, &mut emit);
        if let Err(error) = result {
            self.error = Some(error);
        }
        result
    }

    fn read_spans(&mut self, bytes: &[u8], emit: &mut impl FnMut(Event)) -> Result<(), Error> {
        let newline = |b| matches!(b, b'\r' | b'\n');
        for span in bytes.split_inclusive(|&b| newline(b)) {
            let Some((&last, prefix)) = span.split_last() else {
                continue;
            };
            let after_cr = core::mem::replace(&mut self.saw_cr, last == b'\r');
            if after_cr && span == b"\n" {
                continue;
            }
            let terminated = newline(last);
            self.extend_line(if terminated { prefix } else { span })?;
            if terminated {
                self.read_line(emit)?;
                if self.terminal {
                    break;
                }
            }
        }
        Ok(())
    }

    fn extend_line(&mut self, span: &[u8]) -> Result<(), Error> {
        let line_left = self.line_limit - self.line.len();
        let event_left = self.event_limit - self.size - self.line.len();
        if span.len() > line_left.min(event_left) {
            return Err(if line_left <= event_left {
                Error::LineTooLong
            } else {
                Error::EventTooLarge
            });
        }
        self.line.extend_from_slice(span);
        Ok(())
    }

    fn read_line(&mut self, emit: &mut impl FnMut(Event)) -> Result<(), Error> {
        if self.line.is_empty() {
            self.dispatch(emit)?;
            self.size = 0;
            return Ok(());
        }
        let line = core::str::from_utf8(&self.line).map_err(|_| Error::InvalidUtf8)?;
        if !line.starts_with(':') {
            self.size = self.size.saturating_add(line.len()).saturating_add(1);
            if self.size > self.event_limit {
                return Err(Error::EventTooLarge);
            }
            let (field, value) = line.split_once(':').unwrap_or((line, ""));
            let value = value.strip_prefix(' ').unwrap_or(value);
            match field {
                "data" => {
                    if self.has_data {
                        self.data.push('\n');
                    }
                    self.has_data = true;
                    self.data.push_str(value);
                }
                "event" => self.name = (!value.is_empty()).then(|| value.to_owned()),
                _ => {}
            }
        }
        self.line.clear();
        Ok(())
    }

    fn dispatch(&mut self, emit: &mut impl FnMut(Event)) -> Result<(), Error> {
        let payload = self.data.trim();
        if payload == "[DONE]" {
            self.terminal = true;
            emit(Event::Done);
        } else if !payload.is_empty() {
            let mut data =
                serde_json::from_str::<Value>(payload).map_err(|_| Error::InvalidJson)?;
            let name = self.name.take();
            if let (Some(name), Some(fields)) = (&name, data.as_object_mut())
                && fields.get("type").is_none_or(Value::is_null)
            {
                fields.insert("type".into(), Value::String(name.clone()));
            }
            emit(Event::Json { name, data });
        }
        self.data.clear();
        self.has_data = false;
        self.name = None;
        Ok(())
    }

    pub fn saw_done(&self) -> bool {
        self.terminal
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn byte_splits_do_not_change_events() {
        let wire = ": ping\r\nevent: fragment\rdata: {\r\ndata:  \"text\": \"é😃\"}\r\n\r\ndata:   [DONE]  \n\ndata: {}\n\n";
        let expected = [
            Event::Json {
                name: Some("fragment".into()),
                data: json!({"type":"fragment","text":"é😃"}),
            },
            Event::Done,
        ];
        for size in 1..=wire.len() {
            let mut reader = Reader::default();
            let mut events = Vec::new();
            for chunk in wire.as_bytes().chunks(size) {
                reader.feed(chunk, |event| events.push(event)).unwrap();
            }
            assert_eq!(events, expected, "chunk size {size}");
            assert!(reader.saw_done());
        }
    }

    #[test]
    fn malformed_json_does_not_hide_behind_a_terminal_frame() {
        let mut reader = Reader::default();
        let mut events = Vec::new();
        let failure = reader
            .feed(
                b": ping\n\ndata: \n\ndata: {}\n\ndata: {\n\ndata: [DONE]\n\n",
                |event| {
                    events.push(event);
                },
            )
            .unwrap_err();
        assert_eq!(failure, Error::InvalidJson);
        assert_eq!(
            events,
            vec![Event::Json {
                name: None,
                data: json!({})
            }]
        );
        assert!(!reader.saw_done());
        assert_eq!(reader.feed(b"data: [DONE]\n\n", |_| {}), Err(failure));
    }

    #[test]
    fn limits_survive_chunk_splits() {
        let line = b":123456789".as_slice();
        for (line_limit, event_limit, prefix, chunk, error) in [
            (
                8,
                16,
                None,
                b"data: 1\ndata: 2\ndata: 3".as_slice(),
                Error::EventTooLarge,
            ),
            (3, 10, Some(b"abc".as_slice()), b"d", Error::LineTooLong),
            (8, 4, None, line, Error::EventTooLarge),
            (4, 4, None, line, Error::LineTooLong),
            (
                8,
                16,
                Some(b"data: 1\r\n"),
                b"data: 23\r\n",
                Error::EventTooLarge,
            ),
        ] {
            let mut reader = Reader::new(line_limit, event_limit);
            if let Some(prefix) = prefix {
                reader.feed(prefix, |_| {}).unwrap();
            }
            assert_eq!(
                reader.feed(chunk, |_| {}),
                Err(error),
                "limits {line_limit}, {event_limit}; chunk {chunk:?}"
            );
        }
    }
}
