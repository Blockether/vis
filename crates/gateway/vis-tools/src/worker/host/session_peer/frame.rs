//! Read a frame of the peer straight into its type.
//!
//! The first read takes only a frame that the contract allows. It makes no tree of the known
//! fields. A second read of a bad frame finds out why the peer cannot send it.

use super::wire::{Strict, VALUE, decode, invalid, violation};
use serde::{
    Deserialize, Deserializer,
    de::{Error, IgnoredAny, MapAccess, Visitor},
};
use serde_json::Value;
use std::{fmt, io};
use vis_contract::{
    session_peer::{Invoke, InvokeArgs, InvokeCancel, Output, Stream, arguments},
    strict,
};

/// What the peer sends.
#[derive(Debug, PartialEq)]
pub(super) enum Frame {
    Output(Output),
    Invoke(Invoke),
    InvokeCancel(InvokeCancel),
    /// The answer to the request with this ID. `None` is an answer of another shape: the session
    /// first asks whether it waits for one.
    Reply(u64, Option<Body>),
}

/// What a reply has next to its ID. The type of the value belongs to the request.
#[derive(Debug, PartialEq)]
pub(super) enum Body {
    Value(Value),
    Error(Value),
}

/// A frame, the heap that it can take, and the bytes of its text.
#[derive(Debug)]
pub(super) struct Received {
    pub(super) frame: Frame,
    pub(super) charge: usize,
    pub(super) sent: usize,
}

/// Read one line. Lists and objects nest at most `depth` times, and the heap of the frame stays
/// below `budget`.
pub(super) fn read(line: &[u8], depth: usize, budget: usize) -> io::Result<Received> {
    let received = |(frame, charge)| Received {
        frame,
        charge,
        sent: line.len(),
    };
    fast(line, depth, budget)
        .map_or_else(|| refuse(line, depth, budget), Ok)
        .map(received)
}

fn fast(line: &[u8], depth: usize, budget: usize) -> Option<(Frame, usize)> {
    let mut left = budget;
    let mut json = serde_json::Deserializer::from_slice(line);
    let fields = json
        .deserialize_map(FieldsOf(Strict {
            depth,
            remaining: &mut left,
        }))
        .ok()?;
    json.end().ok()?;
    Some((fields.frame()?, budget.saturating_sub(left)))
}

/// Each field that a frame can have. The kind of the frame says which ones it needs.
#[derive(Default)]
struct Fields {
    count: usize,
    id: Option<u64>,
    eval: Option<u64>,
    revision: Option<u64>,
    seq: Option<u64>,
    call: Option<u64>,
    op: Option<Op>,
    event: Option<Event>,
    stream: Option<Stream>,
    text: Option<String>,
    tool: Option<String>,
    args: Option<Value>,
    kwargs: Option<Value>,
    args_blob: Option<Value>,
    fold_span: Option<Value>,
    value: Option<Value>,
    error: Option<Value>,
}

#[derive(Deserialize)]
#[serde(field_identifier, rename_all = "snake_case")]
enum Key {
    Id,
    Eval,
    Revision,
    Seq,
    Call,
    Op,
    Event,
    Stream,
    Text,
    Tool,
    Args,
    Kwargs,
    ArgsBlob,
    FoldSpan,
    Value,
    Error,
}

/// What a running block asks. An identifier takes only a text, not a map with one key.
#[derive(Clone, Copy, Deserialize)]
#[serde(variant_identifier, rename_all = "snake_case")]
enum Op {
    Invoke,
    InvokeCancel,
}

#[derive(Clone, Copy, Deserialize)]
#[serde(variant_identifier, rename_all = "snake_case")]
enum Event {
    Output,
}

/// The visitor of the known fields.
struct FieldsOf<'a>(Strict<'a>);

impl<'de> Visitor<'de> for FieldsOf<'_> {
    type Value = Fields;

    fn expecting(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.write_str("a session frame")
    }

    fn visit_map<A: MapAccess<'de>>(self, mut map: A) -> Result<Fields, A::Error> {
        let Self(mut heap) = self;
        let mut fields = Fields::default();
        // A tree of the frame costs at least this, so that only `refuse` names an exceeded budget.
        heap.spend(VALUE)?;
        while let Some(key) = map.next_key()? {
            fields.count += 1;
            match key {
                Key::Id => once(&mut fields.id, map.next_value()?),
                Key::Eval => once(&mut fields.eval, map.next_value()?),
                Key::Revision => once(&mut fields.revision, map.next_value()?),
                Key::Seq => once(&mut fields.seq, map.next_value()?),
                Key::Call => once(&mut fields.call, map.next_value()?),
                Key::Op => once(&mut fields.op, map.next_value()?),
                Key::Event => once(&mut fields.event, map.next_value()?),
                Key::Stream => once(&mut fields.stream, map.next_value()?),
                Key::Text => once(&mut fields.text, heap.text(map.next_value()?)?),
                Key::Tool => once(&mut fields.tool, heap.text(map.next_value()?)?),
                Key::Args => once(&mut fields.args, map.next_value_seed(heap.child())?),
                Key::Kwargs => once(&mut fields.kwargs, map.next_value_seed(heap.child())?),
                Key::ArgsBlob => once(&mut fields.args_blob, map.next_value_seed(heap.child())?),
                Key::FoldSpan => once(&mut fields.fold_span, map.next_value_seed(heap.child())?),
                Key::Value => once(&mut fields.value, map.next_value_seed(heap.child())?),
                Key::Error => once(&mut fields.error, map.next_value_seed(heap.child())?),
            }?;
        }
        Ok(fields)
    }
}

/// Keep a field that came the first time.
fn once<T, E: Error>(field: &mut Option<T>, value: T) -> Result<(), E> {
    match field.replace(value) {
        None => Ok(()),
        Some(_) => Err(E::custom("duplicate session key")),
    }
}

impl Fields {
    /// The frame with these fields and no others.
    fn frame(self) -> Option<Frame> {
        match self {
            Self {
                count: 5,
                event: Some(Event::Output),
                eval: Some(eval),
                seq: Some(seq),
                stream: Some(stream),
                text: Some(text),
                ..
            } => {
                let output = Output {
                    eval,
                    seq,
                    stream,
                    text,
                };
                output.is_valid().then_some(Frame::Output(output))
            }
            Self {
                op: Some(Op::Invoke),
                ..
            } => self.invoke().map(Frame::Invoke),
            Self {
                count: 4,
                op: Some(Op::InvokeCancel),
                id: Some(id),
                eval: Some(eval),
                call: Some(call),
                ..
            } => {
                let cancel = InvokeCancel { id, eval, call };
                cancel.is_valid().then_some(Frame::InvokeCancel(cancel))
            }
            Self {
                count: 2,
                id: Some(id),
                value: Some(value),
                ..
            } => Some(Frame::Reply(id, Some(Body::Value(value)))),
            Self {
                count: 2,
                id: Some(id),
                error: Some(error),
                ..
            } => Some(Frame::Reply(id, Some(Body::Error(error)))),
            _ => None,
        }
    }

    /// Each fixed field, one form of the arguments, and no others.
    fn invoke(self) -> Option<Invoke> {
        let optional = usize::from(self.kwargs.is_some()) + usize::from(self.fold_span.is_some());
        if self.count != 6 + optional {
            return None;
        }
        let kwargs = match self.kwargs {
            None => None,
            Some(Value::Object(named)) => Some(named),
            Some(_) => return None,
        };
        let args = match (self.args, self.args_blob) {
            (Some(args), None) => InvokeArgs::Inline(arguments(args, kwargs)?),
            (None, Some(seal)) => InvokeArgs::Blob {
                seal: strict::read(seal).ok()?,
                kwargs,
            },
            _ => return None,
        };
        let fold_span = match self.fold_span {
            None => None,
            Some(span) => Some(strict::read(span).ok()?),
        };
        let invoke = Invoke {
            id: self.id?,
            eval: self.eval?,
            revision: self.revision?,
            tool: self.tool?,
            args,
            fold_span,
        };
        invoke.is_valid().then_some(invoke)
    }
}

/// The fields that tell why a frame is bad.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Head {
    id: Unchecked<u64>,
    op: Unchecked<String>,
    event: Unchecked<IgnoredAny>,
    args_blob: Unchecked<IgnoredAny>,
}

/// A field of a bad frame. A null is `Invalid`, not `Absent`.
#[derive(Default)]
enum Unchecked<T> {
    #[default]
    Absent,
    Invalid,
    Valid(T),
}

impl<'de, T: Deserialize<'de>> Deserialize<'de> for Unchecked<T> {
    fn deserialize<D: Deserializer<'de>>(input: D) -> Result<Self, D::Error> {
        Ok(T::deserialize(input).map_or(Self::Invalid, Self::Valid))
    }
}

/// Why the peer cannot send this line. An answer keeps its ID.
#[cold]
fn refuse(line: &[u8], depth: usize, budget: usize) -> io::Result<(Frame, usize)> {
    let (frame, charge) = decode(line, depth, budget)?;
    // Serde takes a list as a struct too.
    let head = frame
        .as_object()
        .and_then(|row| Head::deserialize(row).ok());
    match head.unwrap_or_default() {
        Head {
            event: Unchecked::Absent,
            args_blob: Unchecked::Absent,
            op: Unchecked::Valid(op),
            ..
        } if !matches!(op.as_str(), "invoke" | "invoke_cancel") => {
            Err(invalid("unexpected peer request"))
        }
        Head {
            event: Unchecked::Absent,
            args_blob: Unchecked::Absent,
            op: Unchecked::Absent | Unchecked::Invalid,
            id,
        } => match id {
            Unchecked::Valid(id) => Ok((Frame::Reply(id, None), charge)),
            Unchecked::Absent | Unchecked::Invalid => Err(invalid("missing reply id")),
        },
        _ => Err(violation()),
    }
}
