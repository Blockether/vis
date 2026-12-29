use super::{
    super::frame::{self, Body, Frame, Received},
    *,
};
use vis_contract::session_peer::{Invoke, InvokeArgs, Repair, arguments, read_fault};

/// A pipe gives at most this many bytes at once.
const PIPE_BYTES: usize = 65_536;

/// What the writer sends next.
enum Next {
    Line(Vec<u8>),
    /// A part of the source of the eval.
    Source(u64, Arc<str>, Range<usize>),
    /// A part of the value of the active reply.
    Value(Range<usize>),
    /// A part of a restored state.
    State(u64, Vec<u8>),
}

pub(super) fn start(core: &Arc<Core>, pipes: ControlPipes) -> io::Result<()> {
    let retire = Arc::clone(core);
    thread::Builder::new()
        .name("vis-peer-reaper".into())
        .spawn(move || retire.reap_when_closed())?;
    let reader = Arc::clone(core);
    let writer = Arc::clone(core);
    thread::Builder::new()
        .name("vis-peer-reader".into())
        .spawn(move || {
            let error = read_all(&reader, BufReader::with_capacity(PIPE_BYTES, pipes.read))
                .expect_err("reader ends on error");
            if error.kind() == io::ErrorKind::UnexpectedEof {
                reader.state().clean_eof = true;
            }
            reader.fail(error.to_string());
        })?;
    thread::Builder::new()
        .name("vis-peer-writer".into())
        .spawn(move || {
            if let Err(error) = write_all(&writer, pipes.write) {
                writer.fail(error.to_string());
            }
        })?;
    Ok(())
}

fn write_all(core: &Core, mut pipe: impl Write) -> io::Result<()> {
    let mut active = None;
    while let Some(next) = take(core, &mut active) {
        match next {
            Next::Line(bytes) => pipe.write_all(&bytes)?,
            Next::Source(id, source, part) => {
                bulk::write_chunk(&mut pipe, id, &source.as_bytes()[part])?;
            }
            Next::State(id, bytes) => bulk::write_chunk(&mut pipe, id, &bytes)?,
            Next::Value(part) => {
                let Some(blob) = &active else {
                    continue;
                };
                bulk::write_chunk(&mut pipe, blob.id, &blob.text[part.clone()])?;
                // An empty chunk ends the value.
                if part.is_empty() {
                    core.state().urgent_bytes -= blob.charge;
                    active = None;
                }
            }
        }
    }
    Ok(())
}

/// Take the next chunk from `left`. The empty one at the end tells the peer that it has all bytes.
fn next_part(left: &mut Range<usize>) -> Range<usize> {
    let end = left.end.min(left.start + bulk::CHUNK_BYTES);
    let part = left.start..end;
    left.start = end;
    part
}

fn take(core: &Core, active: &mut Option<ReplyBlob>) -> Option<Next> {
    let mut state = core.state();
    loop {
        if state.closed.is_some() {
            return None;
        }
        if let Some(message) = state.urgent.pop_front() {
            state.urgent_bytes -= message.bytes.capacity();
            commit(core, &mut state, &message);
            return Some(Next::Line(message.bytes));
        }
        if let Some(message) = state.normal.take() {
            commit(core, &mut state, &message);
            return Some(Next::Line(message.bytes));
        }
        if let Some((id, chunk)) = state.outbound.take() {
            core.changed.notify_all();
            return Some(Next::State(id, chunk));
        }
        // A source is immutable and already sealed. Stream it from the eval,
        // checking for interrupts between chunks just like a tool reply.
        if let Some(eval) = state.eval.as_mut()
            && eval.clock.is_some()
            && let Some(left) = &mut eval.source_left
        {
            let part = next_part(left);
            if part.is_empty() {
                eval.source_left = None;
                core.changed.notify_all();
            }
            return Some(Next::Source(eval.id, Arc::clone(&eval.source), part));
        }
        if let Some(blob) = active {
            return Some(Next::Value(next_part(&mut blob.left)));
        }
        if let Some(mut blob) = state.blobs.pop_front() {
            let header = std::mem::take(&mut blob.header);
            *active = Some(blob);
            return Some(Next::Line(header));
        }
        state = core
            .changed
            .wait(state)
            .unwrap_or_else(std::sync::PoisonError::into_inner);
    }
}

fn commit(core: &Core, state: &mut State, message: &Message) {
    if let Some(id) = message.request {
        // The wait for the reply can end while the frame is still in the queue.
        if let Some(pending) = state.pending.get_mut(&id) {
            pending.sent = true;
        }
        if let Some(eval) = state.eval.as_mut().filter(|eval| eval.id == id) {
            eval.clock = Some(Clock::new(Instant::now(), eval.foreground));
        }
        core.changed.notify_all();
    }
}

fn read_all(core: &Arc<Core>, mut input: impl io::BufRead) -> io::Result<()> {
    let mut incoming: Option<InvokeStream> = None;
    loop {
        let mut limits = core.state().limits;
        limits.inbound_work_bytes = limits
            .inbound_work_bytes
            .saturating_sub(core.work.load(Ordering::Acquire));
        if input.fill_buf()?.first() == Some(&0) {
            input.consume(1);
            let chunk = Chunk::read(&mut input)?;
            if let Some(stream) = &mut incoming {
                if stream.add(chunk, &mut input)? {
                    let stream = incoming.take().expect("active invoke stream");
                    stream.finish(core, limits)?;
                }
            } else {
                let mut bytes = Vec::new();
                chunk.read_into(&mut input, &mut bytes)?;
                core.capture_chunk(chunk.id, bytes)?;
            }
            continue;
        }
        let Received {
            frame,
            charge,
            sent,
        } = wire::read(&mut input, limits, |line, budget| {
            frame::read(line, limits.depth, budget)
        })?;
        match frame {
            Frame::Output(output) => add_output(core, output)?,
            Frame::Invoke(invoke) => match &invoke.args {
                InvokeArgs::Inline(_) => {
                    note_request(core, invoke.id)?;
                    calls::invoke(core, invoke, charge, sent)?;
                }
                InvokeArgs::Blob { seal, .. } => {
                    if incoming.is_some() {
                        return Err(wire::invalid("overlapping invoke streams"));
                    }
                    let size = open_invoke(core, &invoke, *seal, limits)?;
                    incoming = Some(InvokeStream {
                        seal: *seal,
                        invoke,
                        bytes: Vec::with_capacity(size),
                        charge,
                        sent,
                    });
                }
            },
            Frame::InvokeCancel(cancel) => {
                note_request(core, cancel.id)?;
                calls::invoke_cancel(core, cancel)?;
            }
            Frame::Reply(id, body) => {
                if body.is_some()
                    && let Some(stream) = &incoming
                    && id == stream.invoke.eval
                {
                    return Err(wire::invalid("eval settled with unfinished invoke stream"));
                }
                reply(core, id, body, sent)?;
            }
        }
    }
}

/// An invoke whose arguments still come.
struct InvokeStream {
    invoke: Invoke,
    seal: Seal,
    bytes: Vec<u8>,
    charge: usize,
    sent: usize,
}

/// The size of the arguments, when the eval can take the call.
fn open_invoke(core: &Core, invoke: &Invoke, seal: Seal, limits: Limits) -> io::Result<usize> {
    note_request(core, invoke.id)?;
    {
        let state = core.state();
        if state.capture.is_some()
            || !state
                .eval
                .as_ref()
                .is_some_and(|live| live.id == invoke.eval && live.revision == invoke.revision)
        {
            return Err(wire::invalid("invoke stream outside its eval"));
        }
    }
    let size = usize::try_from(seal.bytes).map_err(io::Error::other)?;
    if size > limits.args_bytes || size > limits.inbound_work_bytes / 4 {
        return Err(wire::invalid("invoke stream bound exceeded"));
    }
    Ok(size)
}

impl InvokeStream {
    /// Read a chunk into its place. Whether it was the last one.
    fn add(&mut self, chunk: Chunk, input: &mut impl Read) -> io::Result<bool> {
        let received = u64::try_from(self.bytes.len() + chunk.size).map_err(io::Error::other)?;
        if self.invoke.id != chunk.id || received > self.seal.bytes {
            return Err(wire::invalid("unknown invoke stream or size overflow"));
        }
        chunk.read_into(input, &mut self.bytes)?;
        Ok(chunk.size == 0)
    }

    fn finish(self, core: &Arc<Core>, limits: Limits) -> io::Result<()> {
        let Self {
            mut invoke,
            seal,
            bytes,
            charge,
            sent,
        } = self;
        if bulk::seal(&bytes) != seal {
            return Err(wire::invalid("invoke stream seal mismatch"));
        }
        let budget = limits
            .inbound_work_bytes
            .saturating_sub(bytes.capacity() + charge);
        let (args, args_charge) = wire::decode(&bytes, limits.depth, budget)?;
        let sent = sent + bytes.len();
        drop(bytes);
        if let InvokeArgs::Blob { kwargs, .. } = invoke.args {
            let args = arguments(args, kwargs).ok_or_else(|| {
                wire::invalid("invoke arguments are an object, or a list with kwargs")
            })?;
            invoke.args = InvokeArgs::Inline(args);
        }
        calls::invoke(core, invoke, charge + args_charge, sent)
    }
}

fn note_request(core: &Core, id: u64) -> io::Result<()> {
    let mut state = core.state();
    if id <= state.peer_id {
        return Err(wire::invalid("peer request id not increasing"));
    }
    state.peer_id = id;
    Ok(())
}

fn add_output(core: &Core, output: Output) -> io::Result<()> {
    let id = output.eval;
    let mut state = core.state();
    let limits = state.limits;
    let waiting = state
        .pending
        .get(&id)
        .is_some_and(|p| p.sent && p.result.is_none());
    let eval = state
        .eval
        .as_mut()
        .filter(|eval| waiting && eval.id == id)
        .ok_or_else(|| wire::invalid("output after terminal or for another eval"))?;
    if output.seq != eval.last_seq + 1
        || !usize::try_from(output.seq).is_ok_and(|seq| seq <= limits.output_events)
        || output.text.len() > limits.output_event_bytes
    {
        return Err(wire::invalid("invalid output sequence or event size"));
    }
    eval.last_seq = output.seq;
    let bytes = eval.bytes + output.text.len();
    if eval.truncated || bytes > limits.output_bytes || bytes > limits.inbound_work_bytes / 4 {
        eval.truncated = true;
    } else {
        eval.bytes = bytes;
        eval.output.push(output);
    }
    Ok(())
}

/// Has the time that a cancelled block had to stop run out?
fn grace_ended(state: &State) -> bool {
    state
        .eval
        .as_ref()
        .and_then(|eval| eval.cancelled)
        .is_some_and(|cancel| Instant::now() >= cancel.expires)
}

fn reply(core: &Core, id: u64, body: Option<Body>, sent: usize) -> io::Result<()> {
    let (kind, limits, source) = {
        let state = core.state();
        let pending = state
            .pending
            .get(&id)
            .filter(|p| p.sent && p.result.is_none())
            .ok_or_else(|| wire::invalid("unmatched or duplicate reply"))?;
        let source = state
            .eval
            .as_ref()
            .filter(|eval| eval.id == id)
            .map(|eval| Arc::clone(&eval.source));
        (pending.kind, state.limits, source)
    };
    let body = body.ok_or_else(wire::violation)?;
    let metadata = |value: &Value| {
        if wire::fits(value, sent, limits.metadata_bytes) {
            Ok(())
        } else {
            Err(wire::invalid("session metadata exceeds limit"))
        }
    };
    let body = match body {
        Body::Error(error) => {
            let fits = metadata(&error);
            let fault = read_fault(error).ok_or_else(wire::violation)?;
            fits?;
            Err(fault)
        }
        Body::Value(value) => {
            let fits = match kind {
                AnswerKind::Hello | AnswerKind::Eval => Ok(()),
                AnswerKind::Done | AnswerKind::Cancel | AnswerKind::Capture => metadata(&value),
            };
            let answer = kind.read(value).ok_or_else(wire::violation)?;
            fits?;
            Ok(answer)
        }
    };
    let negotiated = match &body {
        Ok(Answer::Hello(hello)) => Some(negotiate(&core.offer, hello)?),
        Ok(Answer::Eval(answer)) => {
            eval_bounds(answer, source.as_deref().unwrap_or_default(), limits, sent)?;
            None
        }
        _ => None,
    };
    let mut state = core.state();
    if let Some(limits) = negotiated {
        state.limits = limits;
    }
    if state.closed.is_some() {
        return Err(wire::invalid("session closed"));
    }
    if matches!(kind, AnswerKind::Eval | AnswerKind::Cancel) && grace_ended(&state) {
        return Err(wire::invalid("interrupt grace expired before peer proof"));
    }
    if kind == AnswerKind::Capture
        && body.is_ok()
        && state
            .capture
            .as_ref()
            .is_none_or(|capture| capture.id != id || !capture.ended)
    {
        return Err(wire::invalid("capture replied before bulk end"));
    }
    if kind == AnswerKind::Eval {
        terminal(&mut state, id, &body)?;
    }
    state
        .pending
        .get_mut(&id)
        .ok_or_else(|| wire::invalid("reply abandoned"))?
        .result = Some(body);
    core.changed.notify_all();
    Ok(())
}

fn terminal(state: &mut State, id: u64, body: &Reply) -> io::Result<()> {
    let eval = state
        .eval
        .as_mut()
        .filter(|eval| eval.id == id)
        .ok_or_else(|| wire::invalid("eval not active"))?;
    if !state.calls.is_empty() {
        return Err(wire::invalid("eval settled with pending calls"));
    }
    if let Ok(Answer::Eval(answer)) = body {
        if answer.last_seq != eval.last_seq {
            return Err(wire::invalid("eval terminal output fence mismatch"));
        }
        eval.truncated |= answer.truncated;
    }
    if eval.cancelled.is_none()
        && eval
            .clock
            .as_ref()
            .is_some_and(|clock| clock.expired(Instant::now()))
    {
        eval.cancelled = Some(Cancelled {
            reason: InterruptReason::Deadline,
            expires: Instant::now(),
            interrupt: None,
        });
    }
    Ok(())
}

fn eval_bounds(answer: &EvalAnswer, source: &str, limits: Limits, sent: usize) -> io::Result<()> {
    let display = answer.display.as_ref().map_or(0, String::len);
    if display > limits.display_bytes {
        return Err(wire::invalid("eval display exceeds limit"));
    }
    if let Some(fault) = &answer.fault
        && !wire::fits(fault, sent, limits.metadata_bytes)
    {
        return Err(wire::invalid("session metadata exceeds limit"));
    }
    if let Some(value) = &answer.value
        && !wire::fits(value, sent, limits.tool_result_bytes)
    {
        return Err(wire::invalid("eval result exceeds limit"));
    }
    let span = answer.fault.as_ref().and_then(|fault| fault.span.as_ref());
    let repaired = if let Some(Repair { start, end, text }) = &answer.repair {
        let [head, old, tail] = split(source, *start..*end)?;
        if source.len() - old.len() + text.len() > limits.source_bytes {
            return Err(wire::invalid("repaired source exceeds limit"));
        }
        span.map(|_| [head, text, tail].concat())
    } else {
        None
    };
    if let Some(span) = span {
        // The fault has its place in the source that ran.
        let [start, end] =
            [span.start, span.end].map(|at| usize::try_from(at).unwrap_or(usize::MAX));
        split(repaired.as_deref().unwrap_or(source), start..end)?;
    }
    Ok(())
}

/// The text before a span, in it and behind it.
fn split(source: &str, Range { start, end }: Range<usize>) -> io::Result<[&str; 3]> {
    let parts = || {
        Some([
            source.get(..start)?,
            source.get(start..end)?,
            source.get(end..)?,
        ])
    };
    parts().ok_or_else(|| wire::invalid("invalid UTF-8 source span"))
}

fn negotiate(offer: &Offer, hello: &HelloAnswer) -> io::Result<Limits> {
    let mut offered = hello.features.iter();
    let mut required = offer.required_features.iter();
    if hello.codec == offer.codec
        && hello.limits.within(offer.limits)
        && offered.all(|feature| offer.features.contains(feature))
        && required.all(|feature| hello.features.contains(feature))
    {
        Ok(hello.limits)
    } else {
        Err(wire::invalid(
            "session hello disagrees with reviewed requirements",
        ))
    }
}
