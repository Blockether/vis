use super::*;

/// The id of a request that the peer sends.
#[derive(Deserialize)]
struct PeerRequest {
    id: u64,
}

#[derive(Deserialize)]
struct OutputFrame {
    eval: u64,
    seq: u64,
    stream: String,
    text: String,
}

/// The text fields of an eval answer that have bounds.
#[derive(Deserialize)]
struct Answer<'a> {
    #[serde(borrow)]
    display: Option<&'a str>,
    repair: Option<Repair>,
}

#[derive(Deserialize)]
struct Repair {
    start: u64,
    end: u64,
    text: String,
}

#[derive(Deserialize)]
struct Span {
    start: u64,
    end: u64,
}

/// What a hello answer selects.
#[derive(Deserialize)]
struct Hello {
    limits: Limits,
    codec: Codec,
    features: Vec<String>,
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
            let error =
                read_all(&reader, BufReader::new(pipes.read)).expect_err("reader ends on error");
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
    loop {
        let Some(message) = take(core, &mut active)? else {
            return Ok(());
        };
        pipe.write_all(&message.bytes)?;
    }
}

fn chunk(id: u64, data: &[u8], offset: usize) -> io::Result<(Message, Option<usize>)> {
    let end = (offset + bulk::CHUNK_BYTES).min(data.len());
    let mut bytes = Vec::with_capacity(end - offset + 13);
    bulk::write_chunk(&mut bytes, id, &data[offset..end])?;
    Ok((
        Message {
            request: None,
            bytes,
        },
        (end != offset).then_some(end),
    ))
}

fn take(core: &Core, active: &mut Option<ReplyBlob>) -> io::Result<Option<Message>> {
    let mut state = core.state();
    loop {
        if state.closed.is_some() {
            return Ok(None);
        }
        if let Some(message) = state.urgent.pop_front() {
            state.urgent_bytes -= message.bytes.capacity();
            commit(core, &mut state, &message);
            return Ok(Some(message));
        }
        if let Some(message) = state.normal.take() {
            commit(core, &mut state, &message);
            return Ok(Some(message));
        }
        if let Some(bytes) = state.outbound.take() {
            core.changed.notify_all();
            return Ok(Some(Message {
                request: None,
                bytes,
            }));
        }
        // A source is immutable and already sealed. Stream it from the eval,
        // checking for interrupts between chunks just like a tool reply.
        if let Some(eval) = state.eval.as_mut()
            && eval.clock.is_some()
            && let Some(offset) = eval.source_offset
        {
            let (message, next) = chunk(eval.id, eval.source.as_bytes(), offset)?;
            eval.source_offset = next;
            if next.is_none() {
                core.changed.notify_all();
            }
            return Ok(Some(message));
        }
        if let Some(blob) = active {
            let (message, next) = chunk(blob.id, &blob.bytes, blob.offset)?;
            if let Some(offset) = next {
                blob.offset = offset;
            } else {
                state.urgent_bytes -= blob.charge;
                *active = None;
            }
            return Ok(Some(message));
        }
        if let Some(mut blob) = state.blobs.pop_front() {
            let bytes = std::mem::take(&mut blob.header);
            *active = Some(blob);
            return Ok(Some(Message {
                request: None,
                bytes,
            }));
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
    let mut incoming = None;
    loop {
        let mut limits = core.state().limits;
        limits.inbound_work_bytes = limits
            .inbound_work_bytes
            .saturating_sub(core.work.load(Ordering::Acquire));
        if input.fill_buf()?.first() == Some(&0) {
            input.consume(1);
            let (id, chunk) = bulk::read_chunk(&mut input)?;
            if incoming.is_some() {
                invoke_chunk(core, &mut incoming, id, chunk, limits)?;
            } else {
                core.capture_chunk(id, chunk)?;
            }
            continue;
        }
        let (frame, charge) = wire::read(&mut input, limits)?;
        if frame.get("args_blob").is_some() {
            open_invoke(core, &mut incoming, frame, charge, limits)?;
        } else {
            if incoming
                .as_ref()
                .is_some_and(|stream| frame.get("id").and_then(Value::as_u64) == Some(stream.eval))
                && frame.get("op").is_none()
            {
                return Err(wire::invalid("eval settled with unfinished invoke stream"));
            }
            dispatch(core, frame, charge)?;
        }
    }
}

struct InvokeStream {
    id: u64,
    eval: u64,
    frame: Value,
    seal: Seal,
    bytes: Vec<u8>,
    charge: usize,
}

fn open_invoke(
    core: &Core,
    incoming: &mut Option<InvokeStream>,
    mut frame: Value,
    charge: usize,
    limits: Limits,
) -> io::Result<()> {
    wire::validate("invoke", &frame)?;
    if incoming.is_some() {
        return Err(wire::invalid("overlapping invoke streams"));
    }
    let calls::Invoke {
        id, eval, revision, ..
    } = calls::Invoke::deserialize(&frame).map_err(|_| wire::invalid("invalid invoke frame"))?;
    note_request(core, &frame)?;
    {
        let state = core.state();
        if state.capture.is_some()
            || !state
                .eval
                .as_ref()
                .is_some_and(|live| live.id == eval && live.revision == revision)
        {
            return Err(wire::invalid("invoke stream outside its eval"));
        }
    }
    let seal: Seal = serde_json::from_value(
        frame
            .as_object_mut()
            .expect("validated object")
            .remove("args_blob")
            .expect("stream seal"),
    )?;
    let size = usize::try_from(seal.bytes).map_err(io::Error::other)?;
    if id == 0 || size > limits.args_bytes || size > limits.inbound_work_bytes / 4 {
        return Err(wire::invalid("invoke stream bound exceeded"));
    }
    *incoming = Some(InvokeStream {
        id,
        eval,
        frame,
        seal,
        bytes: Vec::with_capacity(size),
        charge,
    });
    Ok(())
}

fn invoke_chunk(
    core: &Arc<Core>,
    incoming: &mut Option<InvokeStream>,
    id: u64,
    chunk: Vec<u8>,
    limits: Limits,
) -> io::Result<()> {
    let stream = incoming.as_mut().expect("active invoke stream");
    let received = u64::try_from(stream.bytes.len() + chunk.len()).map_err(io::Error::other)?;
    if stream.id != id || received > stream.seal.bytes {
        return Err(wire::invalid("unknown invoke stream or size overflow"));
    }
    if !chunk.is_empty() {
        stream.bytes.extend(chunk);
        return Ok(());
    }
    let InvokeStream {
        mut frame,
        bytes,
        seal,
        charge,
        ..
    } = incoming.take().expect("active invoke stream");
    if bulk::seal(&bytes) != seal {
        return Err(wire::invalid("invoke stream seal mismatch"));
    }
    let budget = limits
        .inbound_work_bytes
        .saturating_sub(bytes.capacity() + charge);
    let (args, args_charge) = wire::decode(&bytes, limits.depth, budget)?;
    frame
        .as_object_mut()
        .ok_or_else(|| wire::invalid("invalid invoke frame"))?
        .insert("args".into(), args);
    calls::invoke(core, frame, charge + args_charge)
}

fn note_request(core: &Core, frame: &Value) -> io::Result<()> {
    let PeerRequest { id } =
        PeerRequest::deserialize(frame).map_err(|_| wire::invalid("invalid peer request id"))?;
    let mut state = core.state();
    if id <= state.peer_id {
        return Err(wire::invalid("peer request id not increasing"));
    }
    state.peer_id = id;
    Ok(())
}

fn dispatch(core: &Arc<Core>, frame: Value, charge: usize) -> io::Result<()> {
    if frame.get("event").is_some() {
        wire::validate("output", &frame)?;
        return output(core, frame);
    }
    if let Some(op) = frame.get("op").and_then(Value::as_str) {
        match op {
            "invoke" | "invoke_cancel" => wire::validate(op, &frame)?,
            _ => return Err(wire::invalid("unexpected peer request")),
        }
        note_request(core, &frame)?;
        return if op == "invoke" {
            calls::invoke(core, frame, charge)
        } else {
            calls::invoke_cancel(core, &frame)
        };
    }
    reply(core, frame)
}

fn output(core: &Core, frame: Value) -> io::Result<()> {
    let OutputFrame {
        eval: id,
        seq,
        stream,
        text,
    } = serde_json::from_value(frame).map_err(|_| wire::invalid("invalid output frame"))?;
    let stream = if stream == "stdout" {
        Stream::Stdout
    } else {
        Stream::Stderr
    };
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
    if seq != eval.last_seq + 1
        || !usize::try_from(seq).is_ok_and(|seq| seq <= limits.output_events)
        || text.len() > limits.output_event_bytes
    {
        return Err(wire::invalid("invalid output sequence or event size"));
    }
    eval.last_seq = seq;
    let bytes = eval.bytes + text.len();
    if eval.truncated || bytes > limits.output_bytes || bytes > limits.inbound_work_bytes / 4 {
        eval.truncated = true;
    } else {
        eval.bytes = bytes;
        eval.output.push(Output { seq, stream, text });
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

fn reply(core: &Core, mut frame: Value) -> io::Result<()> {
    let id = frame
        .get("id")
        .and_then(Value::as_u64)
        .ok_or_else(|| wire::invalid("missing reply id"))?;
    let (definition, limits, source) = {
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
        (pending.def, state.limits, source)
    };
    let body = decode_reply(&mut frame, definition, limits, source.as_deref())?;
    let negotiated = if definition == "hello_reply" {
        body.as_ref()
            .ok()
            .map(|value| negotiate(&core.offer, value))
            .transpose()?
    } else {
        None
    };
    let mut state = core.state();
    if let Some(limits) = negotiated {
        state.limits = limits;
    }
    if state.closed.is_some() {
        return Err(wire::invalid("session closed"));
    }
    if matches!(definition, "eval_reply" | "cancel_reply") && grace_ended(&state) {
        return Err(wire::invalid("interrupt grace expired before peer proof"));
    }
    if definition == "capture_reply"
        && body.is_ok()
        && state
            .capture
            .as_ref()
            .is_none_or(|capture| capture.id != id || !capture.ended)
    {
        return Err(wire::invalid("capture replied before bulk end"));
    }
    if definition == "eval_reply" {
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

fn decode_reply(
    frame: &mut Value,
    definition: &str,
    limits: Limits,
    source: Option<&str>,
) -> io::Result<Reply> {
    let body = if frame.get("error").is_some() {
        wire::validate("error_reply", frame)?;
        let error = frame.get_mut("error").map(Value::take).unwrap_or_default();
        metadata(&error, limits)?;
        Err(serde_json::from_value(error)?)
    } else {
        wire::validate(definition, frame)?;
        let value = frame.get_mut("value").map(Value::take).unwrap_or_default();
        if let Some(source) = source {
            eval_bounds(&value, source, limits)?;
        } else if definition != "hello_reply" {
            metadata(&value, limits)?;
        }
        Ok(value)
    };
    Ok(body)
}

fn metadata(value: &Value, limits: Limits) -> io::Result<()> {
    if wire::fits(value, limits.metadata_bytes, limits.depth) {
        Ok(())
    } else {
        Err(wire::invalid("session metadata exceeds limit"))
    }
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
    if let Ok(value) = body
        && EvalFlags::read(value).last_seq != Some(eval.last_seq)
    {
        return Err(wire::invalid("eval terminal output fence mismatch"));
    }
    eval.truncated |= body
        .as_ref()
        .is_ok_and(|value| EvalFlags::read(value).truncated);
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

fn eval_bounds(value: &Value, source: &str, limits: Limits) -> io::Result<()> {
    let answer = Answer::deserialize(value).map_err(|_| wire::invalid("invalid eval answer"))?;
    if answer
        .display
        .is_some_and(|s| s.len() > limits.display_bytes)
    {
        return Err(wire::invalid("eval display exceeds limit"));
    }
    if let Some(fault) = value.get("fault") {
        metadata(fault, limits)?;
    }
    if let Some(result) = value.get("value")
        && !wire::fits(result, limits.tool_result_bytes, limits.depth)
    {
        return Err(wire::invalid("eval result exceeds limit"));
    }
    let repaired;
    let actual = if let Some(Repair { start, end, text }) = &answer.repair {
        let (start, end) = span(
            &Span {
                start: *start,
                end: *end,
            },
            source,
        )?;
        if source.len() - (end - start) + text.len() > limits.source_bytes {
            return Err(wire::invalid("repaired source exceeds limit"));
        }
        let prefix = source
            .get(..start)
            .ok_or_else(|| wire::invalid("invalid repair start"))?;
        let suffix = source
            .get(end..)
            .ok_or_else(|| wire::invalid("invalid repair end"))?;
        repaired = [prefix, text.as_str(), suffix].concat();
        repaired.as_str()
    } else {
        source
    };
    if let Some(location) = value.get("fault").and_then(|fault| fault.get("span")) {
        let location =
            Span::deserialize(location).map_err(|_| wire::invalid("invalid fault span"))?;
        span(&location, actual)?;
    }
    Ok(())
}

fn span(location: &Span, source: &str) -> io::Result<(usize, usize)> {
    let start = usize::try_from(location.start).map_err(io::Error::other)?;
    let end = usize::try_from(location.end).map_err(io::Error::other)?;
    if start <= end && source.is_char_boundary(start) && source.is_char_boundary(end) {
        Ok((start, end))
    } else {
        Err(wire::invalid("invalid UTF-8 source span"))
    }
}

fn negotiate(offer: &Offer, value: &Value) -> io::Result<Limits> {
    let Hello {
        limits,
        codec,
        features,
    } = Hello::deserialize(value)?;
    let offered = features
        .iter()
        .all(|feature| offer.features.contains(feature));
    let required = offer
        .required_features
        .iter()
        .all(|feature| features.contains(feature));
    if codec != offer.codec || !limits.within(offer.limits) || !offered || !required {
        return Err(wire::invalid(
            "session hello disagrees with reviewed requirements",
        ));
    }
    Ok(limits)
}
