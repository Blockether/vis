use super::*;
use serde::{Deserialize, Serialize};
use vis_contract::{
    services::Arguments,
    session_peer::{CancelAnswer, Invoke, InvokeArgs, InvokeCancel, Numbered, Reply as Body},
};

/// What the host gives for a call.
type CallAnswer = std::result::Result<Value, Fault>;

#[derive(Debug)]
pub struct Call {
    pub key: EvalKey,
    pub id: u64,
    pub tool: String,
    pub args: Arguments,
    /// Inner literal bytes attested by the peer for this invoke only.
    pub fold_span: Option<Range<usize>>,
}

/// Invoked in receive order off the reader. Enqueue work on your executor and return.
/// Cancel must return promptly and must not wait on the peer or another call.
pub trait CallHandler: Send + Sync + 'static {
    fn invoke(&self, call: Call, reply: CallReply);
    fn cancel(&self, _key: EvalKey, _id: u64) {}
}

pub(super) struct Lease {
    core: Weak<Core>,
    _permit: Arc<Permit>,
    charge: usize,
    key: EvalKey,
    id: u64,
    cancelled: AtomicBool,
}

impl Drop for Lease {
    fn drop(&mut self) {
        if let Some(core) = self.core.upgrade() {
            core.working_calls.fetch_sub(1, Ordering::AcqRel);
            core.work.fetch_sub(self.charge, Ordering::AcqRel);
        }
    }
}

pub struct CallReply {
    lease: Option<Arc<Lease>>,
}

/// Prepares a reply on a worker without granting it permission to send.
#[derive(Debug)]
pub struct ReplyEncoder(Weak<Lease>);

pub struct PreparedReply {
    lease: Weak<Lease>,
    encoded: io::Result<CallResult>,
}

impl fmt::Debug for PreparedReply {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("PreparedReply").finish_non_exhaustive()
    }
}

impl ReplyEncoder {
    pub fn encode(self, value: &impl Serialize) -> Option<PreparedReply> {
        let lease = self.0.upgrade()?;
        prepare(&lease, Ok(value))
    }
}

impl CallReply {
    pub fn encoder(&self) -> Option<ReplyEncoder> {
        self.lease
            .as_ref()
            .map(|lease| ReplyEncoder(Arc::downgrade(lease)))
    }

    /// The host has checked its grants again. Check the call again too.
    pub fn send(mut self, prepared: PreparedReply) -> bool {
        if self.lease.as_ref().map(Arc::as_ptr) != Some(prepared.lease.as_ptr()) {
            return false;
        }
        self.lease
            .take()
            .is_some_and(|lease| publish(&lease, prepared.encoded))
    }

    pub fn is_cancelled(&self) -> bool {
        self.lease.as_ref().is_none_or(|lease| {
            lease.cancelled.load(Ordering::Acquire) || lease.core.strong_count() == 0
        })
    }

    pub fn set_waiting(&self, waiting: bool) -> bool {
        let Some(lease) = self.lease.as_ref() else {
            return false;
        };
        let Some(core) = lease.core.upgrade() else {
            return false;
        };
        let mut state = core.state();
        if !current(&state, lease) {
            return false;
        }
        let Some(clock) = state.eval.as_mut().and_then(|eval| eval.clock.as_mut()) else {
            return false;
        };
        // Most calls finish without parking. Only wake the supervisor when
        // its deadline moves or the clock has expired.
        let deadline = clock.deadline();
        let alive = clock.waiting(lease.id, waiting, Instant::now());
        if !alive || deadline != clock.deadline() {
            core.changed.notify_all();
        }
        alive
    }

    pub fn finish(mut self, result: CallAnswer) -> bool {
        self.lease
            .take()
            .is_some_and(|lease| finish(&lease, result))
    }
}

impl Drop for CallReply {
    fn drop(&mut self) {
        if let Some(lease) = self.lease.take() {
            finish(
                &lease,
                Err(Fault::new("tool", "Host service dropped the reply")),
            );
        }
    }
}

fn current(state: &State, lease: &Arc<Lease>) -> bool {
    state.closed.is_none()
        && state
            .calls
            .get(&lease.id)
            .is_some_and(|current| Arc::ptr_eq(current, lease))
}

fn finish(lease: &Arc<Lease>, result: CallAnswer) -> bool {
    let reply = match result {
        Ok(value) => prepare(lease, Ok(&value)),
        Err(fault) => prepare::<Value>(lease, Err(&fault)),
    };
    reply.is_some_and(|reply| publish(lease, reply.encoded))
}

fn prepare<T: Serialize>(
    lease: &Arc<Lease>,
    result: std::result::Result<&T, &Fault>,
) -> Option<PreparedReply> {
    let core = lease.core.upgrade()?;
    let id = lease.id;
    let limits = {
        let state = core.state();
        if !current(&state, lease) {
            return None;
        }
        state.limits
    };
    let encoded = encode_call_result(id, result, limits).or_else(|_| {
        let fault = Fault::new("limit", "Host service result exceeds wire bounds");
        encode_error(id, &fault, limits).map(CallResult::Inline)
    });
    Some(PreparedReply {
        lease: Arc::downgrade(lease),
        encoded,
    })
}

fn publish(lease: &Arc<Lease>, encoded: io::Result<CallResult>) -> bool {
    let Some(core) = lease.core.upgrade() else {
        return false;
    };
    let id = lease.id;
    let mut state = core.state();
    if !current(&state, lease) || !end_wait(&mut state, id) {
        return false;
    }
    state.calls.remove(&id);
    let queued = encoded.and_then(|encoded| match encoded {
        CallResult::Inline(bytes) => state.urgent(Message {
            request: None,
            bytes,
        }),
        CallResult::Bulk(blob) => {
            state.charge_urgent(blob.charge, false)?;
            state.blobs.push_back(blob);
            Ok(())
        }
    });
    core.changed.notify_all();
    drop(state);
    if let Err(error) = queued {
        core.fail(error.to_string());
        false
    } else {
        true
    }
}

enum CallResult {
    Inline(Vec<u8>),
    Bulk(ReplyBlob),
}

fn encode_call_result<T: Serialize>(
    id: u64,
    result: std::result::Result<&T, &Fault>,
    limits: Limits,
) -> io::Result<CallResult> {
    let value = match result {
        Ok(value) => value,
        Err(fault) => return encode_error(id, fault, limits).map(CallResult::Inline),
    };
    let numbered = |body: &Body<'_, T>| vis_codec::json::nested(&Numbered { id, body });
    let (mut text, deepest) = numbered(&Body::Value(value))?;
    // The frame ends with the value and one brace.
    let start = value_start(id);
    let size = text.len().saturating_sub(start + 1);
    if size > limits.tool_result_bytes {
        return Err(wire::invalid("session byte limit exceeded"));
    }
    let is_bulk = size > bulk::CHUNK_BYTES || size + 512 > limits.frame_bytes;
    // The frame around the value takes one level. A blob has no frame.
    if deepest - usize::from(is_bulk) > limits.depth {
        return Err(wire::invalid("session depth exceeded"));
    }
    if !is_bulk {
        text.push(b'\n');
        return Ok(CallResult::Inline(text));
    }
    let left = start..start + size;
    let seal = Body::<T>::ValueBlob(bulk::seal(&text[left.clone()]));
    let header = wire::encode(&Numbered { id, body: &seal }, limits)?;
    Ok(CallResult::Bulk(ReplyBlob {
        charge: header.capacity() + text.capacity(),
        header,
        id,
        text,
        left,
    }))
}

/// Where the value starts in the frame of a reply.
fn value_start(id: u64) -> usize {
    let empty = Numbered {
        id,
        body: &Body::Value(&0),
    };
    vis_codec::wire::json_len(&empty) - "0}".len()
}

fn encode_error(id: u64, fault: &Fault, limits: Limits) -> io::Result<Vec<u8>> {
    if vis_codec::wire::json_len(fault) > limits.metadata_bytes {
        return Err(wire::invalid("tool error limit"));
    }
    if !fault.is_session_fault() {
        return Err(wire::violation());
    }
    let body = &Body::<()>::Error(fault);
    wire::encode(&Numbered { id, body }, limits)
}

fn end_wait(state: &mut State, id: u64) -> bool {
    state
        .eval
        .as_mut()
        .and_then(|eval| eval.clock.as_mut())
        .is_some_and(|clock| clock.waiting(id, false, Instant::now()))
}

pub(super) enum Work {
    Invoke(Arc<Lease>, Call),
    Cancel(Arc<Lease>),
}

pub(super) fn dispatch(handler: Arc<dyn CallHandler>) -> io::Result<mpsc::SyncSender<Work>> {
    let (send, receive) = mpsc::sync_channel(Limits::MAX.pending_invokes * 2);
    thread::Builder::new()
        .name("vis-peer-dispatch".into())
        .spawn(move || {
            while let Ok(work) = receive.recv() {
                run(&*handler, work);
            }
        })?;
    Ok(send)
}

fn run(handler: &dyn CallHandler, work: Work) {
    match work {
        Work::Invoke(lease, call) => {
            let reply = CallReply {
                lease: Some(Arc::clone(&lease)),
            };
            if lease
                .core
                .upgrade()
                .is_some_and(|core| can_dispatch(&core.state(), &lease))
            {
                // The reply guard supplies a terminal error even if the handler unwinds.
                drop(std::panic::catch_unwind(std::panic::AssertUnwindSafe(
                    || handler.invoke(call, reply),
                )));
            }
        }
        Work::Cancel(lease) => {
            drop(std::panic::catch_unwind(std::panic::AssertUnwindSafe(
                || handler.cancel(lease.key, lease.id),
            )));
            lease.cancelled.store(true, Ordering::Release);
        }
    }
}

fn can_dispatch(state: &State, lease: &Arc<Lease>) -> bool {
    current(state, lease)
        && state
            .eval
            .as_ref()
            .and_then(|eval| eval.clock.as_ref())
            .is_some_and(|clock| !clock.expired(Instant::now()))
}

pub(super) fn cancel(dispatch: Option<&mpsc::SyncSender<Work>>, lease: &Arc<Lease>) {
    if !dispatch.is_some_and(|send| send.try_send(Work::Cancel(Arc::clone(lease))).is_ok()) {
        lease.cancelled.store(true, Ordering::Release);
    }
}

impl fmt::Debug for CallReply {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("CallReply").finish_non_exhaustive()
    }
}

pub(super) fn abort_all(state: &mut State) -> io::Result<()> {
    let mut result = Ok(());
    for (id, lease) in std::mem::take(&mut state.calls) {
        cancel(state.dispatch.as_ref(), &lease);
        result = result.and_then(|()| refuse(state, id, "cancelled", "Eval cancelled"));
    }
    result
}

fn refuse(state: &mut State, id: u64, code: &str, message: &str) -> io::Result<()> {
    let bytes = encode_error(id, &Fault::new(code, message), state.limits)?;
    answer(state, bytes)
}

fn answer(state: &mut State, bytes: Vec<u8>) -> io::Result<()> {
    state.urgent(Message {
        request: None,
        bytes,
    })
}

/// Give a call to the host. The peer sent it in `sent` bytes.
pub(super) fn invoke(
    core: &Arc<Core>,
    invoke: Invoke,
    charge: usize,
    sent: usize,
) -> io::Result<()> {
    let Invoke {
        id,
        eval,
        revision,
        tool,
        args,
        fold_span: evidence,
    } = invoke;
    let InvokeArgs::Inline(args) = args else {
        return Err(wire::violation());
    };
    let limits = core.state().limits;
    let fits = has_room(&args, sent, limits.args_bytes);
    let key = EvalKey {
        generation: core.generation,
        eval,
        revision,
    };
    let mut call = Call {
        key,
        id,
        tool,
        args,
        fold_span: None,
    };
    let charge = charge * 2;
    {
        let mut state = core.state();
        if let Some((code, message)) = admission(core, &mut state, &call, fits, charge)? {
            refuse(&mut state, id, code, message)?;
            core.changed.notify_all();
            return Ok(());
        }
        if let Some(span) = evidence
            && let Some(live) = &state.eval
        {
            call.fold_span = fold_span(span, &live.source, &call.args);
        }
        let lease = Arc::new(Lease {
            core: Arc::downgrade(core),
            _permit: Arc::clone(&core.permit),
            charge,
            key,
            id,
            cancelled: AtomicBool::new(false),
        });
        state.calls.insert(id, Arc::clone(&lease));
        state
            .dispatch
            .as_ref()
            .ok_or_else(|| wire::invalid("no invoke dispatcher"))?
            .try_send(Work::Invoke(lease, call))
            .map_err(|_| wire::invalid("invoke dispatcher overloaded"))?;
    }
    Ok(())
}

/// Whether the arguments have at most `most` bytes.
fn has_room(args: &Arguments, sent: usize, most: usize) -> bool {
    let Arguments { positional, named } = args;
    if named.is_empty() {
        wire::fits(positional, sent, most)
    } else if positional.is_empty() {
        wire::fits(named, sent, most)
    } else {
        wire::fits(&(positional, named), sent, most.saturating_add("[,]".len()))
    }
}

// Bad evidence must not change the result of an otherwise valid call.
fn fold_span(span: Range<usize>, source: &str, args: &Arguments) -> Option<Range<usize>> {
    /// The argument of a fold that a span can prove: the second one.
    #[derive(Deserialize)]
    struct Fold<'a> {
        gist: &'a str,
    }
    let gist = match args.positional.as_slice() {
        [_, Value::String(gist), ..] => gist,
        _ => Fold::deserialize(&args.named).ok()?.gist,
    };
    (!gist.is_empty() && source.get(span.clone())? == gist).then_some(span)
}

fn admission(
    core: &Core,
    state: &mut State,
    call: &Call,
    fits: bool,
    charge: usize,
) -> io::Result<Option<(&'static str, &'static str)>> {
    let live = state
        .eval
        .as_mut()
        .filter(|eval| {
            eval.clock.is_some() && eval.id == call.key.eval && eval.revision == call.key.revision
        })
        .ok_or_else(|| wire::invalid("invoke has no matching eval and revision"))?;
    if state.pending[&call.key.eval].result.is_some() {
        return Err(wire::invalid("invoke after terminal"));
    }
    if state.closed.is_some()
        || live.cancelled.is_some()
        || live
            .clock
            .as_ref()
            .is_some_and(|clock| clock.expired(Instant::now()))
    {
        return Ok(Some(("cancelled", "Eval is no longer admitting calls")));
    }
    if !fits {
        return Ok(Some(("limit", "Invoke exceeds argument bounds")));
    }
    if core.working_calls.load(Ordering::Acquire) >= state.limits.pending_invokes
        || core.work.load(Ordering::Acquire) + charge > state.limits.inbound_work_bytes / 2
    {
        return Ok(Some(("overload", "Invoke lane is full")));
    }
    core.working_calls.fetch_add(1, Ordering::AcqRel);
    core.work.fetch_add(charge, Ordering::AcqRel);
    Ok(None)
}

pub(super) fn invoke_cancel(
    core: &Core,
    InvokeCancel { id, eval, call }: InvokeCancel,
) -> io::Result<()> {
    let mut state = core.state();
    if state.eval.as_ref().is_none_or(|live| live.id != eval) || call >= id {
        return Err(wire::invalid("invalid invoke cancel target"));
    }
    let status = if let Some(lease) = state.calls.remove(&call) {
        end_wait(&mut state, call);
        cancel(state.dispatch.as_ref(), &lease);
        refuse(&mut state, call, "cancelled", "Invoke cancelled")?;
        CancelAnswer::Accepted
    } else {
        CancelAnswer::AlreadyDone
    };
    let body = &Body::Value(&status);
    let bytes = wire::encode(&Numbered { id, body }, state.limits)?;
    answer(&mut state, bytes)?;
    core.changed.notify_all();
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn inline_matches_wire_and_obeys_payload_and_envelope_limits() {
        let value = json!({"nested":["ł\n\"",null,12.5]});
        let mut limits = Limits {
            tool_result_bytes: serde_json::to_vec(&value).unwrap().len(),
            depth: 3,
            ..Limits::MAX
        };
        let CallResult::Inline(frame) = encode_call_result(123, Ok(&value), limits).unwrap() else {
            panic!()
        };
        assert_eq!(
            frame.strip_suffix(b"\n").unwrap(),
            json!({"id":123,"value":value}).to_string().as_bytes()
        );
        limits.depth -= 1;
        assert!(encode_call_result(123, Ok(&value), limits).is_err());
        limits.depth += 1;
        limits.tool_result_bytes -= 1;
        assert!(encode_call_result(123, Ok(&value), limits).is_err());
    }

    #[test]
    fn bulk_seals_exact_payload_without_line_ending() {
        let value = Value::String("x".repeat(bulk::CHUNK_BYTES));
        let expected = serde_json::to_vec(&value).unwrap();
        let CallResult::Bulk(blob) = encode_call_result(5, Ok(&value), Limits::MAX).unwrap() else {
            panic!()
        };
        assert_eq!(blob.text[blob.left], expected);
        assert_eq!(
            serde_json::from_slice::<Value>(&blob.header).unwrap(),
            json!({"id":5,"value_blob":bulk::seal(&expected)})
        );
    }
}
