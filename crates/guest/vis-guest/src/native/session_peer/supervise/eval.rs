use super::*;

impl Session {
    /// Register a cancellable eval before encoding or handing it to the writer.
    /// The caller holds session activation across this operation and any capture.
    pub fn eval(
        &self,
        source: &str,
        name: Option<&str>,
        foreground: Duration,
    ) -> Result<EvalReport> {
        self.eval_with(source, name, foreground, |_| Ok(()))
    }

    /// Register the host scope for the exact ticket before it can reach the peer.
    pub fn eval_with(
        &self,
        source: &str,
        name: Option<&str>,
        foreground: Duration,
        prepare: impl FnOnce(EvalKey) -> Result<()>,
    ) -> Result<EvalReport> {
        let _op = self.operation()?;
        let source: Arc<str> = Arc::from(source);
        let id = self.reserve_eval(Arc::clone(&source), foreground)?;
        let deadline = Instant::now() + START_LIMIT;
        let revision = self.core.state().revision;
        let prepare = prepare(EvalKey {
            generation: self.core.generation,
            eval: id,
            revision,
        });
        if let Err(error) = prepare.and_then(|()| self.submit_eval(id, source, name)) {
            let mut state = self.core.state();
            // Cancel during encoding wins over an outbound validation error.
            if state
                .eval
                .as_ref()
                .is_some_and(|eval| eval.cancelled.is_none())
            {
                state.eval = None;
                return Err(error);
            }
        }
        Ok(self.await_eval(id, deadline))
    }

    pub(super) fn reserve_eval(&self, source: Arc<str>, foreground: Duration) -> Result<u64> {
        let mut state = self.core.state();
        state.check_open()?;
        if state.revision == 0 || source.len() > state.limits.source_bytes {
            return Err(wire::invalid("eval not configured or source exceeds limit").into());
        }
        let id = state.next()?;
        state.eval = Some(Eval {
            id,
            revision: state.revision,
            clock: None,
            foreground,
            cancelled: None,
            invokes: 0,
            last_seq: 0,
            bytes: 0,
            output: Vec::new(),
            truncated: false,
            source,
            bulk_ready: true,
        });
        Ok(id)
    }

    pub(super) fn submit_eval(&self, id: u64, source: Arc<str>, name: Option<&str>) -> Result<()> {
        let (revision, limits) = {
            let state = self.core.state();
            (state.revision, state.limits)
        };
        let transfer = if source.len() > limits.source_inline_bytes {
            if self.endpoint.is_none() {
                return Err(wire::invalid("eval bulk endpoint unavailable").into());
            }
            Some((bulk::token()?, bulk::seal(source.as_bytes())))
        } else {
            None
        };
        let reference = if let Some((token, seal)) = &transfer {
            json!({"blob":{"token":token,"bytes":seal.bytes,"sha256":seal.sha256}})
        } else {
            json!({"text":source.as_ref()})
        };
        let mut frame = json!({"id":id,"op":"eval","revision":revision,"source":reference});
        if let Some(name) = name {
            frame["name"] = name.into();
        }
        wire::validate("eval", &frame)?;
        let bytes = wire::encode(&frame, limits)?;
        {
            let mut state = self.core.state();
            state.check_open()?;
            let eval = state.eval.as_mut().expect("reserved eval");
            if eval.cancelled.is_some() {
                return Ok(());
            }
            eval.bulk_ready = transfer.is_none();
            state.register(id, "eval_reply", bytes);
            state.used = true;
            self.core.changed.notify_all();
        }
        if let Some((token, seal)) = transfer {
            self.send_eval_blob(id, token, seal, source);
        }
        Ok(())
    }

    fn send_eval_blob(&self, id: u64, token: String, seal: Seal, source: Arc<str>) {
        let core = Arc::clone(&self.core);
        let endpoint = self.endpoint.as_ref().expect("checked bulk endpoint");
        let listener = match endpoint.listener.try_clone() {
            Ok(listener) => listener,
            Err(error) => {
                self.core.fail(error.to_string());
                return;
            }
        };
        let started = thread::Builder::new()
            .name("vis-peer-eval-blob".into())
            .spawn(move || {
                let deadline = Instant::now() + START_LIMIT;
                let stream = bulk::bind(&listener, &token, deadline, || core.state().check_open());
                if let Err(error) = stream.and_then(|stream| {
                    bulk::send(stream, source.as_bytes(), &seal, deadline)
                        .map_err(SessionError::from)
                }) {
                    core.fail(error.to_string());
                    return;
                }
                if let Some(eval) = core.state().eval.as_mut().filter(|eval| eval.id == id) {
                    eval.bulk_ready = true;
                }
                core.changed.notify_all();
            });
        if let Err(error) = started {
            self.core.fail(error.to_string());
        }
    }

    /// First interrupt wins. An unsent ticket is removed without sending a frame.
    pub fn interrupt(&self, reason: InterruptReason) -> Result<bool> {
        let mut state = self.core.state();
        state.check_open()?;
        let result = cancel_eval(&mut state, reason);
        drop(state);
        self.core.changed.notify_all();
        if let Err(error) = &result {
            self.core.fail(error.to_string());
        }
        result
    }

    pub(super) fn await_eval(&self, id: u64, queued_deadline: Instant) -> EvalReport {
        let core = &self.core;
        let mut state = core.state();
        let (result, mut reusable, incomplete) = loop {
            let now = Instant::now();
            if let Some(reason) = state.closed.clone() {
                break (Err(SessionError::Lost(reason)), false, true);
            }
            if let Some(done) = completed(&mut state, id) {
                break done;
            }
            let eval = state.eval.as_ref().expect("active eval");
            let deadline = eval
                .cancelled
                .map(|cancelled| cancelled.expires)
                .or_else(|| eval.clock.as_ref().map(Clock::deadline))
                .unwrap_or(queued_deadline);
            if now < deadline {
                state = core.deadline(state, deadline);
            } else if eval.cancelled.is_some() || eval.clock.is_none() {
                break (
                    Err(SessionError::Lost(
                        "no reusable eval proof before deadline".into(),
                    )),
                    false,
                    true,
                );
            } else if let Err(error) = cancel_eval(&mut state, InterruptReason::Deadline) {
                break (Err(error), false, true);
            } else {
                core.changed.notify_all();
            }
        };
        let eval = state.eval.take().expect("active eval");
        state.pending.remove(&id);
        if let Some(interrupt) = eval.cancelled.and_then(|c| c.interrupt) {
            state.pending.remove(&interrupt);
        }
        drop(state);
        let truncated =
            eval.truncated || result.as_ref().ok().is_some_and(|v| v["truncated"] == true);
        let mut result = result;
        if !reusable {
            core.fail("eval did not prove reusable state");
            if let Err(error) = core.reap() {
                result = Err(error);
            }
        } else if !core.alive() {
            reusable = false;
        }
        EvalReport {
            result,
            cancelled: eval.cancelled.map(|c| c.reason),
            reusable,
            output: eval.output,
            truncated,
            incomplete,
        }
    }
}

fn completed(state: &mut State, id: u64) -> Option<(Result<Value>, bool, bool)> {
    let eval = state.eval.as_ref()?;
    if let Some(cancelled) = eval.cancelled {
        match cancelled.interrupt {
            None if eval.clock.is_none() => return Some((Err(cancel_error()), true, false)),
            Some(interrupt) => match &state.pending.get(&interrupt)?.result {
                None => return None,
                Some(Err(_)) => {
                    return Some((
                        Err(SessionError::Lost("peer refused interrupt".into())),
                        false,
                        true,
                    ));
                }
                Some(Ok(_)) => {}
            },
            None => {}
        }
    }
    if !eval.bulk_ready {
        return None;
    }
    let body = state.pending.get_mut(&id)?.result.take()?;
    let reusable = body.as_ref().is_ok_and(|value| value["reusable"] == true);
    let result = if eval.cancelled.is_some() {
        Err(cancel_error())
    } else {
        body.map_err(SessionError::Peer)
    };
    Some((result, reusable, !reusable))
}

fn cancel_error() -> SessionError {
    SessionError::Peer(PeerError::new("cancelled", "Eval cancelled"))
}

fn cancel_eval(state: &mut State, reason: InterruptReason) -> Result<bool> {
    let Some(eval) = state.eval.as_ref() else {
        return Ok(false);
    };
    let id = eval.id;
    if eval.cancelled.is_some() || state.pending.get(&id).is_some_and(|p| p.result.is_some()) {
        return Ok(false);
    }
    let expires = Instant::now()
        + if state.calls.is_empty() {
            GRACE
        } else {
            CALL_GRACE
        };
    let sent = eval.clock.is_some();
    // Fence host completion and parked credit before the cancel frame is visible.
    let cancel = Cancelled {
        reason,
        expires,
        interrupt: None,
    };
    state.eval.as_mut().expect("active eval").cancelled = Some(cancel);
    if sent {
        calls::abort_all(state)?;
        let irq = state.next()?;
        let bytes = wire::encode(
            &json!({"id":irq,"op":"interrupt","eval":id,"reason":reason.wire()}),
            state.limits,
        )?;
        state.urgent(Message {
            request: Some(irq),
            bytes,
        })?;
        state.pending.insert(
            irq,
            Pending {
                def: "cancel_reply",
                sent: false,
                result: None,
            },
        );
        state.eval.as_mut().expect("active eval").cancelled = Some(Cancelled {
            interrupt: Some(irq),
            ..cancel
        });
    } else {
        state.normal = None;
        state.pending.remove(&id);
    }
    Ok(true)
}
