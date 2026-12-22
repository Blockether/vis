//! Bind the local invoke router to the native session supervisor.

use super::*;
use vis_guest::native::session_peer::{
    supervise::{Call, CallHandler, CallReply, EvalKey},
    wire::PeerError,
};

impl From<EvalKey> for Ticket {
    fn from(key: EvalKey) -> Self {
        Self {
            generation: key.generation,
            eval: key.eval,
            revision: key.revision,
        }
    }
}

impl CallHandler for Bridge {
    fn invoke(&self, call: Call, reply: CallReply) {
        self.invoke(
            Invoke {
                ticket: call.key.into(),
                id: call.id,
                tool: call.tool,
                args: call.args,
                fold_span: call.fold_span,
            },
            Box::new(reply),
        );
    }

    fn cancel(&self, key: EvalKey, id: u64) {
        self.cancel(key.into(), id);
    }
}

impl Reply for CallReply {
    fn live(&self) -> bool {
        !self.is_cancelled()
    }

    fn waiting(&self, waiting: bool) {
        self.set_waiting(waiting);
    }

    fn encoder(&self) -> Option<ReplyEncoder> {
        CallReply::encoder(self)
    }

    fn finish(self: Box<Self>, result: Result<Output, ApiError>) {
        match result {
            Ok(Output::Prepared(encoded)) => (*self).send(encoded),
            Ok(Output::Value(value)) => (*self).finish(Ok(value)),
            Err(error) => (*self).finish(Err(peer_error(&error))),
        };
    }
}

fn peer_error(error: &ApiError) -> PeerError {
    let envelope = error.envelope();
    let mut data = envelope
        .get("error")
        .and_then(Value::as_object)
        .cloned()
        .unwrap_or_default();
    let mut code = take_text(&mut data, "type", "tool-failed");
    code.truncate(code.floor_char_boundary(128));
    let mut message = take_text(&mut data, "message", "Host call failed.");
    message.truncate(message.floor_char_boundary(65_536));
    PeerError {
        code,
        message,
        data: (!data.is_empty()).then_some(Value::Object(data)),
    }
}

fn take_text(data: &mut Object, key: &str, fallback: &str) -> String {
    match data.remove(key) {
        Some(Value::String(text)) if !text.is_empty() => text,
        _ => fallback.into(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_named_argument_fault_reaches_the_runtime_with_its_fix() {
        let error = ApiError::new(
            400,
            "invalid-arguments",
            "Invalid session service arguments: /mode - mode=\"one\" waits for one handle, 3 given. Use mode=\"first\" to wait on several handles.",
        );
        let fault = peer_error(&error);
        assert_eq!(fault.code, "invalid-arguments");
        assert_eq!(fault.message, error.envelope()["error"]["message"]);
        assert!(
            fault.message.contains("mode=\"first\""),
            "{}",
            fault.message
        );
        assert_eq!(fault.data, None);
    }
}
