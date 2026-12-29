//! Bind the local invoke router to the native session supervisor.

use super::*;
use vis_contract::worker::Fault;
use vis_tools::worker::host::session_peer::supervise::{Call, CallHandler, CallReply, EvalKey};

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

/// The error as the code of a block reads it: its name, its message, and the rest as data.
fn peer_error(error: &ApiError) -> Fault {
    #[derive(Default, Deserialize)]
    #[serde(default)]
    struct Fields {
        #[serde(rename = "type", deserialize_with = "foreign::filled")]
        code: Option<String>,
        #[serde(deserialize_with = "foreign::filled")]
        message: Option<String>,
        #[serde(flatten)]
        rest: Object,
    }
    let Fields {
        code,
        message,
        rest,
    } = foreign::view(error.fields());
    let short = |text: Option<String>, limit: usize, fallback: &str| {
        let mut text = text.unwrap_or_else(|| fallback.into());
        text.truncate(text.floor_char_boundary(limit));
        text
    };
    Fault {
        code: short(code, 128, "tool-failed"),
        message: short(message, 65_536, "Host call failed."),
        data: (!rest.is_empty()).then_some(Value::Object(rest)),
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
