//! Bind the input door of a guest block to its session View.

use serde_json::Value;
use vis_gateway_core::ApiError;
use vis_guest::HostArguments;
use vis_guest::native::SESSION_ASK_FORM;

pub(super) use vis_guest::runtime::services::input_binding as binding;

pub(super) fn claims(name: &str) -> bool {
    name == SESSION_ASK_FORM
}

pub(super) fn package_request(mut args: HostArguments) -> Result<Value, ApiError> {
    let invalid = || ApiError::new(400, "invalid-request", "Invalid input request.");
    let mut params = args.kwargs.take().ok_or_else(invalid)?;
    if !args.args.is_empty() || params.len() != 1 {
        return Err(invalid());
    }
    let Some(Value::Object(mut body)) = params.remove("request") else {
        return Err(invalid());
    };
    for key in ["session_id", "channel_id", "channel_ids"] {
        body.remove(key);
    }
    Ok(Value::Object(body))
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn package_input_uses_only_the_bound_session_and_host_channels() {
        let args = |value: Value| HostArguments {
            session: None,
            args: vec![],
            kwargs: value.as_object().cloned(),
            tool_args: None,
            call_display: None,
        };
        assert_eq!(
            package_request(args(
                json!({"request":{"session_id":"other","channel_id":"other",
                "channel_ids":["other"],"title":"Name"}})
            ))
            .unwrap(),
            json!({"title":"Name"})
        );
        for invalid in [
            json!({}),
            json!({"request":"text"}),
            json!({"request":{},"extra":true}),
        ] {
            assert!(package_request(args(invalid)).is_err());
        }
    }
}
