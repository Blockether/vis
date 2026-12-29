//! Bind the input door of a guest block to its session View.

use serde::Deserialize;
use serde_json::Value;
use vis_contract::foreign;
use vis_gateway_core::ApiError;
use vis_guest::runtime::{Object, services::SESSION_ASK_FORM};

pub(super) fn claims(name: &str) -> bool {
    name == SESSION_ASK_FORM
}

/// The form that the block asks to show. The host sets where it goes.
pub(super) fn package_request(args: Object) -> Result<Value, ApiError> {
    #[derive(Default, Deserialize)]
    #[serde(default)]
    struct Arguments {
        #[serde(deserialize_with = "foreign::fields")]
        request: Option<Object>,
    }
    let Arguments { request } = foreign::view(args);
    let mut body =
        request.ok_or_else(|| ApiError::new(400, "invalid-request", "Invalid input request."))?;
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
        let args = |value: Value| foreign::view(value);
        assert_eq!(
            package_request(args(
                json!({"request":{"session_id":"other","channel_id":"other",
                "channel_ids":["other"],"title":"Name"}})
            ))
            .unwrap(),
            json!({"title":"Name"})
        );
        for invalid in [json!({}), json!({"request":"text"})] {
            assert!(package_request(args(invalid)).is_err());
        }
    }
}
