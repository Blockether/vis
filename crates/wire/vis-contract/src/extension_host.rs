//! What an extension worker asks its host for, and the answers:
//! `contract/schema/extension-host.json`. The name of each service is a
//! [`HostService`](crate::worker::HostService).

include!("extension_host_gen.rs");

#[cfg(test)]
mod tests {
    use super::*;
    use crate::worker::StreamRead;
    use serde::{Serialize, de::DeserializeOwned};
    use serde_json::{Value, json};

    fn reads<T: DeserializeOwned + Serialize>(value: Value) -> bool {
        let read: Option<T> = serde_json::from_value(value.clone()).ok();
        read.is_some_and(|read| json!(read) == value)
    }

    #[test]
    fn a_payload_has_only_the_keys_of_its_operation() {
        for given in [
            json!({"op":"open","pattern":"a.*"}),
            json!({"op":"poll","id":"s","wait_ms":5}),
            json!({"id":"s","op":"close"}),
        ] {
            assert!(reads::<BusCall>(given.clone()), "{given}");
        }
        for wrong in [
            json!({"op":"close","id":"s","wait_ms":5}),
            json!({"op":"poll","id":"s","wait_ms":null}),
            json!({"op":"poll"}),
            json!({"op":"read","id":"s"}),
            json!(["close", "s"]),
        ] {
            assert!(!reads::<BusCall>(wrong.clone()), "{wrong}");
        }
        assert!(reads::<StreamRead>(json!({"kind":"end"})));
        assert!(!reads::<StreamRead>(json!({"kind":"end","data":"AA=="})));
    }

    #[test]
    fn a_verdict_stays_out_of_a_log() {
        let call = json!({"op":"validate","id":"f","validation_id":"v","verdict":"hunter2"});
        let call: InputCall = serde_json::from_value(call).unwrap();
        assert!(!format!("{call:?}").contains("hunter2"));
    }
}
