//! The wire contract of the identity portal. `vis-gen` writes the login types.
pub mod proof;

pub use crate::routes_gen::{
    V1_IDENTITY_LOGIN_BEGIN_PATH as LOGIN_BEGIN_PATH,
    V1_IDENTITY_LOGIN_FINISH_PATH as LOGIN_FINISH_PATH,
    V1_IDENTITY_LOGIN_RENEW_PATH as LOGIN_RENEW_PATH, V1_IDENTITY_LOGOUT_PATH as LOGOUT_PATH,
    V1_IDENTITY_SESSION_PATH as SESSION_PATH,
};

/// The bytes of a device identifier or a login attempt identifier.
pub type LoginBytes = [u8; 32];

/// A device login ticket in the only form accepted on the wire: 128 lowercase hex digits.
#[derive(Clone, Eq, PartialEq, serde::Serialize, serde::Deserialize)]
#[serde(try_from = "String")]
pub struct LoginTicket(String);

impl LoginTicket {
    #[must_use]
    pub fn as_str(&self) -> &str {
        &self.0
    }
}

impl TryFrom<String> for LoginTicket {
    type Error = &'static str;

    fn try_from(text: String) -> Result<Self, Self::Error> {
        if text.len() == 128
            && text
                .bytes()
                .all(|byte| matches!(byte, b'0'..=b'9' | b'a'..=b'f'))
        {
            Ok(Self(text))
        } else {
            Err("expected a login ticket with 128 lowercase hexadecimal digits")
        }
    }
}

impl core::fmt::Debug for LoginTicket {
    fn fmt(&self, out: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        out.write_str("LoginTicket(..)")
    }
}

include!("identity_gen.rs");

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn identity_login_paths_do_not_enter_core_admission() {
        for path in [
            LOGIN_BEGIN_PATH,
            LOGIN_FINISH_PATH,
            LOGIN_RENEW_PATH,
            SESSION_PATH,
            LOGOUT_PATH,
        ] {
            assert!(crate::routes::find(path).is_none());
        }
    }

    #[test]
    fn identity_login_types_keep_fixed_byte_arrays() {
        let bytes = [255; 32];
        let array = serde_json::to_string(&bytes).unwrap();
        let begin: LoginBegin = serde_json::from_str(&format!(r#"{{"client":{array}}}"#)).unwrap();
        assert_eq!(begin.client, bytes);
        let challenge = LoginChallenge {
            attempt: bytes,
            document: "challenge".into(),
        };
        assert_eq!(
            serde_json::to_string(&challenge).unwrap(),
            format!(r#"{{"attempt":{array},"document":"challenge"}}"#)
        );
        for invalid in [vec![0; 31], vec![0; 33], vec![256; 32]] {
            let array = serde_json::to_string(&invalid).unwrap();
            let body = format!(r#"{{"client":{array}}}"#);
            assert!(serde_json::from_str::<LoginBegin>(&body).is_err());
            let body = format!(r#"{{"attempt":{array},"document":"challenge"}}"#);
            assert!(serde_json::from_str::<LoginChallenge>(&body).is_err());
            let body = format!(r#"{{"attempt":{array},"proof":"private-proof"}}"#);
            assert!(serde_json::from_str::<LoginFinish>(&body).is_err());
        }
    }

    #[test]
    fn identity_login_finish_does_not_log_proof_or_ticket() {
        let array = serde_json::to_string(&[255u8; 32]).unwrap();
        let body = format!(r#"{{"attempt":{array},"proof":"private-proof"}}"#);
        let finish: LoginFinish = serde_json::from_str(&body).unwrap();
        assert_eq!(finish.proof, "private-proof");
        assert!(!format!("{finish:?}").contains(&finish.proof));

        let ticket = "0123456789abcdef".repeat(8);
        let body = format!(r#"{{"ticket":"{ticket}"}}"#);
        let result: LoginResult = serde_json::from_str(&body).unwrap();
        assert_eq!(result.ticket.as_str(), ticket);
        assert_eq!(serde_json::to_string(&result).unwrap(), body);
        assert!(!format!("{result:?}").contains(&ticket));

        for bad in [
            "0".repeat(127),
            "0".repeat(129),
            "A".repeat(128),
            "g".repeat(128),
        ] {
            let body = format!(r#"{{"ticket":"{bad}"}}"#);
            assert!(serde_json::from_str::<LoginResult>(&body).is_err());
        }
    }
}
