//! Canonical signed identity documents. Field order is part of the proof.
use serde::{Deserialize, Serialize};
use std::time::Duration;

pub const LIFETIME: Duration = Duration::from_secs(60);

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "lowercase")]
pub enum Action {
    Enroll,
    Authenticate,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize, Serialize)]
#[serde(rename_all = "lowercase")]
pub enum Surface {
    Browser,
    Tui,
    Native,
}

/// Approved use, not a signature domain, a grant or an identity kind.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize, Serialize)]
#[serde(rename_all = "lowercase")]
pub enum ClientPurpose {
    Interactive,
    Automation,
    Service,
}

#[derive(Debug, Serialize)]
pub struct Credential {
    pub client_purpose: ClientPurpose,
    pub epochs: [u64; 3],
    pub generation: u64,
    pub human: [u8; 32],
    pub refresh: bool,
    pub surface: Surface,
}

#[derive(Debug, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Enrollment {
    pub client_nonce: [u8; 32],
    pub client_purpose: ClientPurpose,
    pub gateway_epoch: u64,
    pub human: [u8; 32],
    pub human_epoch: u64,
    pub surface: Surface,
}

#[derive(Serialize)]
pub struct Invitation {
    pub enrollment: Enrollment,
    pub expires_at: u64,
    pub link: String,
    pub pinned_human: Option<[u8; 32]>,
}

#[derive(Debug, Serialize)]
#[serde(rename_all = "lowercase")]
pub enum Terms {
    Credential(Credential),
    Enrollment(Enrollment),
    // Flattened between client and epoch in the signed document.
    #[serde(rename = "client_invitation")]
    Invitation(Invitation),
}

#[derive(Debug, Serialize)]
pub struct Body<'a> {
    pub action: Action,
    pub client: &'a [u8; 32],
    #[serde(flatten)]
    pub terms: Option<Terms>,
    pub epoch: u64,
    pub expires_at: u64,
    pub gateway: &'a [u8; 32],
    pub issued_at: u64,
    pub nonce: [u8; 32],
}

pub const DEVICE_BEGIN: &str = "/v1/identity/device/begin";
pub const DEVICE_FINISH: &str = "/v1/identity/device/finish";

#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct BeginDevice<S> {
    pub secret: S,
    pub client: S,
    pub nonce: [u8; 32],
}

#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct DeviceApproval {
    pub number: String,
}

impl std::fmt::Debug for Invitation {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.write_str("Invitation(..)")
    }
}

impl<S> std::fmt::Debug for BeginDevice<S> {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.write_str("BeginDevice(..)")
    }
}

impl std::fmt::Debug for DeviceApproval {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.write_str("DeviceApproval(..)")
    }
}
