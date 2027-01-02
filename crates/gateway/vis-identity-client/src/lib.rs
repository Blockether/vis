//! Native interactive device sessions. The trusted host owns keys and transport.
mod enrollment;
#[cfg(test)]
mod tests;

pub use enrollment::{MAX_EVIDENCE, enroll, verify_genesis};
use serde::Deserialize;
use std::time::SystemTime;
use vis_codec::etag::hex;
use vis_contract::identity::proof::{
    Action, Body, ClientPurpose, Credential, LIFETIME, Surface, Terms,
};
use vis_contract::identity::{
    LOGIN_BEGIN_PATH, LOGIN_FINISH_PATH, LOGIN_RENEW_PATH, LOGOUT_PATH, LoginBegin, LoginChallenge,
    LoginFinish, LoginResult, SESSION_PATH,
};
use vis_crypto::{
    IdentityId,
    jws::{Context, Invalid, Purpose, SigningPair},
};
use zeroize::Zeroizing;

/// The host pins both axes independently of the peer and submitted proofs.
/// Neither attests the runtime. A different use requires a new enrollment.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Target {
    pub gateway: IdentityId,
    pub human: IdentityId,
    pub client: IdentityId,
    pub surface: Surface,
    pub client_purpose: ClientPurpose,
}

impl Target {
    fn validate(self) -> Result<(), Invalid> {
        if self.surface != Surface::Native
            || self.client_purpose != ClientPurpose::Interactive
            || self.human == self.client
            || self.gateway == self.human
            || self.gateway == self.client
        {
            return Err(Invalid);
        }
        Ok(())
    }

    pub fn enrollment(
        self,
        client_nonce: [u8; 32],
        gateway_epoch: u64,
        human_epoch: u64,
    ) -> vis_contract::identity::proof::Enrollment {
        vis_contract::identity::proof::Enrollment {
            client_nonce,
            client_purpose: self.client_purpose,
            gateway_epoch,
            human: *self.human.as_bytes(),
            human_epoch,
            surface: self.surface,
        }
    }
}

/// The launcher owns one authenticated channel to the pinned gateway. POST once,
/// bounded JSON, no redirects, logging, retries or legacy headers. Reject non-200.
pub trait Pinned {
    fn post(
        &mut self,
        path: &'static str,
        authorization: Option<&str>,
        body: &[u8],
    ) -> Result<Vec<u8>, Invalid>;
}

/// Exact wire bytes are reconstructed from local pins, not deserialized as authority.
#[derive(Deserialize)]
struct ChallengeInput {
    issued_at: u64,
    nonce: [u8; 32],
    credential: Generation,
}
#[derive(Deserialize)]
struct Generation {
    generation: u64,
}

struct Access {
    header: Zeroizing<String>,
    generation: u64,
}

/// One session bound to the enrolled device, gateway and person.
pub struct NativeClient<'a, T> {
    channel: T,
    target: Target,
    epochs: [u64; 3],
    keys: &'a SigningPair,
    access: Option<Access>,
}

impl<T> std::fmt::Debug for NativeClient<'_, T> {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.write_str("NativeClient(..)")
    }
}

impl<'a, T: Pinned> NativeClient<'a, T> {
    pub fn login(
        channel: T,
        target: Target,
        epochs: [u64; 3],
        keys: &'a SigningPair,
    ) -> Result<Self, Invalid> {
        target.validate()?;
        let mut client = Self {
            channel,
            target,
            epochs,
            keys,
            access: None,
        };
        client.exchange(None)?;
        Ok(client)
    }

    /// A failed or ambiguous rotation leaves no usable local session.
    pub fn renew(&mut self) -> Result<(), Invalid> {
        let prior = self.access.take().ok_or(Invalid)?;
        self.exchange(Some(prior))
    }

    fn exchange(&mut self, prior: Option<Access>) -> Result<(), Invalid> {
        let client = *self.target.client.as_bytes();
        let bytes = if let Some(old) = &prior {
            self.channel
                .post(LOGIN_RENEW_PATH, Some(&old.header), b"{}")?
        } else {
            let begin = vis_codec::json::to_vec(&LoginBegin { client }).map_err(|_| Invalid)?;
            self.channel.post(LOGIN_BEGIN_PATH, None, &begin)?
        };
        let LoginChallenge { attempt, document } =
            serde_json::from_slice(&bytes).map_err(|_| Invalid)?;
        let generation = self.validate(document.as_bytes(), prior.as_ref())?;
        let proof = self.keys.sign(
            Context {
                signer: self.target.client,
                epoch: self.epochs[2],
                purpose: Purpose::ClientProof,
            },
            document.as_bytes(),
        )?;
        let finish = LoginFinish {
            attempt,
            proof: String::from_utf8(proof).map_err(|_| Invalid)?,
        };
        let body = vis_codec::json::to_vec(&finish).map_err(|_| Invalid)?;
        let result = Zeroizing::new(self.channel.post(LOGIN_FINISH_PATH, None, &body)?);
        let LoginResult { ticket } = serde_json::from_slice(&result).map_err(|_| Invalid)?;
        let header = Zeroizing::new(format!("Vis-Identity {}.{}", hex(&client), ticket.as_str()));
        if prior.is_some_and(|old| old.header == header) {
            return Err(Invalid);
        }
        self.access = Some(Access { generation, header });
        Ok(())
    }

    fn validate(&self, document: &[u8], prior: Option<&Access>) -> Result<u64, Invalid> {
        if document.len() > 2048 {
            return Err(Invalid);
        }
        let ChallengeInput {
            issued_at,
            nonce,
            credential: Generation { generation },
        } = serde_json::from_slice(document).map_err(|_| Invalid)?;
        let expires_at = issued_at
            .checked_add(u64::try_from(LIFETIME.as_millis()).map_err(|_| Invalid)?)
            .ok_or(Invalid)?;
        if generation == 0
            || prior.is_some_and(|old| old.generation != generation)
            || !(issued_at..expires_at).contains(&millis(SystemTime::now())?)
        {
            return Err(Invalid);
        }
        let expected = Body {
            action: Action::Authenticate,
            client: self.target.client.as_bytes(),
            epoch: self.epochs[2],
            expires_at,
            gateway: self.target.gateway.as_bytes(),
            issued_at,
            nonce,
            terms: Some(Terms::Credential(Credential {
                client_purpose: self.target.client_purpose,
                epochs: self.epochs,
                generation,
                human: *self.target.human.as_bytes(),
                refresh: prior.is_some(),
                surface: self.target.surface,
            })),
        };
        if vis_codec::json::to_vec(&expected).map_err(|_| Invalid)? != document {
            return Err(Invalid);
        }
        generation.checked_add(1).ok_or(Invalid)
    }

    pub fn generation(&self) -> Result<u64, Invalid> {
        self.access
            .as_ref()
            .map(|access| access.generation)
            .ok_or(Invalid)
    }

    /// Only for requests to the same pinned endpoint. Never send to a UI or a worker.
    pub fn authorization(&self) -> Result<&str, Invalid> {
        self.access
            .as_ref()
            .map(|access| access.header.as_str())
            .ok_or(Invalid)
    }

    pub fn logout(&mut self) -> Result<(), Invalid> {
        #[derive(Deserialize)]
        struct Closed {
            closed: bool,
        }
        let old = self.access.take().ok_or(Invalid)?;
        let bytes = self.channel.post(LOGOUT_PATH, Some(&old.header), b"{}")?;
        let Closed { closed } = serde_json::from_slice(&bytes).map_err(|_| Invalid)?;
        closed.then_some(()).ok_or(Invalid)
    }

    pub fn status(&mut self) -> Result<Status, Invalid> {
        #[derive(Deserialize)]
        struct Session {
            human: [u8; 32],
        }
        let header = &self.access.as_ref().ok_or(Invalid)?.header;
        let bytes = self.channel.post(SESSION_PATH, Some(header), b"{}")?;
        let Session { human } = serde_json::from_slice(&bytes).map_err(|_| Invalid)?;
        if &human != self.target.human.as_bytes() {
            return Err(Invalid);
        }
        Ok(Status {
            gateway: *self.target.gateway.as_bytes(),
            device: *self.target.client.as_bytes(),
        })
    }
}

#[derive(Debug)]
pub struct Status {
    pub gateway: [u8; 32],
    pub device: [u8; 32],
}

pub fn millis(time: SystemTime) -> Result<u64, Invalid> {
    let value = time
        .duration_since(SystemTime::UNIX_EPOCH)
        .map_err(|_| Invalid)?
        .as_millis();
    u64::try_from(value).map_err(|_| Invalid)
}
