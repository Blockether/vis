//! Explicit interactive Native launchers only. Never consult daemon discovery or a token.
pub mod agent;

use super::{
    Action, Body, Context, Invalid, Purpose, Terms, credentials,
    enrollment::{ClientPurpose, Surface, Target},
    millis,
    portal::hex,
};
use serde::Deserialize;
use std::time::SystemTime;
use vis_cli::{Arguments, GatewayClient, GatewayCommand, Globals, Name, Output};
use vis_contract::identity::{
    LOGIN_BEGIN_PATH, LOGIN_FINISH_PATH, LOGIN_RENEW_PATH, LoginBegin, LoginChallenge, LoginFinish,
    LoginResult,
};
use vis_crypto::jws::SigningPair;
use zeroize::Zeroizing;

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

/// Use as the GatewayClient of vis_cli::dispatch in a trusted launcher.
/// The application supplies the enrolled keys and pins, never the command line.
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
    /// Execute a CLI invocation in this pinned session. No daemon, local store,
    /// lease or command-line destination may replace the trusted channel.
    pub fn command(&mut self, args: impl IntoIterator<Item = String>) -> Output {
        execute_command(self, args)
    }

    pub fn login(
        channel: T,
        target: Target,
        epochs: [u64; 3],
        keys: &'a SigningPair,
    ) -> Result<Self, Invalid> {
        if target.surface != Surface::Native
            || target.client_purpose != ClientPurpose::Interactive
            || target.human == target.client
            || target.gateway == target.human
            || target.gateway == target.client
        {
            return Err(Invalid);
        }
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
            let begin = serde_json::to_vec(&LoginBegin { client }).map_err(|_| Invalid)?;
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
        let body = serde_json::to_vec(&finish).map_err(|_| Invalid)?;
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
            .checked_add(u64::try_from(super::LIFETIME.as_millis()).map_err(|_| Invalid)?)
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
            terms: Some(Terms::Credential(credentials::Terms {
                client_purpose: self.target.client_purpose,
                epochs: self.epochs,
                generation,
                human: *self.target.human.as_bytes(),
                refresh: prior.is_some(),
                surface: self.target.surface,
            })),
        };
        if serde_json::to_vec(&expected).map_err(|_| Invalid)? != document {
            return Err(Invalid);
        }
        generation.checked_add(1).ok_or(Invalid)
    }

    #[cfg(test)]
    pub(crate) fn test_generation(&self) -> u64 {
        self.access.as_ref().unwrap().generation
    }

    pub(crate) fn bearer(&self) -> Result<super::portal::Bearer, Invalid> {
        super::portal::Bearer::parse(&self.access.as_ref().ok_or(Invalid)?.header).ok_or(Invalid)
    }

    pub fn logout(&mut self) -> Result<(), Invalid> {
        #[derive(Deserialize)]
        struct Closed {
            closed: bool,
        }
        let old = self.access.take().ok_or(Invalid)?;
        let bytes = self
            .channel
            .post("/v1/identity/logout", Some(&old.header), b"{}")?;
        let Closed { closed } = serde_json::from_slice(&bytes).map_err(|_| Invalid)?;
        closed.then_some(()).ok_or(Invalid)
    }

    fn status(&mut self) -> Result<Status, Invalid> {
        #[derive(Deserialize)]
        struct Session {
            human: [u8; 32],
        }
        let header = &self.access.as_ref().ok_or(Invalid)?.header;
        let bytes = self
            .channel
            .post("/v1/identity/session", Some(header), b"{}")?;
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

struct Status {
    gateway: [u8; 32],
    device: [u8; 32],
}

impl Status {
    fn output(self) -> Output {
        Output::stdout(format!(
            "Gateway: {}\nAuthenticated native device: {}\n",
            hex(&self.gateway),
            hex(&self.device)
        ))
    }
}

fn execute_command(
    client: &mut impl GatewayClient,
    args: impl IntoIterator<Item = String>,
) -> Output {
    let (globals, command) = vis_cli::parse(args);
    let vis_cli::Command::Gateway(command, args) = command else {
        return Output::user_error("Expected a native gateway command.");
    };
    client.execute(&globals, command, args)
}

fn status_request(globals: &Globals, command: GatewayCommand, args: &Arguments) -> bool {
    command == GatewayCommand::Status
        && globals.gateway.is_none()
        && globals.gateway_token.is_none()
        && !args.flag(Name::Db)
}

impl<T: Pinned> GatewayClient for NativeClient<'_, T> {
    fn execute(&mut self, globals: &Globals, command: GatewayCommand, args: Arguments) -> Output {
        if status_request(globals, command, &args)
            && let Ok(out) = self.status()
        {
            return out.output();
        }
        Output::user_error("Native gateway request refused.")
    }
}
