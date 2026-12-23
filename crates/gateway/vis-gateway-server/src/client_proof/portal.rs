//! JSON operations of one activated gateway. The HTTP layer checks the origin
//! and hides the reason of every refusal.
use super::{
    Invalid,
    credentials::Credential,
    enrollment::Target,
    site::{Installation, Site, people::Person},
};
use serde::{Deserialize, de::DeserializeOwned};
use serde_json::{Value, json};
use vis_gateway_core::membership::Role;
use vis_store_sqlite::ownership::session::browse::Item;
use zeroize::Zeroizing;

/// One device and its ticket, sent with every request after login.
pub(crate) struct Bearer {
    client: [u8; 32],
    ticket: Zeroizing<[u8; 64]>,
}

fn unhex<const N: usize>(text: &str) -> Option<[u8; N]> {
    let digit = |b: u8| {
        char::from(b)
            .to_digit(16)
            .and_then(|n| u8::try_from(n).ok())
    };
    let mut out = [0; N];
    if text.len() != 2 * N {
        return None;
    }
    for (byte, pair) in out.iter_mut().zip(text.as_bytes().as_chunks::<2>().0) {
        *byte = digit(pair[0])? << 4 | digit(pair[1])?;
    }
    Some(out)
}

fn hex(bytes: &[u8]) -> String {
    use std::fmt::Write;
    bytes.iter().fold(String::new(), |mut out, byte| {
        let _ = write!(out, "{byte:02x}");
        out
    })
}

impl Bearer {
    pub(crate) fn parse(header: &str) -> Option<Self> {
        let (client, ticket) = header.strip_prefix("Vis-Identity ")?.split_once('.')?;
        Some(Self {
            client: unhex(client)?,
            ticket: Zeroizing::new(unhex(ticket)?),
        })
    }
}

pub(crate) trait Portal {
    fn call(
        &mut self,
        operation: &str,
        bearer: Option<Bearer>,
        body: &[u8],
    ) -> Result<Value, Invalid>;
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct BeginClaim {
    secret: [u8; 32],
    human: String,
    client: String,
    nonce: [u8; 32],
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct FinishClaim {
    attempt: [u8; 32],
    owner: String,
    human: String,
    client: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct BeginLogin {
    client: [u8; 32],
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct FinishLogin {
    attempt: [u8; 32],
    proof: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct BeginJoin {
    scan: String,
    human: String,
    client: String,
    nonce: [u8; 32],
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct FinishJoin {
    attempt: [u8; 32],
    human: String,
    client: String,
    name: Option<String>,
    profile: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Scan {
    scan: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Remove {
    human: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct OpenPersonal {
    offset: u32,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct NewSession {
    project: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct OpenHistory {
    project: String,
    session: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Decide {
    request: String,
    allow: bool,
}

fn role(role: Role) -> &'static str {
    match role {
        Role::Owner => "Owner",
        Role::Admin => "Admin",
        Role::Member => "Member",
        Role::Guest => "Guest",
    }
}

fn read<T: DeserializeOwned>(body: &[u8]) -> Result<T, Invalid> {
    serde_json::from_slice(body).map_err(|_| Invalid)
}

fn empty(body: &[u8]) -> Result<(), Invalid> {
    (body == b"{}").then_some(()).ok_or(Invalid)
}

fn text(document: Vec<u8>) -> Result<String, Invalid> {
    String::from_utf8(document).map_err(|_| Invalid)
}

impl<I: Installation> Portal for Site<I> {
    fn call(
        &mut self,
        operation: &str,
        bearer: Option<Bearer>,
        body: &[u8],
    ) -> Result<Value, Invalid> {
        // An operation before login never carries a ticket.
        match (operation, bearer) {
            ("status", None) => {
                empty(body)?;
                Ok(json!({"gateway": self.gateway().as_bytes(), "claimed": self.claimed()}))
            }
            ("claim/begin", None) => {
                let input: BeginClaim = read(body)?;
                let evidence = [input.human.into_bytes(), input.client.into_bytes()];
                let (attempt, document) =
                    self.begin_claim(Zeroizing::new(input.secret), evidence, input.nonce)?;
                Ok(json!({"attempt": attempt, "document": text(document)?}))
            }
            ("claim/finish", None) => {
                let FinishClaim {
                    attempt,
                    owner,
                    human,
                    client,
                } = read(body)?;
                self.finish_claim(
                    &attempt,
                    owner.as_bytes(),
                    human.as_bytes(),
                    client.as_bytes(),
                )?;
                Ok(json!({"claimed": true}))
            }
            ("login/begin", None) => {
                let BeginLogin { client } = read(body)?;
                let (attempt, document) = self.begin_login(&client)?;
                Ok(json!({"attempt": attempt, "document": text(document)?}))
            }
            ("login/finish", None) => {
                let FinishLogin { attempt, proof } = read(body)?;
                let credential = self.finish_login(&attempt, proof.as_bytes())?;
                Ok(json!({"ticket": hex(credential.ticket())}))
            }
            ("session", Some(Bearer { client, ticket })) => {
                empty(body)?;
                let (_, target, _) = self.resume(&client, &ticket)?;
                Ok(json!({"human": target.human.as_bytes()}))
            }
            ("logout", Some(Bearer { client, ticket })) => {
                empty(body)?;
                let (state, _, credential) = self.resume(&client, &ticket)?;
                state.authority.logout(&credential)?;
                Ok(json!({"closed": true}))
            }
            ("join/begin", None) => {
                let input: BeginJoin = read(body)?;
                let evidence = [input.human.into_bytes(), input.client.into_bytes()];
                let joining = self.begin_join(&input.scan, evidence, input.nonce)?;
                Ok(json!({
                    "attempt": joining.attempt,
                    "document": text(joining.document)?,
                    "epoch": joining.epoch,
                    "expires_at": joining.expires_at,
                }))
            }
            ("join/finish", None) => {
                let input: FinishJoin = read(body)?;
                let proofs = [input.human.as_bytes(), input.client.as_bytes()];
                let receipt =
                    self.finish_join(&input.attempt, proofs, input.name, input.profile)?;
                Ok(json!({"receipt": receipt}))
            }
            ("personal", Some(Bearer { client, ticket })) => {
                let OpenPersonal { offset } = read(body)?;
                let (_, target, credential) = self.resume(&client, &ticket)?;
                let (personal, page) = self.personal(target, &credential, offset)?;
                let rows = page.items.into_iter().filter_map(|item| match item {
                    Item::Session { id, title } => Some(json!({"id": id, "title": title})),
                    _ => None,
                });
                Ok(json!({
                    "id": personal.id,
                    "total": page.total,
                    "sessions": rows.collect::<Vec<_>>(),
                }))
            }
            ("personal/session", Some(Bearer { client, ticket })) => {
                let NewSession { project } = read(body)?;
                let (_, target, credential) = self.resume(&client, &ticket)?;
                let id = self.personal_session(target, &credential, &project)?;
                Ok(json!({"session": id}))
            }
            ("personal/history", Some(Bearer { client, ticket })) => {
                let OpenHistory { project, session } = read(body)?;
                let (_, target, credential) = self.resume(&client, &ticket)?;
                let history = self.personal_history(target, &credential, &project, &session)?;
                Ok(json!({"title": history.title, "messages": history.messages}))
            }
            (operation, Some(Bearer { client, ticket })) => {
                let (_, target, credential) = self.resume(&client, &ticket)?;
                self.administer(operation, target, &credential, body)
            }
            _ => Err(Invalid),
        }
    }
}

impl<I: Installation> Site<I> {
    /// Owner operations. Each one checks the live owner again under its lock.
    fn administer(
        &mut self,
        operation: &str,
        target: Target,
        credential: &Credential,
        body: &[u8],
    ) -> Result<Value, Invalid> {
        match operation {
            "people" => {
                empty(body)?;
                let rows = self.people(target, credential)?;
                let row = |p: Person| json!({"human": hex(p.id.as_bytes()), "name": p.name, "role": role(p.role)});
                Ok(json!({"people": rows.into_iter().map(row).collect::<Vec<_>>()}))
            }
            "people/remove" => {
                let Remove { human } = read(body)?;
                self.remove(target, credential, &unhex(&human).ok_or(Invalid)?)?;
                Ok(json!({"removed": true}))
            }
            "invite" => {
                empty(body)?;
                let issued = self.invite(target, credential)?;
                let modules: Vec<_> = qrcode::QrCode::new(issued.link.as_bytes())
                    .map_err(|_| Invalid)?
                    .into_colors()
                    .into_iter()
                    .map(|c| c == qrcode::Color::Dark)
                    .collect();
                Ok(
                    json!({"link": issued.link, "modules": modules, "expires_at": issued.expires_at}),
                )
            }
            "invite/scan" => {
                let Scan { scan } = read(body)?;
                let shown = self.scan_applicant(target, credential, &scan)?;
                Ok(json!({
                    "human": hex(shown.prompt.target.human.as_bytes()),
                    "client": hex(shown.prompt.target.client.as_bytes()),
                    "request": hex(&shown.prompt.request),
                    "name": shown.name,
                    "role": role(shown.prompt.role),
                    "surface": "Browser",
                }))
            }
            "invite/decide" => {
                let Decide { request, allow } = read(body)?;
                self.decide(target, credential, &unhex(&request).ok_or(Invalid)?, allow)?;
                Ok(json!({"decided": true}))
            }
            _ => Err(Invalid),
        }
    }
}
