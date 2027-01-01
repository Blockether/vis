//! JSON operations of one activated gateway. The HTTP layer checks the origin
//! and hides the reason of every refusal.
mod chat;
mod council;
pub(crate) mod pages;

pub(crate) use chat::Response as ChatResponse;

use super::{
    Invalid, Kind,
    credentials::Credential,
    enrollment::{Surface, Target},
    site::{
        Installation, Site,
        council::{Council, Places},
        people::Person,
        projects::{Caller, FilePermit, FileQuery, FileReply, Projects},
        seats::{EndWork, Seats, Taking},
    },
};
use serde::{Deserialize, Serialize, de::DeserializeOwned};
use serde_json::{Value, json};
use vis_crypto::genesis::HumanId;
use vis_gateway_core::membership::Role;
use vis_store_sqlite::ownership::session::browse::Item;
use zeroize::Zeroizing;

/// One device and its ticket, sent with every request after login.
#[derive(Clone)]
pub(crate) struct Bearer {
    client: [u8; 32],
    ticket: Zeroizing<[u8; 64]>,
}

pub(crate) fn unhex<const N: usize>(text: &str) -> Option<[u8; N]> {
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

pub(crate) fn hex(bytes: &[u8]) -> String {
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

/// Work that waits for the store thread. It owns its data and checks access
/// again there, because the portal is free for other requests meanwhile.
pub(crate) type Later = vis_codec::future::BoxFuture<'static, Result<Value, Invalid>>;

pub(crate) enum Reply {
    Ready(Value),
    /// No logout mutation was entered. Recheck the whole login before trying again.
    LogoutBusy,
    /// An authorized chat result and the check that comes before delivery.
    Chat(vis_codec::future::BoxFuture<'static, Result<ChatResponse, Invalid>>),
    Later(Later),
    File(vis_codec::future::BoxFuture<'static, Result<(Value, FilePermit), Invalid>>),
}

/// Who a checked login belongs to.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Entrant {
    Owner,
    /// One admission of one person.
    Member([u8; 32]),
}

pub(crate) trait Portal {
    fn local_binding(&self) -> Option<(&crate::server::identity::local::Verified, &str)> {
        None
    }
    fn finish_pair(&mut self) {}
    fn pinned_gateway(&self, _home: &std::path::Path) -> Result<vis_crypto::IdentityId, Invalid> {
        Err(Invalid)
    }
    fn identity_root(&self) -> Option<&std::path::Path> {
        None
    }
    fn folders(
        &self,
        _bearer: &Bearer,
    ) -> Result<(super::authority::picker::Access, std::fs::File), Invalid> {
        Err(Invalid)
    }
    fn call(
        &mut self,
        operation: &str,
        bearer: Option<Bearer>,
        body: &[u8],
    ) -> Result<Reply, Invalid>;

    /// Give the portal the project shares and Council once the main store is open.
    /// On an error the portal has no projects and no Council. The gateway must not start.
    fn attach(&mut self, projects: Projects, places: Places) -> Result<(), Invalid>;

    /// Addresses for browser links, best first.
    fn reach(&mut self, addresses: Vec<String>);

    /// What stops the work of a person who is removed.
    fn on_removal(&mut self, end_work: EndWork);

    /// Check the login of one ordinary request.
    fn enter(&self, bearer: &Bearer) -> Result<Entrant, Invalid>;

    /// The row of a member in the main store. Await it without the portal.
    fn seat(&self, bearer: &Bearer) -> Result<Taking, Invalid>;
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Invite {
    /// The origin of the owner's page, which can be a proxy.
    page: Option<String>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct OfferDevice {
    page: Option<String>,
    #[serde(default)]
    native: bool,
}

#[derive(Serialize)]
struct NativeDeviceOffer {
    pairing: String,
}

#[derive(Serialize)]
struct DeviceReview {
    request: String,
    number: String,
    document: String,
    client: String,
    surface: Surface,
}

#[derive(Serialize)]
struct DeviceList {
    devices: Vec<ListedDevice>,
    can_offer_native: bool,
}

#[derive(Serialize)]
struct ListedDevice {
    client: String,
    is_current: bool,
    surface: Surface,
    document: String,
}

pub(crate) const DEVICE_BEGIN: &str = "/v1/identity/device/begin";
pub(crate) const DEVICE_FINISH: &str = "/v1/identity/device/finish";
const DEVICE_BEGIN_OPERATION: &str = identity_operation(DEVICE_BEGIN);
const DEVICE_FINISH_OPERATION: &str = identity_operation(DEVICE_FINISH);

const fn identity_operation(path: &'static str) -> &'static str {
    path.split_at("/v1/identity/".len()).1
}

#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct BeginDevice<S> {
    pub(crate) secret: S,
    pub(crate) client: S,
    pub(crate) nonce: [u8; 32],
}

#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct DeviceApproval {
    pub(crate) number: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ApproveDevice {
    request: String,
    proof: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct RemoveDevice {
    client: String,
    proof: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Share {
    human: String,
    project: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct OpenProject {
    project: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct OpenShared {
    project: String,
    session: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct FindFiles {
    project: String,
    text: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct OpenFile {
    project: String,
    path: String,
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

use vis_contract::identity::{LoginBegin, LoginChallenge, LoginFinish, LoginResult};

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

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ModelDecision {
    human: String,
    admission: String,
    allow: bool,
}
#[derive(serde::Serialize)]
struct ModelResult {
    allowed: bool,
}
#[derive(serde::Serialize)]
struct ModelChoice {
    admission: String,
    allow_models: bool,
}
#[derive(serde::Serialize)]
struct PersonRow {
    human: String,
    name: Option<String>,
    role: &'static str,
    #[serde(flatten)]
    choice: Option<ModelChoice>,
}
#[derive(serde::Serialize)]
struct People {
    people: Vec<PersonRow>,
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

fn modules(link: &str) -> Result<Vec<bool>, Invalid> {
    Ok(qrcode::QrCode::new(link.as_bytes())
        .map_err(|_| Invalid)?
        .into_colors()
        .into_iter()
        .map(|c| c == qrcode::Color::Dark)
        .collect())
}

fn empty(body: &[u8]) -> Result<(), Invalid> {
    (body == b"{}").then_some(()).ok_or(Invalid)
}

fn challenge_response((attempt, document): ([u8; 32], Vec<u8>)) -> Result<Value, Invalid> {
    serde_json::to_value(LoginChallenge {
        attempt,
        document: text(document)?,
    })
    .map_err(|_| Invalid)
}

fn text(document: Vec<u8>) -> Result<String, Invalid> {
    String::from_utf8(document).map_err(|_| Invalid)
}

impl<I: Installation> Site<I> {
    pub(crate) fn dispatch_http(
        &mut self,
        operation: &str,
        bearer: Option<Bearer>,
        body: &[u8],
    ) -> Result<Reply, Invalid> {
        let reply = match (operation.strip_prefix("projects"), bearer) {
            (None, Some(bearer)) if operation.starts_with("chat/") => self.chat_call(
                operation.strip_prefix("chat/").ok_or(Invalid)?,
                &bearer,
                body,
            ),
            (None, Some(bearer)) if operation.starts_with("council") => self
                .council_call(
                    operation.strip_prefix("council").ok_or(Invalid)?,
                    &bearer,
                    body,
                )
                .map(Reply::Later),
            (Some(action), Some(bearer)) => self.project(action, &bearer, body),
            (None, Some(bearer)) if operation == "people/remove" => {
                self.remove_person(&bearer, body).map(Reply::Later)
            }
            (None, Some(Bearer { client, ticket })) if operation == "logout" => {
                use super::authority::{RegistryAccess, busy_refusals};
                #[derive(serde::Serialize)]
                struct Closed {
                    closed: bool,
                }
                empty(body)?;
                let before = busy_refusals();
                let (state, _, credential) = match self.resume_ticket(&client, &ticket) {
                    Ok(login) => login,
                    Err(_) if busy_refusals() != before => return Ok(Reply::LogoutBusy),
                    Err(error) => return Err(error),
                };
                match state.authority.try_logout(&credential) {
                    Ok(()) => Ok(Reply::Ready(
                        serde_json::to_value(Closed { closed: true }).map_err(|_| Invalid)?,
                    )),
                    Err(RegistryAccess::Busy) => Ok(Reply::LogoutBusy),
                    Err(RegistryAccess::Refused) => Err(Invalid),
                }
            }
            (_, bearer) => self.answer(operation, bearer, body).map(Reply::Ready),
        }?;
        let pending = self.outstanding.clone();
        Ok(match reply {
            Reply::Later(work) => Reply::Later(Box::pin(async move {
                let result = work.await;
                drop(pending);
                result
            })),
            Reply::Chat(work) => Reply::Chat(Box::pin(async move {
                let result = work.await;
                drop(pending);
                result
            })),
            Reply::File(work) => Reply::File(Box::pin(async move {
                let result = work.await;
                drop(pending);
                result
            })),
            ready => ready,
        })
    }
}

impl<I: Installation> Portal for Site<I> {
    fn call(
        &mut self,
        operation: &str,
        bearer: Option<Bearer>,
        body: &[u8],
    ) -> Result<Reply, Invalid> {
        self.dispatch_http(operation, bearer, body)
    }

    fn attach(&mut self, projects: Projects, places: Places) -> Result<(), Invalid> {
        let seats = Seats::new(&projects, places.main.clone());
        self.restore_seats(&seats)?;
        self.seats = Some(seats);
        self.council = Some(Council::new(projects.clone(), places));
        self.projects = Some(projects);
        let pruned = self.prune_shares();
        if pruned.is_err() {
            self.council = None;
            self.projects = None;
            self.seats = None;
        }
        pruned
    }

    fn reach(&mut self, addresses: Vec<String>) {
        self.addresses = addresses;
    }

    fn on_removal(&mut self, end_work: EndWork) {
        self.end_work = Some(end_work);
    }

    fn identity_root(&self) -> Option<&std::path::Path> {
        Some(&self.root)
    }
    fn pinned_gateway(&self, home: &std::path::Path) -> Result<vis_crypto::IdentityId, Invalid> {
        let current = self.installation.pinned_gateway(home)?;
        if self.gateway() != current {
            return Err(Invalid);
        }
        Ok(current)
    }
    fn folders(
        &self,
        bearer: &Bearer,
    ) -> Result<(super::authority::picker::Access, std::fs::File), Invalid> {
        let (state, target, _) = self.resume(&bearer.client, &bearer.ticket)?;
        let person = state
            .authority
            .registry(|roster| roster.person(target.human))?;
        if person.role != Role::Owner {
            return Err(Invalid);
        }
        self.installation.folders(target)
    }
    fn enter(&self, bearer: &Bearer) -> Result<Entrant, Invalid> {
        let (state, target, _) = self.resume(&bearer.client, &bearer.ticket)?;
        let person = state
            .authority
            .registry(|roster| roster.person(target.human))?;
        Ok(match person.role {
            Role::Owner => Entrant::Owner,
            _ => Entrant::Member(person.admission),
        })
    }

    fn seat(&self, bearer: &Bearer) -> Result<Taking, Invalid> {
        let (_, target, credential) = self.resume(&bearer.client, &bearer.ticket)?;
        Site::seat(self, target, &credential)
    }
}

impl<I: Installation> Site<I> {
    fn human(&self, id: &str) -> Result<HumanId, Invalid> {
        let id: [u8; 32] = unhex(id).ok_or(Invalid)?;
        let state = self.state.as_ref().ok_or(Invalid)?;
        let genesis = state.evidence.load(Kind::Human, &id).map_err(|_| Invalid)?;
        genesis.human_id()
    }

    /// Remove first. A failed withdrawal cannot keep access: the login is gone.
    fn remove_person(&mut self, bearer: &Bearer, body: &[u8]) -> Result<Later, Invalid> {
        let Remove { human } = read(body)?;
        let (state, target, credential) = self.resume(&bearer.client, &bearer.ticket)?;
        let authority = state.authority.clone();
        self.people(target, &credential)?;
        let person = self.human(&human)?;
        let (admission, label) = self.personal_removal(person.id())?;
        if let Some(seats) = &self.seats {
            seats.suspend(admission);
        }
        let removal = crate::host::runtime::member::revoke(&label, || {
            self.remove(target, &credential, &unhex(&human).ok_or(Invalid)?)
        });
        if let Some(seats) = &self.seats {
            seats.finish_removal(admission, removal.is_ok());
        }
        let known = removal?;
        self.drop_challenges(person.id());
        let removing = self.removing.clone();
        removing.lock().insert(person.id());
        let end_work = self.end_work.clone();
        // Opened after the removal, a new desk already drops the saved links of
        // this person, also when their directory is damaged.
        let council = self.council.is_some().then(|| self.council());
        // On a failure `forget` still ends the live shares and reports the error.
        let _ = self.open_shares();
        let projects = self.projects.clone();
        Ok(Box::pin(async move {
            // Try each step. One failure must not keep the other access.
            let work = match (known, end_work) {
                (Some(row), Some(stop)) => {
                    stop(
                        row,
                        Box::new(move || {
                            removing.lock().remove(&person.id());
                        }),
                    )
                    .await
                }
                _ => {
                    removing.lock().remove(&person.id());
                    Ok(())
                }
            };
            let links = match council {
                Some(Ok(council)) => council.forget(person).await,
                Some(Err(closed)) => Err(closed),
                None => Ok(()),
            };
            if let Some(projects) = projects {
                projects.forget(person, &authority).await?;
            }
            links?;
            work?;
            Ok(json!({"removed": true}))
        }))
    }

    // A failed owner check must not select a member response.
    fn owner_people(
        &self,
        target: Target,
        credential: &Credential,
    ) -> Result<Option<Vec<Person>>, Invalid> {
        let state = self.state.as_ref().ok_or(Invalid)?;
        let person = state
            .authority
            .registry(|roster| roster.person(target.human))?;
        if person.role == Role::Owner {
            self.people(target, credential).map(Some)
        } else {
            Ok(None)
        }
    }

    fn project(&mut self, action: &str, bearer: &Bearer, body: &[u8]) -> Result<Reply, Invalid> {
        let projects = self.projects.clone().ok_or(Invalid)?;
        let (state, target, credential) = self.resume(&bearer.client, &bearer.ticket)?;
        let caller = Caller {
            authority: state.authority.clone(),
            people: state.people.clone(),
            target,
            credential,
        };
        self.open_shares()?;
        // Lists the people only for the live owner.
        let people = self.owner_people(target, &caller.credential)?;
        match action {
            "" => {
                empty(body)?;
                use super::invitation::admission::Policy;
                let sharer = if people.is_none() {
                    let owner = state.authority.registry(|roster| roster.current_owner())?;
                    let name = state.name(owner).unwrap_or_else(|| "Person".into());
                    Some(format!("{name} · {}", hex(&owner.as_bytes()[..5])))
                } else {
                    None
                };
                if people.is_none() {
                    return Ok(Reply::Chat(Box::pin(async move {
                        let human = caller.target.human;
                        let (shared, permit) = projects.shared(caller).await?;
                        #[derive(serde::Serialize)]
                        struct SharedProject {
                            id: String,
                            name: String,
                            #[serde(skip_serializing_if = "Option::is_none")]
                            files: Option<bool>,
                        }
                        #[derive(serde::Serialize)]
                        struct SharedProjects {
                            projects: Vec<SharedProject>,
                            #[serde(skip_serializing_if = "Option::is_none")]
                            owner: Option<String>,
                        }
                        let owner = sharer.filter(|_| !shared.is_empty());
                        let list = shared
                            .into_iter()
                            .map(|(id, name)| SharedProject {
                                files: projects.has_files(human, &id).then_some(true),
                                id,
                                name,
                            })
                            .collect();
                        let bytes = vis_codec::json::to_vec(&SharedProjects {
                            projects: list,
                            owner,
                        })
                        .map_err(|_| Invalid)?;
                        Ok(chat::Response::project(bytes, permit, chat::Page::Projects))
                    })));
                }
                Ok(Reply::Chat(Box::pin(async move {
                    #[derive(serde::Serialize)]
                    struct Project {
                        id: String,
                        name: String,
                    }
                    #[derive(serde::Serialize)]
                    struct ShareRow {
                        human: String,
                        project: String,
                        #[serde(skip_serializing_if = "Option::is_none")]
                        files: Option<bool>,
                    }
                    #[derive(serde::Serialize)]
                    struct Listing {
                        projects: Vec<Project>,
                        shares: Vec<ShareRow>,
                    }
                    projects.ready(&caller.authority).await?;
                    let list = projects
                        .all()
                        .await?
                        .into_iter()
                        .map(|(id, name)| Project { id, name })
                        .collect();
                    projects.check_records()?;
                    let shares = projects
                        .shares()
                        .into_iter()
                        .map(|(id, project)| ShareRow {
                            human: hex(id.as_bytes()),
                            files: projects.has_files(id, &project).then_some(true),
                            project,
                        })
                        .collect();
                    let bytes = vis_codec::json::to_vec(&Listing {
                        projects: list,
                        shares,
                    })
                    .map_err(|_| Invalid)?;
                    Ok(chat::Response::owner_projects(bytes, caller))
                })))
            }
            "/share" => {
                let Share { human, project } = read(body)?;
                let person = self.human(&human)?;
                // Only a current member, never the owner.
                people
                    .ok_or(Invalid)?
                    .iter()
                    .find(|p| p.id == person.id() && p.id != target.human)
                    .ok_or(Invalid)?;
                Ok(Reply::Later(Box::pin(async move {
                    projects.share(person, project, &caller.authority).await?;
                    Ok(json!({"shared": true}))
                })))
            }
            "/allow-files" | "/deny-files" => {
                let Share { human, project } = read(body)?;
                people.ok_or(Invalid)?;
                let person = self.human(&human)?;
                let allow = action == "/allow-files";
                Ok(Reply::Later(Box::pin(async move {
                    projects
                        .set_files(person, project, &caller.authority, allow)
                        .await?;
                    Ok(json!({"files": allow}))
                })))
            }
            "/withdraw" => {
                let Share { human, project } = read(body)?;
                people.ok_or(Invalid)?;
                let id: [u8; 32] = unhex(&human).ok_or(Invalid)?;
                let person = self.human(&human);
                Ok(Reply::Later(Box::pin(async move {
                    match person {
                        Ok(person) => {
                            projects
                                .withdraw(person, project, &caller.authority)
                                .await?;
                        }
                        // The owner can end this share also when the identity is damaged.
                        Err(_) => projects.withdraw_unreadable(id, project).await?,
                    }
                    Ok(json!({"withdrawn": true}))
                })))
            }
            "/sessions" => {
                let OpenProject { project } = read(body)?;
                let council = self.council()?;
                let authority = caller.authority.clone();
                Ok(Reply::Chat(Box::pin(async move {
                    let ((sessions, rooms), permit) = projects
                        .read(caller, project, move |requests, id| {
                            let rooms = council.shared_rooms(&authority, target.human)?;
                            let sessions =
                                requests.project_sessions(id, rooms.main(), &rooms.ids)?;
                            Ok((sessions, rooms))
                        })
                        .await?;
                    #[derive(serde::Serialize)]
                    struct Page<'a> {
                        sessions: &'a [crate::store::project_admin::SharedSession],
                    }
                    let bytes = vis_codec::json::to_vec(&Page {
                        sessions: &sessions,
                    })
                    .map_err(|_| Invalid)?;
                    Ok(chat::Response::project(
                        bytes,
                        permit,
                        chat::Page::Sessions(rooms, sessions),
                    ))
                })))
            }
            "/history" => {
                let OpenShared { project, session } = read(body)?;
                let council = self.council()?;
                Ok(Reply::Chat(Box::pin(async move {
                    let ((list, pin), permit) = projects
                        .read(caller, project, move |requests, id| {
                            let pin = council.history_pin(session.clone())?;
                            Ok((requests.project_history(id, &session)?, pin))
                        })
                        .await?;
                    #[derive(serde::Serialize)]
                    struct History {
                        messages: Vec<crate::store::project_admin::SharedMessage>,
                    }
                    let bytes = vis_codec::json::to_vec(&History { messages: list })
                        .map_err(|_| Invalid)?;
                    Ok(chat::Response::project(
                        bytes,
                        permit,
                        chat::Page::History(pin),
                    ))
                })))
            }
            "/files/search" | "/files/suggest" | "/files/preview" | "/files/download" => {
                let (project, query) = if matches!(action, "/files/search" | "/files/suggest") {
                    let FindFiles { project, text } = read(body)?;
                    let query = if action == "/files/search" {
                        FileQuery::Search(text)
                    } else {
                        FileQuery::Suggest(text)
                    };
                    (project, query)
                } else {
                    let OpenFile { project, path } = read(body)?;
                    let query = if action == "/files/preview" {
                        FileQuery::Preview(path)
                    } else {
                        FileQuery::Download(path)
                    };
                    (project, query)
                };
                Ok(Reply::File(Box::pin(async move {
                    let (reply, permit) = projects.files(caller, project, query).await?;
                    let value = match reply {
                        FileReply::Names(paths, more) => json!({"paths": paths, "more": more}),
                        FileReply::Text(text) => json!({"text": text}),
                        FileReply::Bytes(bytes) => {
                            json!({"base64": vis_contract::base64::base64_encode(&bytes)})
                        }
                    };
                    Ok((value, permit))
                })))
            }
            _ => Err(Invalid),
        }
    }
}

impl<I: Installation> Site<I> {
    fn answer(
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
            (DEVICE_BEGIN_OPERATION, None) => {
                let input: BeginDevice<String> = read(body)?;
                let secret = unhex(&input.secret).ok_or(Invalid)?;
                challenge_response(self.begin_device(
                    &secret,
                    input.client.into_bytes(),
                    input.nonce,
                )?)
            }
            (DEVICE_FINISH_OPERATION, None) => {
                let LoginFinish { attempt, proof } = read(body)?;
                let number = self.finish_device(&attempt, proof.into_bytes())?;
                serde_json::to_value(DeviceApproval { number }).map_err(|_| Invalid)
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
                let LoginBegin { client } = read(body)?;
                challenge_response(self.begin_login(&client)?)
            }
            ("login/renew", Some(Bearer { client, ticket })) => {
                empty(body)?;
                challenge_response(self.login_challenge(&client, Some(&ticket))?)
            }
            ("login/finish", None) => {
                let LoginFinish { attempt, proof } = read(body)?;
                let credential = self.finish_login(&attempt, proof.as_bytes())?;
                serde_json::to_value(LoginResult {
                    ticket: hex(credential.ticket()).try_into().map_err(|_| Invalid)?,
                })
                .map_err(|_| Invalid)
            }
            ("session", Some(Bearer { client, ticket })) => {
                empty(body)?;
                let (state, target, _) = self.resume(&client, &ticket)?;
                let person = state
                    .authority
                    .registry(|roster| roster.person(target.human))?;
                Ok(json!({"human": target.human.as_bytes(), "role": role(person.role)}))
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
                let people = rows
                    .into_iter()
                    .map(|p: Person| {
                        let choice = p
                            .admission
                            .map(|admission| {
                                let allow_models =
                                    crate::identity_files::protection::host::model_choice(
                                        &self.root, &admission, None,
                                    )
                                    .map_err(|_| Invalid)?;
                                Ok::<_, Invalid>(ModelChoice {
                                    admission: hex(&admission),
                                    allow_models,
                                })
                            })
                            .transpose()?;
                        Ok::<_, Invalid>(PersonRow {
                            human: hex(p.id.as_bytes()),
                            name: p.name,
                            role: role(p.role),
                            choice,
                        })
                    })
                    .collect::<Result<Vec<_>, _>>()?;
                serde_json::to_value(People { people }).map_err(|_| Invalid)
            }
            "people/models" => {
                let ModelDecision {
                    human,
                    admission,
                    allow,
                } = read(body)?;
                let person = self.human(&human)?.id();
                let admission = unhex::<32>(&admission).ok_or(Invalid)?;
                let state = self.state.as_ref().ok_or(Invalid)?;
                let parties = state.people.parties(target)?;
                let allowed =
                    state
                        .authority
                        .administer(credential, target, &parties, |roster, _| {
                            let current = roster.person(person)?;
                            if current.role != Role::Member || current.admission != admission {
                                return Err(Invalid);
                            }
                            crate::identity_files::protection::host::model_choice(
                                &self.root,
                                &admission,
                                Some(allow),
                            )
                            .map_err(|_| Invalid)
                        })?;
                serde_json::to_value(ModelResult { allowed }).map_err(|_| Invalid)
            }
            "invite" => {
                let Invite { page } = read(body)?;
                let issued = self.invite(target, credential, Role::Member)?;
                let addresses = pages::offered(&self.addresses, page.as_deref());
                let mut rows = Vec::new();
                for (address, link) in pages::pages(addresses, &issued.link) {
                    let modules = link.as_deref().map(modules).transpose()?;
                    rows.push(json!({"address": address, "link": link, "modules": modules}));
                }
                Ok(json!({
                    "link": issued.link,
                    "modules": modules(&issued.link)?,
                    "expires_at": issued.expires_at,
                    "pages": rows,
                }))
            }
            "device/offer" => {
                let OfferDevice { page, native } = read(body)?;
                let surface = if native {
                    Surface::Native
                } else {
                    Surface::Browser
                };
                let secret = hex(&self.offer_device(target, credential, surface)?);
                if native {
                    let gateway = hex(target.gateway.as_bytes());
                    let human = hex(target.human.as_bytes());
                    return serde_json::to_value(NativeDeviceOffer {
                        pairing: format!("vis-remote:{gateway}:{human}:{secret}"),
                    })
                    .map_err(|_| Invalid);
                }
                let addresses = pages::offered(&self.addresses, page.as_deref());
                let mut rows = Vec::new();
                for (address, link) in pages::named(addresses, "device", &secret) {
                    let modules = link.as_deref().map(modules).transpose()?;
                    rows.push(json!({"address": address, "link": link, "modules": modules}));
                }
                Ok(json!({"secret": secret, "pages": rows}))
            }
            "device/review" => {
                empty(body)?;
                let shown = self.review_device(target, credential)?;
                serde_json::to_value(DeviceReview {
                    request: shown.request,
                    number: shown.number,
                    document: text(shown.document)?,
                    client: hex(shown.client.as_bytes()),
                    surface: shown.surface,
                })
                .map_err(|_| Invalid)
            }
            "device/approve" => {
                let ApproveDevice { request, proof } = read(body)?;
                self.approve_device(target, credential, &request, proof.as_bytes())?;
                Ok(json!({"approved": true}))
            }
            "device/list" => {
                empty(body)?;
                let rows = self.devices(target, credential)?;
                let devices = rows
                    .into_iter()
                    .map(|(device, document)| ListedDevice {
                        client: hex(device.client.as_bytes()),
                        is_current: device.client == target.client,
                        surface: device.surface,
                        document,
                    })
                    .collect();
                serde_json::to_value(DeviceList {
                    devices,
                    can_offer_native: self.can_offer_native(target),
                })
                .map_err(|_| Invalid)
            }
            "device/remove" => {
                let RemoveDevice { client, proof } = read(body)?;
                let client = unhex(&client).ok_or(Invalid)?;
                self.remove_device(target, credential, &client, proof.as_bytes())?;
                Ok(json!({"removed": true}))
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
