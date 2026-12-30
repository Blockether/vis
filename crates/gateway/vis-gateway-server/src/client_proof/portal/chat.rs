//! Space chat and explicit sharing of ordinary sessions.
use super::*;
use crate::client_proof::authority::RegistryAccess;
use crate::store::project_admin::note_share::desk::{
    chat::{
        Action, Permit,
        sharing::{QueueRefusal, Sender, SubmitError, catalog::Catalog},
    },
    chat_answer::Answer,
};
use std::{
    sync::{Arc, Mutex},
    time::Duration,
};

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct History {
    space: String,
    #[serde(default)]
    after: i64,
}
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Message {
    space: String,
    id: i64,
}
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct SendFile {
    ticket: String,
}

pub(crate) enum Response {
    Delivered(Vec<u8>, Delivery),
    QueueRefused(QueueRefusal, Delivery),
    AdmissionBusy,
}

pub(crate) struct Delivery(DeliveryCheck);

pub(super) enum Page {
    History(crate::store::project_admin::note_share::desk::chat::HistoryPin),
    Sessions(
        crate::store::project_admin::note_share::desk::chat::ProjectRooms,
        Vec<crate::store::project_admin::SharedSession>,
    ),
    Projects,
}
use crate::client_proof::site::projects::ProjectPermit;
impl Response {
    pub(super) fn owner_projects(bytes: Vec<u8>, caller: Caller) -> Self {
        Self::Delivered(bytes, Delivery(DeliveryCheck::Owner(Arc::new(caller))))
    }
    pub(super) fn project(bytes: Vec<u8>, permit: ProjectPermit, page: Page) -> Self {
        Self::Delivered(
            bytes,
            Delivery(DeliveryCheck::Project(Box::new((permit, page)))),
        )
    }
}

enum DeliveryCheck {
    Owner(Arc<Caller>),
    Project(Box<(ProjectPermit, Page)>),
    Permit(Arc<Caller>, Box<Permit>),
    Sender(Arc<Sender>),
    Catalog(Box<Catalog>),
}

impl Delivery {
    pub(crate) fn deliver<T>(&self, release: impl FnOnce() -> T) -> Option<T> {
        let (caller, permit) = match &self.0 {
            DeliveryCheck::Owner(caller) => {
                let parties = caller.people.parties(caller.target).ok()?;
                return caller
                    .authority
                    .administer(&caller.credential, caller.target, &parties, |_, _| {
                        Ok(release())
                    })
                    .ok();
            }
            DeliveryCheck::Project(check) => {
                let (permit, page) = check.as_ref();
                return permit.deliver(|roster, project, current| {
                    let send = || current().then(release);
                    match page {
                        Page::Sessions(rooms, issued) => {
                            rooms.deliver(roster, project?, issued, send)
                        }
                        Page::History(pin) => pin.deliver(project?, send),
                        Page::Projects => send(),
                    }
                });
            }
            DeliveryCheck::Permit(caller, permit) => (caller, permit),
            DeliveryCheck::Sender(sender) => return sender.deliver(release),
            DeliveryCheck::Catalog(catalog) => return catalog.deliver(release),
        };
        let parties = caller.people.parties(caller.target).ok()?;
        caller
            .authority
            .interactive_registry(
                &caller.credential,
                caller.target,
                &parties,
                |proof, roster| {
                    permit.deliver(roster, || proof.current().then(release).ok_or(Invalid))
                },
            )
            .ok()
    }
}
impl<I: Installation> Site<I> {
    pub(super) fn chat_call(
        &self,
        op: &str,
        bearer: &Bearer,
        body: &[u8],
    ) -> Result<Reply, Invalid> {
        let action = match op {
            "list" => {
                empty(body)?;
                Action::List
            }
            "pins" => Action::Pins(read(body)?),
            "review" => Action::Review(read(body)?),
            "access" => Action::Access(read(body)?),
            "share" | "unshare" => Action::Grant(read(body)?, op == "share"),
            "session-interrupt" => Action::SessionInterrupt(read(body)?),
            "session-status" => Action::SessionStatus(read(body)?),
            "session-turn" => Action::SessionTurn(read(body)?),
            "session-history" => Action::SessionHistory(read(body)?),
            "sessions" => Action::Sessions(read(body)?),
            "session-share" => Action::SessionShare(read(body)?),
            "write" => Action::Write(read(body)?),
            "send" => Action::Send(unhex(&read::<SendFile>(body)?.ticket).ok_or(Invalid)?),
            "history" => {
                let History { space, after } = read(body)?;
                if after < 0 {
                    return Err(Invalid);
                }
                Action::History(space, after)
            }
            "open" => {
                let vis_contract::space_sharing::SpaceOpen { space, id, index } = read(body)?;
                if id <= 0 || id > 9_007_199_254_740_991 {
                    return Err(Invalid);
                }
                Action::Open(
                    space,
                    id,
                    usize::try_from(index.unwrap_or(0)).map_err(|_| Invalid)?,
                )
            }
            "withdraw" => {
                let Message { space, id } = read(body)?;
                if id <= 0 {
                    return Err(Invalid);
                }
                Action::Withdraw(space, id)
            }
            _ => return Err(Invalid),
        };
        let retry_admission = matches!(&action, Action::SessionTurn(_))
            || matches!(&action, Action::Write(input) if input.session.is_some() && input.revision.is_some());
        let (state, target, credential) = self.resume(&bearer.client, &bearer.ticket)?;
        let names = state
            .authority
            .registry(|r| Ok(r.people()))?
            .into_iter()
            .filter_map(|(id, _)| state.name(id).map(|name| (*id.as_bytes(), name)))
            .collect();
        let owner = state.authority.registry(|r| r.person(target.human))?.role == Role::Owner;
        let seat = if !owner
            && matches!(
                action,
                Action::SessionInterrupt(_)
                    | Action::SessionStatus(_)
                    | Action::SessionTurn(_)
                    | Action::SessionHistory(_)
                    | Action::Sessions(_)
                    | Action::SessionShare(_)
                    | Action::Write(_)
                    | Action::List
                    | Action::Review(_)
                    | Action::Send(_)
                    | Action::Pins(_)
            ) {
            Some(self.seat(target, &credential)?)
        } else {
            None
        };
        let caller = Arc::new(Caller {
            authority: state.authority.clone(),
            people: state.people.clone(),
            target,
            credential,
        });
        let council = self.council()?;
        Ok(Reply::Chat(Box::pin(async move {
            let row = match seat {
                Some(work) => work.await?,
                None => "local".into(),
            };
            let names = Arc::new(names);
            let mut input = (Some(action), None);
            let mut delays = [1, 2, 4, 8, 16].into_iter();
            let (answer, mut permit) = loop {
                let names = Arc::clone(&names);
                let row = row.clone();
                let result = council
                    .run_admission(
                        Arc::clone(&caller),
                        None,
                        input,
                        move |desk, _, client, (action, waiting)| {
                            let mut waiting = match action {
                                Some(action) => Some(desk.prepare_chat(client, action)?),
                                None => waiting,
                            };
                            match desk.chat(client, &row, &names, &mut waiting) {
                                Ok(answer) => Ok(Ok(answer)),
                                Err(RegistryAccess::Busy) => Ok(Err((None, waiting))),
                                Err(RegistryAccess::Refused) => Err(vis_store::Error::Closed),
                            }
                        },
                    )
                    .await?;
                match result {
                    Ok(answer) => break answer,
                    Err(waiting) if retry_admission => {
                        let Some(delay) = delays.next() else {
                            return Ok(Response::AdmissionBusy);
                        };
                        // No admission callback has run. The next attempt checks
                        // the original login again; it does not resume a new one.
                        input = waiting;
                        tokio::time::sleep(Duration::from_millis(delay)).await;
                    }
                    Err(_) => return Err(Invalid),
                }
            };
            let mut text = serde_json::to_vec(&answer).map_err(|_| Invalid)?;
            let check = if let Answer::Sessions(issued) = answer {
                DeliveryCheck::Catalog(Box::new(Catalog::new(
                    council.delivery_desk()?,
                    caller,
                    permit,
                    row,
                    issued,
                )))
            } else if let Some(question) = permit.question.take() {
                let (grant, receipt) = match council
                    .submit(question, caller, Arc::new(Mutex::new(permit)))
                    .await
                {
                    Ok(result) => result,
                    Err(SubmitError::QueueRefused(refusal, grant)) => {
                        return Ok(Response::QueueRefused(
                            refusal,
                            Delivery(DeliveryCheck::Sender(grant)),
                        ));
                    }
                    Err(SubmitError::Invalid) => return Err(Invalid),
                };
                if let Answer::SessionHistory(mut history) = answer
                    && let Some(id) = grant.interruptible().await
                    && let Some(turn) = history.turns.iter_mut().find(|t| {
                        t.id == id && t.status == vis_contract::turns::TurnStatus::Streaming
                    })
                {
                    turn.interruptible = Some(true);
                    text = serde_json::to_vec(&history).map_err(|_| Invalid)?;
                }
                if let Some(receipt) = receipt {
                    text = serde_json::to_vec(&receipt).map_err(|_| Invalid)?;
                }
                DeliveryCheck::Sender(grant)
            } else {
                DeliveryCheck::Permit(caller, Box::new(permit))
            };
            Ok(Response::Delivered(text, Delivery(check)))
        })))
    }
}
