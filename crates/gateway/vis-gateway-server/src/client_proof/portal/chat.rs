//! Identity-only Space chat. No session calls, messages to agents or bearer tokens.
use super::*;
use crate::store::project_admin::note_share::desk::chat::{Action, Permit};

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

pub(crate) struct Delivery(Caller, Permit);
impl Delivery {
    pub(crate) fn deliver<T>(&self, value: T) -> Option<T> {
        let Self(caller, permit) = self;
        let parties = caller.people.parties(caller.target).ok()?;
        caller
            .authority
            .interactive_registry(&caller.credential, caller.target, &parties, |_, roster| {
                permit.deliver(roster, value)
            })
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
            "write" => Action::Write(read(body)?),
            "send" => Action::Send(unhex(&read::<SendFile>(body)?.ticket).ok_or(Invalid)?),
            "history" => {
                let History { space, after } = read(body)?;
                if after < 0 {
                    return Err(Invalid);
                }
                Action::History(space, after)
            }
            "open" | "withdraw" => {
                let Message { space, id } = read(body)?;
                if id <= 0 {
                    return Err(Invalid);
                }
                if op == "open" {
                    Action::Open(space, id)
                } else {
                    Action::Withdraw(space, id)
                }
            }
            _ => return Err(Invalid),
        };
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
                Action::List | Action::Review(_) | Action::Send(_) | Action::Pins(_)
            ) {
            Some(self.seat(target, &credential)?)
        } else {
            None
        };
        let caller = Caller {
            authority: state.authority.clone(),
            people: state.people.clone(),
            target,
            credential,
        };
        let (_, _, credential) = self.resume(&bearer.client, &bearer.ticket)?;
        let delivery = Caller {
            authority: state.authority.clone(),
            people: state.people.clone(),
            target,
            credential,
        };
        let council = self.council()?;
        Ok(Reply::Chat(Box::pin(async move {
            let row = match seat {
                Some(work) => work.await?,
                None => "local".into(),
            };
            let (answer, permit) = council
                .run(caller, None, move |desk, _, client| {
                    desk.chat(client, &row, &names, action)
                })
                .await?;
            let text = serde_json::to_vec(&answer).map_err(|_| Invalid)?;
            Ok((text, Delivery(delivery, permit)))
        })))
    }
}
