//! Council operations. A member invites, writes and sends. Only the gateway
//! owner answers, edits the links and opens a file. No model runs here.
use super::{Bearer, Invalid, Later, empty, hex, read};
use crate::{
    client_proof::site::{Installation, Site, projects::Caller},
    store::project_admin::note_share::desk::{Action, Reply},
};
use serde::Deserialize;
use serde_json::{Value, json};
use vis_store::Error;

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct One {
    session: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Save {
    text: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Review {
    session: String,
    path: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Ticket {
    session: String,
    ticket: String,
}

/// `sessions: null` declines the invitation.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Decide {
    session: String,
    ticket: String,
    sessions: Option<Vec<String>>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Replace {
    session: String,
    ticket: String,
    sessions: Vec<String>,
}

fn rows(list: Vec<(String, String)>) -> Vec<Value> {
    list.into_iter()
        .map(|(id, title)| json!({"id": id, "title": title}))
        .collect()
}

fn answer(reply: Reply) -> Value {
    match reply {
        Reply::Pending => json!({"state": "pending"}),
        Reply::Declined => json!({"state": "declined"}),
        Reply::Joined => json!({"state": "joined"}),
        Reply::Updated => json!({"state": "updated"}),
        Reply::Ticket(ticket, choices) => json!({"ticket": ticket, "sessions": rows(choices)}),
        Reply::Editing {
            ticket,
            choices,
            linked,
        } => json!({"ticket": ticket, "sessions": rows(choices), "linked": linked}),
    }
}

impl<I: Installation> Site<I> {
    pub(super) fn council_call(
        &mut self,
        action: &str,
        bearer: &Bearer,
        body: &[u8],
    ) -> Result<Later, Invalid> {
        let (state, target, credential) = self.resume(&bearer.client, &bearer.ticket)?;
        let caller = Caller {
            authority: state.authority.clone(),
            people: state.people.clone(),
            target,
            credential,
        };
        let council = self.council()?;
        // Lists the people only for the live owner.
        match self.people(target, &caller.credential) {
            Ok(people) => match action {
                "" => {
                    empty(body)?;
                    let links: Vec<_> = council
                        .links()?
                        .into_iter()
                        .map(|(id, person)| json!({"session": id, "human": hex(person.id().as_bytes())}))
                        .collect();
                    Ok(Box::pin(async move { Ok(json!({"links": links})) }))
                }
                "/check" => {
                    let One { session } = read(body)?;
                    let other = council.person(&session)?;
                    Ok(Box::pin(async move {
                        council
                            .run(caller, Some(other), move |desk, _, client| {
                                desk.reader(client, &session, Action::Check).map(answer)
                            })
                            .await
                    }))
                }
                "/decide" => {
                    let input: Decide = read(body)?;
                    let other = council.person(&input.session)?;
                    Ok(Box::pin(async move {
                        council
                            .run(caller, Some(other), move |desk, _, client| {
                                let choice = input.sessions.as_deref();
                                let action = Action::Decide(&input.ticket, choice);
                                desk.reader(client, &input.session, action).map(answer)
                            })
                            .await
                    }))
                }
                "/manage" => {
                    let One { session } = read(body)?;
                    let other = council.person(&session)?;
                    Ok(Box::pin(async move {
                        council
                            .run(caller, Some(other), move |desk, _, client| {
                                let space = desk.space(&session)?;
                                desk.reader(client, &session, Action::Manage(&space))
                                    .map(answer)
                            })
                            .await
                    }))
                }
                "/replace" => {
                    let input: Replace = read(body)?;
                    let other = council.person(&input.session)?;
                    Ok(Box::pin(async move {
                        council
                            .run(caller, Some(other), move |desk, _, client| {
                                let action = Action::Replace(&input.ticket, &input.sessions);
                                desk.reader(client, &input.session, action).map(answer)
                            })
                            .await
                    }))
                }
                "/open" => {
                    let One { session } = read(body)?;
                    let other = council.person(&session)?;
                    let name = people
                        .into_iter()
                        .find(|person| person.id == other)
                        .ok_or(Invalid)?
                        .name;
                    Ok(Box::pin(async move {
                        council
                            .run(caller, Some(other), move |desk, requests, client| {
                                let mut opened = None;
                                desk.open(
                                    requests,
                                    client,
                                    &session,
                                    |author, bytes, sessions, delivery, open, file| {
                                        opened = String::from_utf8(bytes).ok().map(|text| {
                                            json!({
                                                "author": {
                                                    "human": hex(author.id().as_bytes()),
                                                    "name": name,
                                                },
                                                "file": {
                                                    "name": file.name(),
                                                    "media_type": file.media_type(),
                                                    "version": file.revision().get(),
                                                    "text": text,
                                                },
                                                "sessions": sessions,
                                                "delivery": delivery,
                                                "open": open,
                                            })
                                        });
                                    },
                                )?;
                                opened.ok_or(Error::Closed)
                            })
                            .await
                    }))
                }
                _ => Err(Invalid),
            },
            Err(_) => self.council_member(action, caller, body),
        }
    }

    fn council_member(&self, action: &str, caller: Caller, body: &[u8]) -> Result<Later, Invalid> {
        let council = self.council()?;
        let me = caller.target.human;
        let owner = Some(council.owner()?.id());
        match action {
            "" => {
                empty(body)?;
                let links: Vec<_> = council
                    .links()?
                    .into_iter()
                    .filter(|(_, person)| person.id() == me)
                    .map(|(id, _)| json!({"session": id}))
                    .collect();
                Ok(Box::pin(async move { Ok(json!({"links": links})) }))
            }
            "/invite" | "/status" => {
                let One { session } = read(body)?;
                let entered = self.council_entry(caller.target, &caller.credential)?;
                let invite = action == "/invite";
                Ok(Box::pin(async move {
                    let member = council.enter(entered).await?;
                    council
                        .run(caller, owner, move |desk, _, client| {
                            let action = if invite {
                                Action::Invite
                            } else {
                                Action::Status
                            };
                            desk.author(client, member.seat(session)?, action)
                                .map(answer)
                        })
                        .await
                }))
            }
            "/save" => {
                let Save { text } = read(body)?;
                let entered = self.council_entry(caller.target, &caller.credential)?;
                Ok(Box::pin(async move {
                    let member = council.enter(entered).await?;
                    council
                        .run(caller, owner, move |_, requests, client| {
                            let path = member.save(requests, client, &text)?;
                            Ok(json!({"path": path}))
                        })
                        .await
                }))
            }
            "/review" => {
                let Review { session, path } = read(body)?;
                let entered = self.council_entry(caller.target, &caller.credential)?;
                Ok(Box::pin(async move {
                    let member = council.enter(entered).await?;
                    council
                        .run(caller, owner, move |desk, requests, client| {
                            let mut shown = None;
                            desk.review(
                                requests,
                                client,
                                (&session, &path),
                                member.route(),
                                |ticket, copy| {
                                    let file = copy.descriptor();
                                    shown = std::str::from_utf8(copy.bytes()).ok().map(|text| {
                                        json!({
                                            "ticket": ticket,
                                            "file": {
                                                "name": file.name(),
                                                "media_type": file.media_type(),
                                                "text": text,
                                            },
                                        })
                                    });
                                },
                            )?;
                            shown.ok_or(Error::Closed)
                        })
                        .await
                }))
            }
            "/cancel" | "/send" => {
                let Ticket { session, ticket } = read(body)?;
                let send = action == "/send";
                Ok(Box::pin(async move {
                    council
                        .run(caller, owner, move |desk, requests, client| {
                            if send {
                                desk.send(requests, client, &session, &ticket)?;
                            } else {
                                desk.cancel(client, &session, &ticket)?;
                            }
                            Ok(json!({"sent": send}))
                        })
                        .await
                }))
            }
            _ => Err(Invalid),
        }
    }
}
