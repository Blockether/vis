//! Council operations. A member invites. Only the gateway owner answers and edits
//! the links. Both send files and read the history of a link. No model runs here.
use super::{Bearer, Invalid, Later, empty, hex, read};
use crate::{
    client_proof::site::{Installation, Site, projects::Caller},
    store::project_admin::note_share::desk::{Action, Opened, Reply},
};
use serde::Deserialize;
use serde_json::{Value, json};
use vis_crypto::IdentityId;
use vis_store::Error;
use vis_store_sqlite::spaces::council::SentFile;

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

/// Without a file, the newest one of the other person.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct OpenFile {
    session: String,
    file: Option<i64>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Prepare {
    session: String,
    text: String,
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
        Reply::Expired => json!({"state": "expired"}),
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

/// One file for the people of its link. `name` is the author as the reader sees it.
fn opened(file: Opened, name: Option<&str>) -> vis_store::Result<Value> {
    let open =
        vis_gateway_core::ports::Random::uuid(&crate::server::NativeRandom).ok_or(Error::Closed)?;
    Ok(json!({
        "author": {"human": hex(file.author.id().as_bytes()), "name": name},
        "file": {
            "name": file.file.name,
            "media_type": file.file.media_type,
            "version": 1,
            "text": file.file.text,
        },
        "sessions": file.sessions,
        "delivery": file.id.to_string(),
        "open": open,
    }))
}

/// The history of one link for `me`, without the texts.
fn history(files: Vec<SentFile>, me: IdentityId) -> Value {
    let files: Vec<_> = files
        .into_iter()
        .map(|file| {
            json!({
                "id": file.id,
                "name": file.name,
                "sent_at": file.sent_at,
                "mine": file.author == *me.as_bytes(),
            })
        })
        .collect();
    json!({"files": files})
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
        match self.owner_people(target, &caller.credential)? {
            Some(people) => match action {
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
                    let OpenFile { session, file } = read(body)?;
                    let other = council.person(&session)?;
                    let name = people
                        .into_iter()
                        .find(|person| person.id == other)
                        .ok_or(Invalid)?
                        .name;
                    Ok(Box::pin(async move {
                        council
                            .run(caller, Some(other), move |desk, _, client| {
                                let file = desk.open(client, &session, file)?;
                                let theirs = file.author.id() == other;
                                opened(file, name.as_deref().filter(|_| theirs))
                            })
                            .await
                    }))
                }
                "/files" => {
                    let One { session } = read(body)?;
                    let other = council.person(&session)?;
                    let me = caller.target.human;
                    Ok(Box::pin(async move {
                        council
                            .run(caller, Some(other), move |desk, _, client| {
                                Ok(history(desk.history(client, &session)?, me))
                            })
                            .await
                    }))
                }
                "/prepare" => {
                    let Prepare { session, text } = read(body)?;
                    let other = council.person(&session)?;
                    Ok(Box::pin(async move {
                        council
                            .run(caller, Some(other), move |desk, _, client| {
                                let (ticket, file) = desk.prepare(client, &session, &text)?;
                                Ok(json!({
                                    "ticket": ticket,
                                    "file": {
                                        "name": file.name,
                                        "media_type": file.media_type,
                                        "text": file.text,
                                    },
                                }))
                            })
                            .await
                    }))
                }
                "/share" | "/discard" => {
                    let Ticket { session, ticket } = read(body)?;
                    let other = council.person(&session)?;
                    let send = action == "/share";
                    Ok(Box::pin(async move {
                        council
                            .run(caller, Some(other), move |desk, _, client| {
                                desk.confirm(client, &session, &ticket, send)?;
                                Ok(json!({"sent": send}))
                            })
                            .await
                    }))
                }
                _ => Err(Invalid),
            },
            None => self.council_member(action, caller, body),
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
                    let member = council.enter(entered, &caller).await?;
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
            "/open" => {
                let OpenFile { session, file } = read(body)?;
                Ok(Box::pin(async move {
                    council
                        .run(caller, owner, move |desk, _, client| {
                            opened(desk.open(client, &session, file)?, None)
                        })
                        .await
                }))
            }
            "/files" => {
                let One { session } = read(body)?;
                Ok(Box::pin(async move {
                    council
                        .run(caller, owner, move |desk, _, client| {
                            Ok(history(desk.history(client, &session)?, me))
                        })
                        .await
                }))
            }
            "/save" => {
                let Save { text } = read(body)?;
                let entered = self.council_entry(caller.target, &caller.credential)?;
                Ok(Box::pin(async move {
                    let member = council.enter(entered, &caller).await?;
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
                    let member = council.enter(entered, &caller).await?;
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
