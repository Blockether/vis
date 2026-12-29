//! One picker per connection and tab. Device uploads and host paths never enter it.
#[path = "project_picker/answer.rs"]
mod answer;
#[path = "project_picker/browse.rs"]
pub(crate) mod browse;
#[cfg(any(target_os = "macos", target_os = "linux"))]
#[path = "project_picker/files.rs"]
pub(crate) mod files;
#[cfg(any(target_os = "macos", target_os = "linux"))]
#[path = "project_picker/personal.rs"]
pub(crate) mod personal;
use super::{Action, Pin, Requests, project_files::FileContent};
use crate::client_proof::{
    authority::Client,
    credentials::{Approved, Login},
    enrollment::Target,
};
use answer::{Answer, Attached};
use serde::Deserialize;
use std::{
    borrow::Cow,
    collections::BTreeMap,
    time::{Duration, Instant},
};
use vis_contract::foreign;
use vis_store::{Error, Result};

/// The outline of a request. Serde also reads a struct from an array, so each level of a body must
/// be an object here. The body is read again for its fields: that refuses a field that comes twice.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Outline<'a> {
    #[serde(borrow)]
    action: Level<BTreeMap<String, Level<ActionFields<'a>>>>,
}

/// An object, or `None` for any other JSON.
#[derive(Default, Deserialize)]
#[serde(transparent)]
struct Level<T>(
    #[serde(
        deserialize_with = "foreign::maybe",
        bound(deserialize = "T: Deserialize<'de>")
    )]
    Option<T>,
);

#[derive(Default, Deserialize)]
#[serde(default)]
struct ActionFields<'a> {
    #[serde(borrow, deserialize_with = "foreign::word")]
    format: Option<Cow<'a, str>>,
}

impl<'a> Outline<'a> {
    /// `None` for a body that is no object.
    fn read(body: &'a [u8]) -> Option<Self> {
        serde_json::from_slice::<Level<Self>>(body).ok()?.0
    }

    /// The fields of the only action. `None` when the body has none, or one that is no object.
    fn only_action(&self) -> Option<&ActionFields<'a>> {
        let actions = self.action.0.as_ref()?;
        let mut fields = actions.values();
        let only = fields.next()?.0.as_ref();
        only.filter(|_| fields.next().is_none())
    }
}

#[derive(Default)]
pub(crate) struct Picker(Option<Selection>);

struct Selection {
    id: String,
    project: String,
    pin: Pin,
    target: Target,
    login: Login,
    pending: Option<Download>,
}

struct Download {
    ticket: String,
    issued: Instant,
    content: FileContent<Vec<u8>>,
}

#[derive(Clone, Copy, Deserialize)]
#[serde(rename_all = "lowercase")]
pub(crate) enum TextFormat {
    Markdown,
    Text,
}

impl TextFormat {
    pub(crate) fn extension(self) -> &'static str {
        match self {
            Self::Markdown => "md",
            Self::Text => "txt",
        }
    }
    pub(crate) fn media_type(self) -> &'static str {
        match self {
            Self::Markdown => "text/markdown",
            Self::Text => "text/plain",
        }
    }
    pub(crate) fn from_path(path: &str) -> Option<Self> {
        match path.rsplit_once('.')?.1 {
            "md" => Some(Self::Markdown),
            "txt" => Some(Self::Text),
            _ => None,
        }
    }
}

pub(crate) enum Query<'a> {
    #[cfg(any(target_os = "linux", target_os = "macos"))]
    SaveAttachment(TextFormat, &'a str),
    Search(&'a str),
    Suggest(&'a str),
    Size(&'a str),
    Preview(&'a str),
    Prepare(&'a str),
    Redeem(&'a str),
}

pub(crate) enum Reply {
    #[cfg(any(target_os = "linux", target_os = "macos"))]
    Saved(String),
    /// The first names, and whether more files match.
    Names(Vec<String>, bool),
    Size(u64),
    Preview(String),
    Ticket(String),
    Bytes(Vec<u8>),
}

fn identifier() -> Result<String> {
    let mut bytes = [0; 16];
    getrandom::fill(&mut bytes).map_err(|_| Error::Closed)?;
    Ok(format!("{:032x}", u128::from_be_bytes(bytes)))
}

fn valid(issued: Instant) -> bool {
    Instant::now()
        .checked_duration_since(issued)
        .is_some_and(|age| age < Duration::from_secs(60))
}

impl Picker {
    pub(crate) fn select(
        &mut self,
        requests: &mut Requests<'_>,
        client: Client<'_, impl Approved>,
        project: &str,
    ) -> Result<String> {
        self.select_for(requests, &client, project)
    }

    fn select_for(
        &mut self,
        requests: &mut Requests<'_>,
        client: &Client<'_, impl Approved>,
        project: &str,
    ) -> Result<String> {
        self.0 = None;
        let pin = client
            .authority
            .interactive(client.credential, client.target, client.parties, |proof| {
                requests
                    .0
                    .project_archive()?
                    .assignment(proof, project)?
                    .read_pin()
            })
            .map_err(|_| Error::Closed)?
            .map_err(|_| Error::Closed)?;
        requests.root(project).map_err(|_| Error::Closed)?;
        let id = identifier()?;
        requests
            .perform(client, project, &pin, Action::Read, || {
                self.0 = Some(Selection {
                    id: id.clone(),
                    project: project.to_owned(),
                    pin: pin.clone(),
                    target: client.target,
                    login: client.credential.login(),
                    pending: None,
                });
                Ok(())
            })
            .map_err(|_| Error::Closed)?;
        Ok(id)
    }

    /// The callback must publish synchronously under the final live grant.
    pub(crate) fn request(
        &mut self,
        requests: &mut Requests<'_>,
        client: Client<'_, impl Approved>,
        project: &str,
        id: &str,
        query: Query<'_>,
        send: impl FnOnce(Reply),
    ) -> Result<()> {
        let selection = self.0.as_mut().ok_or(Error::Closed)?;
        if selection.id != id || selection.project != project {
            return Err(Error::Closed);
        }
        let pin = &selection.pin;
        if selection.target != client.target
            || !selection.login.matches(client.credential)
            || requests
                .perform(&client, project, pin, Action::Read, || Ok(()))
                .is_err()
        {
            self.0 = None;
            return Err(Error::Closed);
        }
        let Client {
            authority,
            credential,
            target,
            parties,
        } = &client;
        let caller = || Client {
            authority: *authority,
            credential,
            target: *target,
            parties,
        };
        let stat = |requests: &mut Requests<'_>, path: &str| {
            requests.file_size(caller(), project, pin, path)
        };
        let result = match query {
            #[cfg(any(target_os = "linux", target_os = "macos"))]
            Query::SaveAttachment(format, text) => {
                let name = requests
                    .save_attachment(format, caller(), project, pin, text)
                    .map_err(|_| Error::Closed)?;
                // A write alone cannot publish the generated name.
                stat(requests, &name)
                    .and_then(|file| file.publish(requests, caller(), |_| send(Reply::Saved(name))))
            }
            Query::Search(text) => {
                requests
                    .file_names(caller(), project, pin, text)
                    .and_then(|names| {
                        names.publish(requests, caller(), |v, more| send(Reply::Names(v, more)))
                    })
            }
            Query::Suggest(text) => requests
                .file_suggestions(caller(), project, pin, text)
                .and_then(|names| {
                    names.publish(requests, caller(), |v, more| send(Reply::Names(v, more)))
                }),
            Query::Size(path) => stat(requests, path)
                .and_then(|file| file.publish(requests, caller(), |v| send(Reply::Size(v)))),
            Query::Preview(path) => stat(requests, path)
                .and_then(|file| file.preview(requests, caller()))
                .and_then(|preview| {
                    preview.publish(requests, caller(), |v| send(Reply::Preview(v)))
                }),
            Query::Prepare(path) => {
                selection.pending = None;
                let ticket = identifier()?;
                let content = stat(requests, path)
                    .and_then(|file| file.download(requests, caller()))
                    .map_err(|_| Error::Closed)?;
                requests.perform(&client, project, pin, Action::Read, || {
                    selection.pending = Some(Download {
                        ticket: ticket.clone(),
                        issued: Instant::now(),
                        content,
                    });
                    send(Reply::Ticket(ticket));
                    Ok(())
                })
            }
            Query::Redeem(ticket) => {
                let pending = selection
                    .pending
                    .take()
                    .filter(|d| d.ticket == ticket && valid(d.issued))
                    .ok_or(Error::Closed)?;
                let mut delivered = false;
                pending
                    .content
                    .publish(requests, caller(), |v| {
                        if valid(pending.issued) {
                            delivered = true;
                            send(Reply::Bytes(v));
                        }
                    })
                    .map_err(|_| Error::Closed)?;
                delivered.then_some(()).ok_or(Error::Closed)
            }
        };
        result.map_err(|_| Error::Closed)
    }

    #[cfg(test)]
    pub(crate) fn expire(&mut self) {
        self.0.as_mut().unwrap().pending.as_mut().unwrap().issued -= Duration::from_secs(60);
    }
}
