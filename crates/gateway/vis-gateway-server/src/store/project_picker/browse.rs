//! One shared project candidate supplied by the host, scoped to one tab.
//! Only the picker can publish its metadata or content.
use super::{
    Answer, Approved, Attached, Client, Error, Login, Picker, Query, Reply, Requests, Result,
    Target, TextFormat, answer::Shared,
};
use serde::Deserialize;
use serde_json::Value;
use vis_codec::base64::base64_encode;

pub(crate) struct Browser {
    target: Target,
    login: Login,
    project: String,
    name: String,
    owner: String,
    picker: Picker,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Discover {
    discover: bool,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Request {
    project: String,
    action: Action,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields, rename_all = "lowercase")]
enum Action {
    Preview { path: String, selection: String },
    Prepare { path: String, selection: String },
    Redeem { ticket: String, selection: String },
}

impl Browser {
    pub(crate) fn new(
        client: &Client<'_, impl Approved>,
        project: &str,
        name: &str,
        owner: &str,
    ) -> Self {
        Self {
            target: client.target,
            login: client.credential.login(),
            project: project.into(),
            name: name.into(),
            owner: owner.into(),
            picker: Picker::default(),
        }
    }

    /// The caller must enqueue the response synchronously, without awaiting a peer.
    pub(crate) fn dispatch(
        &mut self,
        requests: &mut Requests<'_>,
        client: Client<'_, impl Approved>,
        body: &[u8],
        send: impl FnOnce(Answer),
    ) {
        // Serde also accepts positional arrays for structs. Require objects at
        // each level and still decode the original bytes to reject duplicates.
        let Ok(Value::Object(fields)) = serde_json::from_slice::<Value>(body) else {
            send(Answer::DENIED);
            return;
        };
        let discover = matches!(
            serde_json::from_slice(body),
            Ok(Discover { discover: true })
        );
        if !discover
            && !fields
                .get("action")
                .and_then(Value::as_object)
                .is_some_and(|action| action.len() == 1 && action.values().all(Value::is_object))
        {
            send(Answer::DENIED);
            return;
        }
        let mut pending = Some(send);
        let _ = self.handle(requests, client, body, discover, |value| {
            if let Some(send) = pending.take() {
                send(value);
            }
        });
        if let Some(send) = pending {
            send(if discover {
                Answer::Shared(None)
            } else {
                Answer::DENIED
            });
        }
    }

    fn handle(
        &mut self,
        requests: &mut Requests<'_>,
        client: Client<'_, impl Approved>,
        body: &[u8],
        discover: bool,
        send: impl FnOnce(Answer),
    ) -> Result<()> {
        if self.target != client.target || !self.login.matches(client.credential) {
            return Err(Error::Closed);
        }
        let project = &self.project;
        if discover {
            let selection = self.picker.select_for(requests, &client, project)?;
            let binding = requests.binding(project)?;
            if binding.personal.is_some() || binding.selected.is_some() {
                self.picker = Picker::default();
                return Err(Error::Closed);
            }
            return self.picker.request(
                requests,
                client,
                project,
                &selection,
                Query::Search(""),
                |reply| {
                    if let Reply::Names(paths, more) = reply {
                        send(Answer::Shared(Some(Shared {
                            project: project.clone(),
                            name: self.name.clone(),
                            owner: self.owner.clone(),
                            paths,
                            more,
                            selection: selection.clone(),
                        })));
                    }
                },
            );
        }
        let input: Request = serde_json::from_slice(body).map_err(|_| Error::Closed)?;
        if input.project != *project {
            return Err(Error::Closed);
        }
        let (selection, query) = match &input.action {
            Action::Preview { path, selection } => (selection, Query::Preview(path)),
            Action::Prepare { path, selection } => (selection, Query::Prepare(path)),
            Action::Redeem { ticket, selection } => (selection, Query::Redeem(ticket)),
        };
        self.picker.request(
            requests,
            client,
            project,
            selection,
            query,
            |reply| match reply {
                Reply::Preview(text) => {
                    let Action::Preview { path, .. } = &input.action else {
                        return;
                    };
                    let Some(format) = TextFormat::from_path(path) else {
                        return;
                    };
                    let name = path.rsplit('/').next().unwrap_or_default();
                    send(Answer::Attachment(Attached::text(
                        name.into(),
                        format,
                        &text,
                    )));
                }
                Reply::Ticket(ticket) => send(Answer::Ticket(ticket)),
                Reply::Bytes(bytes) => send(Answer::Base64(base64_encode(&bytes))),
                _ => {}
            },
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{
        client_proof::tests::enrollment::credentials::council::{with_clients, with_people},
        store::{
            backend::Backend,
            project_admin::{ProjectAdmin, Right},
        },
    };
    use serde_json::json;
    use std::{fs, os::unix::fs::DirBuilderExt};

    #[tokio::test]
    async fn downloads_require_the_listing_login_tab_and_current_grant() {
        let (_, home) = crate::host::runtime::scratch::create("vis-project-browser-").unwrap();
        let home = home.canonicalize().unwrap();
        for area in ["council", "personal", "shared"] {
            fs::DirBuilder::new()
                .mode(0o700)
                .create(home.join(area))
                .unwrap();
        }
        let project = "11111111-2222-4333-8444-555555555555";
        let mut setup = None;
        with_people(|clients, people| setup = Some((clients.client(1).target.gateway, people[1])));
        let (gateway, reader) = setup.unwrap();
        let (store, mut admin, worker) =
            ProjectAdmin::fixture(Backend::SqliteMemory, home.clone(), gateway)
                .await
                .unwrap();
        admin
            .protect_personal(fs::File::open(home.join("personal")).unwrap())
            .await
            .unwrap();
        fs::write(home.join("shared/data.txt"), "abc").unwrap();
        admin
            .bind_root(project, fs::File::open(home.join("shared")).unwrap())
            .await
            .unwrap();
        admin
            .grant(reader, project, vec![(Right::Read, u64::MAX)])
            .await
            .unwrap();
        store
            .call(move |mut requests| {
                with_clients(|mut clients| {
                    let tab = |i| Browser::new(&clients.client(i), project, "Data", "Manager");
                    let mut first = tab(1);
                    let mut other = tab(1);
                    let mut denied = tab(0);
                    let mut ask = |tab: &mut Browser, who, body: Value| {
                        let mut out = None;
                        let bytes = serde_json::to_vec(&body).unwrap();
                        tab.dispatch(&mut requests, clients.client(who), &bytes, |v| {
                            out = Some(json!(v))
                        });
                        out.unwrap()
                    };
                    let discover = json!({"discover":true});
                    assert_eq!(
                        ask(&mut denied, 0, discover.clone()),
                        json!({"shared":null})
                    );
                    let listing = ask(&mut first, 1, discover.clone());
                    assert_eq!(listing["shared"]["paths"], json!(["data.txt"]));
                    let selection = &listing["shared"]["selection"];
                    let action = |command: Value| json!({"project":project,"action":command});
                    let prepare =
                        action(json!({"prepare":{"path":"data.txt","selection":selection}}));
                    let no = json!({"denied":true});
                    for invalid in [
                        json!([true]),
                        json!([project, prepare["action"]]),
                        action(json!({"prepare":["data.txt",selection]})),
                        action(json!({"prepare":{
                            "path":"data.txt","selection":selection,"extra":true
                        }})),
                        action(json!({"save":{"format":"text","text":"forbidden"}})),
                    ] {
                        assert_eq!(ask(&mut first, 1, invalid), no);
                    }
                    assert_eq!(ask(&mut first, 0, prepare.clone()), no);
                    let other_listing = ask(&mut other, 1, discover.clone());
                    assert_eq!(ask(&mut other, 1, prepare.clone()), no);
                    // This tab will not observe the withdrawal or refresh its listing.
                    let other_preview = action(json!({"preview":{
                        "path":"data.txt","selection":other_listing["shared"]["selection"]
                    }}));
                    let mut wrong_project = other_preview.clone();
                    wrong_project["project"] = json!("22222222-3333-4444-8555-666666666666");
                    assert_eq!(ask(&mut other, 1, wrong_project), no);
                    assert_eq!(
                        ask(&mut other, 1, other_preview.clone())["attachment"]["base64"],
                        "YWJj"
                    );
                    let ticket = ask(&mut first, 1, prepare.clone())["ticket"]
                        .as_str()
                        .unwrap()
                        .to_owned();
                    let redeem = action(json!({"redeem":{"ticket":ticket,"selection":selection}}));
                    assert_eq!(ask(&mut first, 1, redeem.clone()), json!({"base64":"YWJj"}));
                    assert_eq!(ask(&mut first, 1, redeem), no);
                    let preview =
                        action(json!({"preview":{"path":"data.txt","selection":selection}}));
                    assert_eq!(
                        ask(&mut first, 1, preview)["attachment"]["filename"],
                        "data.txt"
                    );
                    let listing = ask(&mut first, 1, discover.clone());
                    assert_eq!(ask(&mut first, 1, prepare), no);
                    // This reader has no Personal binding. Withdraw the sole
                    // Read grant while the same login holds a download ticket.
                    let selection = &listing["shared"]["selection"];
                    let ticket = ask(
                        &mut first,
                        1,
                        action(json!({"prepare":{
                            "path":"data.txt","selection":selection
                        }})),
                    )["ticket"]
                        .as_str()
                        .unwrap()
                        .to_owned();
                    // Apply the same empty replacement as ProjectAdmin::withdraw
                    // on this worker, without dropping the client's authority.
                    requests
                        .0
                        .project_archive()
                        .unwrap()
                        .replace_project(reader, project, &[])
                        .unwrap();
                    for (body, expected) in [
                        (
                            action(json!({"redeem":{"ticket":ticket,"selection":selection}})),
                            no,
                        ),
                        (discover, json!({"shared":null})),
                    ] {
                        let mut out = None;
                        first.dispatch(
                            &mut requests,
                            clients.client(1),
                            &serde_json::to_vec(&body).unwrap(),
                            |v| out = Some(json!(v)),
                        );
                        assert_eq!(out, Some(expected));
                    }
                    // Restore access so the login test still isolates login changes.
                    requests
                        .0
                        .project_archive()
                        .unwrap()
                        .replace_project(reader, project, &[(Right::Read, u64::MAX)])
                        .unwrap();
                    // A replacement grant must not revive the old selection, even
                    // before discover resets the picker. Deny without metadata.
                    let mut stale = None;
                    other.dispatch(
                        &mut requests,
                        clients.client(1),
                        &serde_json::to_vec(&other_preview).unwrap(),
                        |reply| stale = Some(json!(reply)),
                    );
                    assert_eq!(stale, Some(json!({"denied":true})));
                    let mut fresh = None;
                    other.dispatch(
                        &mut requests,
                        clients.client(1),
                        br#"{"discover":true}"#,
                        |reply| fresh = Some(json!(reply)),
                    );
                    let fresh = fresh.unwrap();
                    assert_eq!(fresh["shared"]["paths"], json!(["data.txt"]));
                    assert_ne!(
                        fresh["shared"]["selection"],
                        other_listing["shared"]["selection"]
                    );
                    clients.login_again(1, 9);
                    first.dispatch(
                        &mut requests,
                        clients.client(1),
                        br#"{"discover":true}"#,
                        |reply| assert_eq!(json!(reply), json!({"shared":null})),
                    );
                });
                Ok(())
            })
            .await
            .unwrap();
        drop((store, admin));
        worker.join().unwrap();
        fs::remove_dir_all(home).unwrap();
    }
}
