//! Text attachments for one authenticated Personal project. Only a fresh
//! adapter can establish a new selection after a grant changes.
use super::{
    Answer, Approved, Attached, Client, Error, Login, Outline, Picker, Query, Reply, Requests,
    Result, Target, TextFormat,
};
use serde::Deserialize;

pub(crate) struct Personal {
    target: Target,
    login: Login,
    project: String,
    picker: Picker,
    selection: Option<String>,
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
    Save { text: String, format: TextFormat },
    Preview { path: String },
}

fn note_format(path: &str) -> Option<TextFormat> {
    let (id, _) = path.strip_prefix("note-")?.rsplit_once('.')?;
    if id.len() != 32
        || !id
            .bytes()
            .all(|b| b.is_ascii_digit() || (b'a'..=b'f').contains(&b))
    {
        return None;
    }
    TextFormat::from_path(path)
}

fn parse(body: &[u8]) -> Result<Request> {
    let outline = Outline::read(body).ok_or(Error::Closed)?;
    let fields = outline.only_action().ok_or(Error::Closed)?;
    let input: Request = serde_json::from_slice(body).map_err(|_| Error::Closed)?;
    match &input.action {
        // Serde also reads a format from an object. Only a text names one here.
        Action::Save { text, .. }
            if fields.format.is_some()
                && !text.is_empty()
                && text.len() <= 2 * 1024 * 1024
                && !text.contains('\0') =>
        {
            Ok(input)
        }
        Action::Preview { path } if note_format(path).is_some() => Ok(input),
        _ => Err(Error::Closed),
    }
}

impl Personal {
    pub(crate) fn new(client: &Client<'_, impl Approved>, project: &str) -> Self {
        Self {
            target: client.target,
            login: client.credential.login(),
            project: project.to_owned(),
            picker: Picker::default(),
            selection: None,
        }
    }

    /// Enqueue synchronously during the final picker check.
    pub(crate) fn dispatch(
        &mut self,
        requests: &mut Requests<'_>,
        client: Client<'_, impl Approved>,
        body: &[u8],
        send: impl FnOnce(Answer),
    ) {
        let mut pending = Some(send);
        let _ = self.handle(requests, client, body, |value| {
            if let Some(send) = pending.take() {
                send(value);
            }
        });
        if let Some(send) = pending {
            send(Answer::DENIED);
        }
    }

    fn handle(
        &mut self,
        requests: &mut Requests<'_>,
        client: Client<'_, impl Approved>,
        body: &[u8],
        send: impl FnOnce(Answer),
    ) -> Result<()> {
        let request = parse(body)?;
        if self.target != client.target
            || !self.login.matches(client.credential)
            || self.project != request.project
            || requests.binding(&self.project)?.personal != Some(client.target.human)
        {
            return Err(Error::Closed);
        }
        let (query, format) = match &request.action {
            Action::Save { text, format } => (Query::SaveAttachment(*format, text), *format),
            Action::Preview { path } => (
                Query::Preview(path),
                note_format(path).ok_or(Error::Closed)?,
            ),
        };
        if self.selection.is_none() {
            self.selection = Some(self.picker.select_for(requests, &client, &self.project)?);
        }
        let selection = self.selection.as_deref().ok_or(Error::Closed)?;
        self.picker.request(
            requests,
            client,
            &self.project,
            selection,
            query,
            |reply| match reply {
                Reply::Saved(name) => send(Answer::Saved(name)),
                Reply::Preview(text) if !text.is_empty() => {
                    let name = format!("attachment.{}", format.extension());
                    send(Answer::Attachment(Attached::text(name, format, &text)));
                }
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
        identity_files::bootstrap::personal::{self, Membership, Policy},
        store::{
            backend::Backend,
            project_admin::{ProjectAdmin, Right},
        },
    };
    use serde_json::{Value, json};
    use std::{
        fs::{self, File},
        os::unix::fs::DirBuilderExt,
        path::Path,
    };
    use vis_crypto::{IdentityId, jws::Invalid};
    use vis_gateway_core::membership::Role;

    struct Member;
    impl Policy for Member {
        fn active(&self, _: IdentityId, _: IdentityId) -> std::result::Result<Membership, Invalid> {
            Ok(Membership {
                role: Role::Member,
                admission: [1; 32],
                returning: false,
            })
        }
        fn reserve(
            &self,
            _: IdentityId,
            _: IdentityId,
            _: [u8; 32],
        ) -> std::result::Result<(), Invalid> {
            Ok(())
        }
        fn isolated(
            &self,
            _: IdentityId,
            _: IdentityId,
            _: &Path,
        ) -> std::result::Result<(), Invalid> {
            Ok(())
        }
    }

    fn save(format: &str) -> Value {
        json!({"save":{"text":"abc","format":format}})
    }

    #[test]
    fn only_exact_personal_note_commands_are_accepted() {
        let project = "11111111-2222-4333-8444-555555555555";
        let path = "note-0123456789abcdef0123456789abcdef.md";
        let command = |action: Value| json!({"project":project,"action":action});
        let accepts = |v: Value| parse(&serde_json::to_vec(&v).unwrap()).is_ok();
        assert!(accepts(command(save("markdown"))));
        assert!(accepts(command(json!({"preview":{"path":path}}))));
        for body in [
            json!([project, save("text")]),
            command(json!({"save":["abc","text"]})),
            command(json!({"preview":[path]})),
            command(json!({"preview":{"path":path,"selection":null}})),
            command(json!({"save":{"text":"abc","format":"text","path":path}})),
            command(json!({"save":{"text":"abc","format":{"text":null}}})),
            command(save("html")),
            command(json!({"save":{"text":"","format":"text"}})),
            command(json!({"save":{"text":"a\u{0}b","format":"text"}})),
        ] {
            assert!(!accepts(body));
        }
        for bad in [
            "report.txt",
            "../note-0123456789abcdef0123456789abcdef.md",
            "note-123.md",
            "note-0123456789ABCDEF0123456789abcdef.md",
            "note-0123456789abcdef0123456789abcdef.md.txt",
            "note-0123456789abcdef0123456789abcdef.html",
        ] {
            assert!(!accepts(command(json!({"preview":{"path":bad}}))));
        }
    }

    #[tokio::test]
    async fn private_notes_require_the_current_login_and_own_personal_root() {
        let (_, home) = crate::host::runtime::scratch::create("vis-project-notes-").unwrap();
        let home = home.canonicalize().unwrap();
        let base = home.join("personal");
        for area in ["personal", "shared", "council"] {
            fs::DirBuilder::new()
                .mode(0o700)
                .create(home.join(area))
                .unwrap();
        }
        let mut setup = None;
        with_people(|clients, people| {
            let c = clients.client(1);
            let files = personal::Personal::enter_files(
                c.authority,
                c.credential,
                c.target,
                c.parties,
                &base,
                &Member,
            )
            .unwrap();
            setup = Some((c.target.gateway, people[1], files));
        });
        let (gateway, owner, files) = setup.unwrap();
        let (store, mut admin, worker) =
            ProjectAdmin::fixture(Backend::SqliteMemory, home.clone(), gateway)
                .await
                .unwrap();
        admin
            .protect_personal(File::open(&base).unwrap())
            .await
            .unwrap();
        let project = admin.bind_personal(files).await.unwrap();
        let shared = "11111111-2222-4333-8444-555555555555";
        let path = "note-0123456789abcdef0123456789abcdef.txt";
        fs::write(home.join("shared").join(path), "outside").unwrap();
        admin
            .bind_root(shared, File::open(home.join("shared")).unwrap())
            .await
            .unwrap();
        for id in [project.as_str(), shared] {
            admin
                .grant(
                    owner,
                    id,
                    vec![(Right::Read, u64::MAX), (Right::Write, u64::MAX)],
                )
                .await
                .unwrap();
        }
        store
            .call(move |mut requests| {
                with_clients(|mut clients| {
                    let mut notes = Personal::new(&clients.client(1), &project);
                    let mut external = Personal::new(&clients.client(1), shared);
                    let mut call = |tab: &mut Personal, who, id: &str, action: Value| {
                        let mut out = None;
                        let body = json!({"project":id,"action":action});
                        let data = serde_json::to_vec(&body).unwrap();
                        tab.dispatch(&mut requests, clients.client(who), &data, |reply| {
                            out = Some(json!(reply))
                        });
                        out.unwrap()
                    };
                    let no = json!({"denied":true});
                    let preview = |path: &str| json!({"preview":{"path":path}});
                    assert_eq!(call(&mut external, 1, shared, preview(path)), no);
                    assert_eq!(call(&mut external, 1, shared, save("text")), no);
                    assert_eq!(call(&mut notes, 1, shared, save("text")), no);
                    assert_eq!(call(&mut notes, 0, &project, save("text")), no);
                    for (format, ext, mime) in [
                        ("text", "txt", "text/plain"),
                        ("markdown", "md", "text/markdown"),
                    ] {
                        let saved = call(&mut notes, 1, &project, save(format));
                        let name = saved["saved"].as_str().unwrap();
                        assert!(name.ends_with(ext));
                        let value = call(&mut notes, 1, &project, preview(name));
                        assert_eq!(
                            value,
                            json!({"attachment":{
                                "filename":format!("attachment.{ext}"),"media_type":mime,
                                "version":1,"size":3,"base64":"YWJj"
                            }})
                        );
                        assert_eq!(call(&mut notes, 0, &project, preview(name)), no);
                    }
                    let mut files = super::super::files::Files::new(
                        &clients.client(1),
                        &project,
                        shared,
                        "Shared",
                        "Owner",
                    );
                    files.dispatch(
                        &mut requests,
                        clients.client(1),
                        br#"{"discover":true}"#,
                        |reply| {
                            let Answer::Shared(Some(view)) = reply else {
                                panic!("expected a shared directory");
                            };
                            assert_eq!(view.paths, [path]);
                        },
                    );
                    let save_own = json!({"project":project,"action":save("text")});
                    let body = serde_json::to_vec(&save_own).unwrap();
                    files.dispatch(&mut requests, clients.client(1), &body, |reply| {
                        assert!(matches!(reply, Answer::Saved(_)))
                    });
                    clients.login_again(1, 9);
                    notes.dispatch(&mut requests, clients.client(1), &body, |reply| {
                        assert_eq!(json!(reply), no)
                    });
                });
                Ok(())
            })
            .await
            .unwrap();
        drop((store, admin));
        worker.join().unwrap();
        assert_eq!(fs::read_dir(home.join("shared")).unwrap().count(), 1);
        fs::remove_dir_all(home).unwrap();
    }
}
