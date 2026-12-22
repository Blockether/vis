//! One authored project, two verified humans. A host grant to use the
//! project root is not ownership of a local project row or its overlay.
use super::*;
use crate::client_proof::session::{
    self, Members, Sessions,
    settings::{Bounds, Features, Overlay, Policy, Request, Resource},
};
use vis_config::{Config, ConfigPaths, Tier};
use vis_store::{NewSession, SessionStore, SettingScope, SettingStore, Settings};
use vis_store_sqlite::SqliteStore;

const YAML: &str =
    "# shared defaults\ntoggles:\n  bash: true\n  audio_transcribe_attachments: false\n";

#[test]
fn shared_project_preferences_across_gateway_restart() {
    phases(&["settings-create", "settings-resume"]);
}

struct Project {
    gateway: IdentityId,
    members: [(IdentityId, String, String); 2],
    defaults: Features,
    revoked: std::cell::Cell<Option<IdentityId>>,
}
impl Members for Project {
    fn owner(&self, gateway: IdentityId, human: IdentityId) -> Result<String, Invalid> {
        if self.gateway != gateway {
            return Err(Invalid);
        }
        self.members
            .iter()
            .find(|m| m.0 == human)
            .map(|m| m.1.clone())
            .ok_or(Invalid)
    }
}
impl Policy for Project {
    fn bounds(
        &self,
        actor: Target,
        resource: Resource<'_>,
        project: Option<&str>,
        space: Option<&str>,
        _: bool,
    ) -> Result<Bounds, Invalid> {
        self.owner(actor.gateway, actor.human)?;
        if self.revoked.get() == Some(actor.human) {
            return Err(Invalid);
        }
        // Both have the same project grant. The storage boundary, not
        // this grant, must reject the other member's private session.
        if project.is_some()
            || space.is_some()
            || !self
                .members
                .iter()
                .any(|m| resource == Resource::Session(&m.2))
        {
            return Err(Invalid);
        }
        let allow = Features {
            bash: true,
            audio_transcribe_attachments: true,
        };
        Ok(Bounds {
            host: allow,
            grant: allow,
            isolated: true,
            inherited: self.defaults,
        })
    }
    fn pin(&self, _: Target, _: &str) -> Result<Box<dyn Overlay + '_>, Invalid> {
        Err(Invalid)
    }
}

fn load(dir: &Path, root: &Path) -> Option<Config> {
    tokio::runtime::Handle::current()
        .block_on(Config::read(
            std::rc::Rc::new(crate::config::NativeConfigFiles::default()),
            ConfigPaths {
                home: dir.join("config-home").to_str().unwrap().into(),
                root: Some(root.to_str().unwrap().into()),
            },
            Default::default(),
        ))
        .ok()
}

fn defaults(dir: &Path, root: &Path) -> Option<Features> {
    let config = load(dir, root)?;
    let toggles = &config.layer(Tier::ProjectYaml)["toggles"];
    Some(Features {
        bash: toggles["bash"].as_bool()?,
        audio_transcribe_attachments: toggles["audio_transcribe_attachments"].as_bool()?,
    })
}

pub(super) fn check(dir: &Path, create: bool, tickets: &mut [Ticket; 2]) {
    let root = dir.join("workspace");
    let yaml = root.join("vis.yml");
    let gateway = history(Kind::Gateway, 1, 2);
    if create {
        fs::create_dir(&root).unwrap();
        fs::write(&yaml, YAML).unwrap();
        crate::identity_files::bootstrap::CredentialAnchor::provision(
            &dir.join("anchor"),
            gateway.id(),
        )
        .unwrap();
    }
    let mut db = worker_ledger(dir, gateway.id());
    let mut registry = host(&gateway);
    let humans = [history(Kind::Human, 3, 4), history(Kind::Human, 7, 8)];
    let devices = [history(Kind::Client, 5, 6), history(Kind::Client, 9, 10)];
    let parties = [0, 1].map(|i| Parties {
        gateway: &gateway,
        human: &humans[i],
        client: &devices[i],
    });
    let targets = [0, 1].map(|i| target(&parties[i], Surface::Native));
    let seeds = [5, 9];
    for i in 0..2 {
        let p = &parties[i];
        let t = targets[i];
        if create {
            let key = seeds[i];
            let e = Enrollment::issue(t, [key; 32], p, &registry).unwrap();
            let human = sign(&e, t.human, key - 2, Purpose::ClientEnrollment);
            let proof = sign(&e, t.client, key, Purpose::ClientProof);
            e.finish(t, p, &mut registry, &human, &proof).unwrap();
            provision(&mut db, registry.rows.last().unwrap()).unwrap();
        } else {
            let row = restore_approval(&db, t, p, &registry).unwrap();
            registry.insert(&row).unwrap();
        }
    }
    let auth = Authority::new(db, registry);
    let store = SqliteStore::open(dir.join("private-sessions")).unwrap();
    let credentials = [0, 1].map(|i| {
        if create {
            let c = login(&auth, &parties[i], seeds[i], 0, None);
            tickets[i].copy_from_slice(c.ticket());
            c
        } else {
            assert!(
                auth.resume(targets[i], &parties[i], &tickets[1 - i])
                    .is_err()
            );
            auth.resume(targets[i], &parties[i], &tickets[i]).unwrap()
        }
    });
    let pins = dir.join("fixture-pins");
    let mut project = Project {
        gateway: gateway.id(),
        defaults: defaults(dir, &root).unwrap(),
        revoked: std::cell::Cell::new(None),
        members: if create {
            targets.map(|t| {
                (
                    t.human,
                    session::provision(&store, t.gateway, t.human).unwrap(),
                    String::new(),
                )
            })
        } else {
            let saved: [(String, String); 2] =
                serde_json::from_slice(&fs::read(&pins).unwrap()).unwrap();
            [0, 1].map(|i| (targets[i].human, saved[i].0.clone(), saved[i].1.clone()))
        },
    };
    let accounts = ["fixture-a", "fixture-b"];
    if create {
        for i in 0..2 {
            let sid = Sessions {
                authority: &auth,
                store: &store,
                members: &project,
            }
            .create(
                &credentials[i],
                targets[i],
                &parties[i],
                &NewSession {
                    root: root.to_str().unwrap().into(),
                    ..Default::default()
                },
            )
            .unwrap();
            store
                .session_set_model_pref(&sid, Some("fixture"), Some("model"), Some(accounts[i]))
                .unwrap();
            store
                .set_scoped_setting(
                    SettingScope::Session,
                    &sid,
                    "credential",
                    Some(&format!("marker-{i}").into()),
                )
                .unwrap();
            project.members[i].2 = sid;
        }
        fs::write(
            pins,
            serde_json::to_vec(&project.members.each_ref().map(|m| (&m.1, &m.2))).unwrap(),
        )
        .unwrap();
    }
    let sessions = Sessions {
        authority: &auth,
        store: &store,
        members: &project,
    };
    let call = |i: usize, j: usize, request: Request<'_>| {
        sessions.settings(
            &credentials[i],
            targets[i],
            &parties[i],
            &project,
            Resource::Session(&project.members[j].2),
            request,
        )
    };
    let empty = Settings::new();
    let off = vec![("bash".into(), Some(false.into()))];
    let reset = vec![("bash".into(), None)];
    if create {
        assert!(!call(0, 0, Request::Edit(&off)).unwrap().bash);
    }
    for i in 0..2 {
        let id = &project.members[i].2;
        let resume = |j: usize| sessions.resume(&credentials[j], targets[j], &parties[j], id);
        assert!(resume(1 - i).is_err());
        let visible = resume(i).unwrap();
        assert!(visible.model_pref.is_none());
        assert!(visible.model.is_none() && visible.provider.is_none());
        assert!(
            !serde_json::to_string(&visible)
                .unwrap()
                .contains(accounts[i])
        );
        for request in [
            Request::Effective(&empty),
            Request::Edit(&off),
            Request::Edit(&reset),
        ] {
            assert!(call(1 - i, i, request).is_err());
        }
        for key in ["account", "credential"] {
            for change in [Some("other".into()), None] {
                assert!(call(1 - i, i, Request::Edit(&vec![(key.into(), change)])).is_err());
            }
        }
        assert_eq!(
            store
                .session_get(id)
                .unwrap()
                .unwrap()
                .model_pref
                .unwrap()
                .account
                .as_deref(),
            Some(accounts[i])
        );
        assert_eq!(
            store.scoped_settings(SettingScope::Session, id).unwrap()["credential"],
            format!("marker-{i}")
        );
        assert_eq!(
            call(i, i, Request::Effective(&empty)).unwrap(),
            Features {
                bash: i == 1,
                audio_transcribe_attachments: false
            }
        );
    }
    if !create {
        assert!(call(0, 0, Request::Edit(&reset)).unwrap().bash);
    }
    // Same live objects and same preference snapshot, before and after restart.
    let saved = || {
        store
            .scoped_settings(SettingScope::Session, &project.members[1].2)
            .unwrap()
    };
    let before = saved();
    let allowed = call(1, 1, Request::Effective(&empty)).unwrap();
    assert!(allowed.bash);
    project.revoked.set(Some(targets[1].human));
    let denied = || {
        for request in [
            Request::Effective(&empty),
            Request::Edit(&off),
            Request::Edit(&reset),
        ] {
            assert!(call(1, 1, request).is_err());
        }
        assert_eq!(saved(), before);
        assert!(call(0, 0, Request::Effective(&empty)).is_ok());
    };
    denied();
    // An editor has changed the file since the last valid snapshot. A stale
    // write must not overwrite the edit, even when it fails to parse.
    let snapshot = load(dir, &root).unwrap();
    let invalid = "toggles: [unterminated";
    fs::write(&yaml, invalid).unwrap();
    assert!(defaults(dir, &root).is_none());
    denied();
    let result =
        tokio::runtime::Handle::current().block_on(snapshot.update(Tier::Overlay, |raw| {
            raw["toggles"] = serde_json::json!({"bash":true});
        }));
    assert!(matches!(result, Err(vis_config::ConfigError::Conflict)));
    assert_eq!(fs::read_to_string(&yaml).unwrap(), invalid);
    assert!(!root.join(".vis/config.yml").exists());
    fs::write(&yaml, YAML).unwrap();
    assert_eq!(defaults(dir, &root), Some(project.defaults));
    denied();
    if !create {
        auth.revoke(targets[1]).unwrap();
        project.revoked.set(None);
        denied();
        assert!(auth.resume(targets[1], &parties[1], &tickets[1]).is_err());
    }
    assert_eq!(fs::read(&yaml).unwrap(), YAML.as_bytes());
    assert_eq!(fs::read_dir(root).unwrap().count(), 1);
}
