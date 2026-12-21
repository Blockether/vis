mod isolation;
use super::*;
use crate::client_proof::{
    enrollment::Target,
    session::settings::{Bounds, Features, Overlay, Policy, Request, Resource},
};
use std::cell::{Cell, RefCell};
use vis_store::{NavigationStore, NewProject, Settings};
use vis_store_sqlite::ownership::session::settings::Delta;

const ALL: Features = Features {
    bash: true,
    audio_transcribe_attachments: true,
};
const AUDIO: &str = "audio_transcribe_attachments";
#[derive(Default)]
struct Host {
    overlay: RefCell<Settings>,
    deny: Cell<&'static str>,
}
impl Policy for Host {
    fn bounds(
        &self,
        _: Target,
        _: Resource<'_>,
        project: Option<&str>,
        _: Option<&str>,
        editing: bool,
    ) -> Result<Bounds, Invalid> {
        assert!(project.is_some());
        let deny = self.deny.get();
        if deny == "read" || (editing && deny == "edit") {
            return Err(Invalid);
        }
        Ok(Bounds {
            host: Features {
                bash: deny != "host",
                ..ALL
            },
            grant: Features {
                bash: deny != "grant",
                ..ALL
            },
            isolated: deny != "isolation",
            inherited: ALL,
        })
    }
    fn pin(&self, _: Target, _: &str) -> Result<Box<dyn Overlay + '_>, Invalid> {
        if self.deny.get() == "alias" {
            return Err(Invalid);
        }
        Ok(Box::new(self))
    }
}
impl Overlay for &Host {
    fn toggles(&self) -> Result<Settings, Invalid> {
        Ok(self.overlay.borrow().clone())
    }
    fn update(&mut self, changes: &Delta) -> Result<(), Invalid> {
        if self.deny.get() == "stale" {
            return Err(Invalid);
        }
        let mut overlay = self.overlay.borrow().clone();
        for (key, value) in changes {
            if let Some(value) = value {
                overlay.insert(key.clone(), value.clone());
            } else {
                overlay.remove(key);
            }
            if self.deny.get() == "interrupted" {
                return Err(Invalid);
            }
        }
        self.overlay.replace(overlay);
        Ok(())
    }
}

#[test]
fn private_settings_never_grant_access() {
    council::with_clients(|clients| {
        let store = SqliteStore::memory().unwrap();
        let alice = clients.client(0);
        let gateway = alice.target.gateway;
        let rows = [0, 1].map(|i| {
            let human = clients.client(i).target.human;
            (human, session::provision(&store, gateway, human).unwrap())
        });
        let pins = Pins(gateway, rows.to_vec());
        let project = store
            .project_create(&NewProject {
                owner_id: Some(rows[0].1.clone()),
                name: "project".into(),
                ..Default::default()
            })
            .unwrap()
            .id;
        let space = store.group_create(&project, "space", None).unwrap().id;
        let sid = Sessions {
            authority: alice.authority,
            store: &store,
            members: &pins,
        }
        .create(
            alice.credential,
            alice.target,
            alice.parties,
            &NewSession {
                root: "/fixture".into(),
                ..Default::default()
            },
        )
        .unwrap();
        store.session_set_project(&sid, Some(&project)).unwrap();
        store.session_set_group(&sid, Some(&space)).unwrap();
        let host = Host::default();
        let call = |i, resource, request: Request<'_>, members: &Pins| {
            let c = clients.client(i);
            Sessions {
                authority: c.authority,
                store: &store,
                members,
            }
            .settings(c.credential, c.target, c.parties, &host, resource, request)
        };
        let off = vec![("bash".into(), Some(false.into()))];
        let on = vec![("bash".into(), Some(true.into()))];
        let reset = vec![("bash".into(), None)];
        let both = vec![(AUDIO.into(), Some(false.into())), ("bash".into(), None)];
        let empty = Settings::new();
        let api = Settings::from([("bash".into(), true.into())]);
        let session = Resource::Session(&sid);
        for resource in [
            Resource::Project(&project),
            Resource::PrivateSpace(&space),
            session,
        ] {
            let run = |request: Request<'_>| call(0, resource, request, &pins);
            for request in [
                Request::Effective(&empty),
                Request::Edit(&off),
                Request::Edit(&reset),
                Request::Edit(&both),
            ] {
                assert!(call(1, resource, request, &pins).is_err());
            }
            assert!(call(0, resource, Request::Edit(&off), &Pins(gateway, vec![])).is_err());
            assert_eq!(run(Request::Effective(&empty)).unwrap(), ALL);
            assert!(!run(Request::Edit(&off)).unwrap().bash);
            assert!(
                !call(0, session, Request::Effective(&empty), &pins)
                    .unwrap()
                    .bash
            );
            assert!(call(0, session, Request::Effective(&api), &pins).is_err());
            if resource != session {
                assert!(call(0, session, Request::Edit(&on), &pins).is_err());
            }
            for deny in ["host", "grant", "isolation", "edit", "read", "alias"] {
                host.deny.set(deny);
                for delta in [&on, &reset, &both] {
                    assert!(run(Request::Edit(delta)).is_err());
                }
                assert!(run(Request::Effective(&api)).is_err());
            }
            host.deny.set("");
            assert_eq!(
                run(Request::Effective(&empty)).unwrap(),
                Features { bash: false, ..ALL }
            );
            assert_eq!(run(Request::Edit(&reset)).unwrap(), ALL);
            assert_eq!(run(Request::Edit(&on)).unwrap(), ALL);
            for deny in ["host", "grant", "isolation"] {
                host.deny.set(deny);
                assert!(!run(Request::Effective(&empty)).unwrap().bash);
                assert!(run(Request::Effective(&api)).is_err());
            }
            if matches!(resource, Resource::Project(_)) {
                let before = host.overlay.borrow().clone();
                host.deny.set("interrupted");
                assert!(run(Request::Edit(&both)).is_err());
                assert_eq!(*host.overlay.borrow(), before);
                host.deny.set("stale");
                assert!(run(Request::Edit(&off)).is_err());
            }
            host.deny.set("read");
            assert!(run(Request::Effective(&empty)).is_err());
            host.deny.set("");
            let transient = Settings::from([("bash".into(), false.into())]);
            assert!(!run(Request::Effective(&transient)).unwrap().bash);
            assert!(run(Request::Edit(&vec![("bash".into(), Some("true".into()))])).is_err());
            assert!(run(Request::Edit(&vec![off[0].clone(), on[0].clone()])).is_err());
            for key in [
                "federation",
                "jail_enabled",
                "config:jail:enabled",
                "jail_network",
                "filesystem_roots",
                "introspection",
                "tools_allow",
                "automations",
                "extensions",
                "mcp",
                "credential",
                "provider_fallback",
                "shared_space",
            ] {
                let batch = vec![
                    (AUDIO.into(), Some(false.into())),
                    (key.into(), Some(true.into())),
                ];
                assert!(run(Request::Edit(&batch)).is_err());
                assert!(run(Request::Edit(&vec![(key.into(), None)])).is_err());
                assert!(
                    run(Request::Effective(&Settings::from([(
                        key.into(),
                        true.into()
                    )])))
                    .is_err()
                );
            }
            assert_eq!(run(Request::Effective(&empty)).unwrap(), ALL);
            assert!(
                !run(Request::Edit(&both))
                    .unwrap()
                    .audio_transcribe_attachments
            );
            assert_eq!(
                run(Request::Edit(&vec![(AUDIO.into(), None)])).unwrap(),
                ALL
            );
        }
    });
}
