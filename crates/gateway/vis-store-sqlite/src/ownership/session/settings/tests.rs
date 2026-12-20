use super::*;
use crate::ownership::session::provision;
use vis_store::{NewSession, SettingStore};

#[test]
fn private_settings_require_the_whole_owner_chain() {
    let store = SqliteStore::memory().unwrap();
    let bind = |subject: &str| Binding {
        row: provision(&store, subject).unwrap(),
        subject: subject.into(),
    };
    let alice = bind("alice");
    let bob = bind("bob");
    let id = alice
        .create(
            &store,
            &NewSession {
                root: "/fixture".into(),
                ..Default::default()
            },
        )
        .unwrap();
    store.write(|db| {
        for (key,owner) in [("a",&alice),("b",&bob)] {
            db.execute("INSERT INTO project(id,owner_id,name,created_at) VALUES(?1,?2,?1,1)",params![key,owner.row])?;
            db.execute("INSERT INTO session_group(id,project_id,name,color,created_at) VALUES(?1,?1,?1,'blue',1)",[key])?;
        }
        db.execute("UPDATE session_soul SET project_id='a',group_id='a' WHERE id=?1",[&id])?;
        Ok(())
    }).unwrap();
    store
        .write(|db| {
            db.execute(
                "UPDATE project SET root='/shared' WHERE id IN ('a','b')",
                [],
            )?;
            Ok(())
        })
        .unwrap();
    for resource in [
        Resource::Project("a"),
        Resource::PrivateSpace("a"),
        Resource::Session(&id),
    ] {
        assert!(
            alice
                .private_settings(&store, resource, |_| Ok(((), vec![])))
                .is_err()
        );
    }
    store
        .write(|db| {
            db.execute("UPDATE project SET root='/other' WHERE id='b'", [])?;
            Ok(())
        })
        .unwrap();
    let forged = Binding {
        row: alice.row.clone(),
        subject: bob.subject.clone(),
    };
    for resource in [
        Resource::Project("a"),
        Resource::PrivateSpace("a"),
        Resource::Session(&id),
    ] {
        for bad in [&bob, &forged] {
            assert!(
                bad.private_settings::<()>(&store, resource, |_| panic!("foreign resource"))
                    .is_err()
            );
        }
        alice
            .private_settings(&store, resource, |layers| {
                assert_eq!(layers.project.as_deref(), Some("a"));
                if matches!(resource, Resource::Session(_)) {
                    assert_eq!(layers.inherited["bash"], false);
                }
                let delta = if resource.scope().is_some() {
                    vec![("bash".into(), Some(false.into()))]
                } else {
                    vec![]
                };
                Ok(((), delta))
            })
            .unwrap();
    }
    assert_eq!(
        store.scoped_settings(SettingScope::Session, &id).unwrap()["bash"],
        false
    );
    store
        .write(|db| {
            db.execute("UPDATE project SET owner_id=?1 WHERE id='a'", [&bob.row])?;
            Ok(())
        })
        .unwrap();
    for owner in [&alice, &bob] {
        assert!(
            owner
                .private_settings::<()>(&store, Resource::Session(&id), |_| panic!("mixed owners"))
                .is_err()
        );
    }
    assert!(
        alice
            .private_settings::<()>(&store, Resource::PrivateSpace("missing"), |_| panic!(
                "missing"
            ))
            .is_err()
    );
}
