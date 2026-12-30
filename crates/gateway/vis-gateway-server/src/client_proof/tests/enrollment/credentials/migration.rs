//! Private composition test. The fixture supplies membership and connects
//! dispatch to policy; it does not exercise a public route or token cutover.
use super::*;
use crate::{
    client_proof::authority::Authority,
    identity_files::bootstrap::{Activation, Installation, Migration, ProtectionPins},
};
use std::{collections::BTreeMap, fs, os::unix::fs::DirBuilderExt};
use vis_gateway_core::membership::{Action, Actor, Role, allows};
use vis_store::{NavigationStore, NewProject};
use vis_store_sqlite::SqliteStore;

#[test]
fn resumed_clients_cannot_swap_tickets_and_policy_keeps_migrated_project_private() {
    let (_, dir) = crate::host::runtime::scratch::create("vis-migration-").unwrap();
    let dir = dir.canonicalize().unwrap();
    let [home, slot, db_dir] = ["home", "owner", "credentials"].map(|name| {
        let path = dir.join(name);
        fs::DirBuilder::new().mode(0o700).create(&path).unwrap();
        path
    });
    let store = SqliteStore::open(home.join("vis.mdb")).unwrap();
    let project = store
        .project_create(&NewProject {
            name: "Private".into(),
            ..Default::default()
        })
        .unwrap();
    drop(store);
    let gateway = history(Kind::Gateway, 1, 2);
    let owner = Parties {
        gateway: &gateway,
        human: &history(Kind::Human, 3, 4),
        client: &history(Kind::Client, 5, 6),
    };
    let member = Parties {
        gateway: &gateway,
        human: &history(Kind::Human, 7, 8),
        client: &history(Kind::Client, 9, 10),
    };
    // As in the host registry fixture, supply trusted pins independently.
    let installation = Installation {
        gateway: gateway.id(),
        owner: Some(owner.human.id()),
        protection: ProtectionPins {
            gateway: [1; 32],
            owner: Some([2; 32]),
        },
    };
    let migration =
        Migration::new(&home, &slot, &[], home.join("vis.mdb").to_str().unwrap()).unwrap();
    let activation = Activation {
        installation,
        migration: migration.stage(installation).unwrap(),
    };
    migration.verify(&activation).unwrap();
    let path = fs::read_dir(&home)
        .unwrap()
        .flatten()
        .find(|f| f.file_name().to_string_lossy().starts_with("ownership-"))
        .unwrap()
        .path();
    let graph: serde_json::Value = serde_json::from_slice(&fs::read(path).unwrap()).unwrap();
    let row = &graph.as_array().unwrap().last().unwrap()["projects"][0];
    assert_eq!(row["id"], project.id);
    let resource_owner = row["owner"]["Installation"].to_string();

    fs::write(db_dir.join("host-slot"), empty_seal()).unwrap();
    let mut db = ledger(&db_dir).unwrap();
    let mut registry = host(&gateway);
    let a = enroll(&mut db, &mut registry, &owner, 5);
    let b = target(&member, Surface::Native);
    assert!(restore_approval(&db, b, &member, &registry).is_err());
    let e = Enrollment::issue(b, [9; 32], &member, &registry).unwrap();
    let human = sign(&e, b.human, 7, Purpose::ClientEnrollment);
    let proof = sign(&e, b.client, 9, Purpose::ClientProof);
    e.finish(b, &member, &mut registry, &human, &proof).unwrap();
    provision(&mut db, registry.rows.last().unwrap()).unwrap();
    let auth = Authority::new(db, registry);
    let first = restart::login(&auth, &owner, 5, 0, None);
    let second = restart::login(&auth, &member, 9, 0, None);
    drop(auth);

    migration.verify(&activation).unwrap();
    let db = ledger(&db_dir).unwrap();
    let mut registry = host(&gateway);
    for (t, p) in [(a, &owner), (b, &member)] {
        let approval = restore_approval(&db, t, p, &registry).unwrap();
        registry.insert(&approval).unwrap();
    }
    let auth = Authority::new(db, registry);
    assert!(auth.resume(b, &member, first.ticket()).is_err());
    assert!(auth.dispatch(&first, b, &member, || Ok(|| Ok(()))).is_err());

    assert!(auth.resume(a, &owner, second.ticket()).is_err());
    let id = |id: IdentityId| serde_json::json!(id.as_bytes()).to_string();
    let audience = id(gateway.id());
    let names = [id(a.human), id(b.human)];
    let members = BTreeMap::from([
        (names[0].as_str(), Role::Owner),
        (names[1].as_str(), Role::Member),
    ]);
    let store = SqliteStore::open(home.join("vis.mdb")).unwrap();
    for (t, p, login, expected) in [(a, &owner, first, true), (b, &member, second, false)] {
        let credential = auth.resume(t, p, login.ticket()).unwrap();
        let mut checked = false;
        let mut fetched = false;
        let result = auth.dispatch(&credential, t, p, || {
            checked = true;
            let actor = Actor::User {
                audience: &audience,
                subject: &id(t.human),
            };
            let read = Action::ReadPrivate {
                gateway: &audience,
                owner: &resource_owner,
            };
            allows(&audience, &members, actor, read)
                .then_some(|| {
                    fetched = true;
                    let saved = store.project_get(&project.id).unwrap().unwrap();
                    assert_eq!(saved.name, "Private");
                    Ok(())
                })
                .ok_or(Invalid)
        });
        assert!(checked);
        assert_eq!(fetched, expected);
        assert_eq!(result.is_ok(), expected);
    }
    drop(store);
    drop(auth);
    fs::remove_dir_all(dir).unwrap();
}
