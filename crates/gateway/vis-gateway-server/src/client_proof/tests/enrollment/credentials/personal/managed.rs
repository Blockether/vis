use super::*;
use crate::identity_files::bootstrap::managed::{Managed, Policy as ManagedPolicy};

impl ManagedPolicy for Limits {
    fn granted(&self, _: IdentityId, _: IdentityId, membership: Membership) -> bool {
        membership.admission == [2; 32]
    }
}

#[test]
fn managed_project_is_bound_to_login_creator_and_admission() {
    let (_, dir) = crate::host::runtime::scratch::create("vis-managed-login-").unwrap();
    let dir = dir.canonicalize().unwrap();
    let base = dir.join("managed");
    private(&base);
    let owner = Limits {
        role: Role::Owner,
        ..LIVE
    };
    let mut created = None;
    council::with_clients(|clients| {
        let alice = || clients.client(0);
        let bob = || clients.client(1);
        for role in [Role::Admin, Role::Member, Role::Guest] {
            assert!(Managed::create(bob(), &base, &Limits { role, ..LIVE }, "Reports").is_err());
        }
        for bad in ["../Reports", "/tmp/reports", "a\\b", "C:Reports", " ", "."] {
            assert!(Managed::create(alice(), &base, &owner, bad).is_err());
        }
        let first = Managed::create_requested(
            alice(),
            &base,
            &owner,
            br#"{"createManaged":{"name":"Reports"}}"#,
        )
        .unwrap();
        let other = Managed::create(alice(), &base, &owner, "Reports").unwrap();
        assert_ne!(first.id, other.id);
        assert!(vis_codec::id::is_uuid(&first.id));
        assert_eq!(first.name, "Reports");
        assert!(!base.join("Reports").exists());
        assert!(Managed::open(bob(), &base, &owner, &first.id).is_err());
        assert!(Managed::open(alice(), &base, &Limits { serial: 3, ..owner }, &first.id).is_err());
        assert!(Managed::open(alice(), &base, &owner, "../Reports").is_err());
        clients.logout(0);
        assert!(Managed::open(alice(), &base, &owner, &first.id).is_err());
        assert!(Managed::create(alice(), &base, &owner, "Denied").is_err());
        created = Some(first.id);
    });
    let id = created.unwrap();
    council::with_clients(|clients| {
        let reopened = Managed::open(clients.client(0), &base, &owner, &id).unwrap();
        assert_eq!(reopened.id, id);
        assert_eq!(reopened.name, "Reports");
        let bob = || clients.client(1);
        let permitted = Limits { serial: 2, ..LIVE };
        let granted = Managed::create(bob(), &base, &permitted, "Work").unwrap();
        assert!(Managed::open(bob(), &base, &permitted, &granted.id).is_ok());
        assert!(
            Managed::create(
                bob(),
                &base,
                &Limits {
                    role: Role::Guest,
                    ..permitted
                },
                "Denied"
            )
            .is_err()
        );
        assert!(
            Managed::open(
                bob(),
                &base,
                &Limits {
                    isolated: false,
                    ..permitted
                },
                &granted.id
            )
            .is_err()
        );
    });
    fs::remove_dir_all(dir).unwrap();
}
