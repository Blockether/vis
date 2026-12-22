use super::*;
use crate::client_proof::authority::{
    Client,
    picker::{Membership, Operator, Scope},
};
use std::{fs::File, sync::Mutex};
use vis_gateway_core::membership::Role;

struct Roles(Mutex<Option<(Role, u64)>>);

impl Membership for &Roles {
    fn current<T>(
        &self,
        _: IdentityId,
        _: IdentityId,
        use_role: impl FnOnce(Role, u64) -> Result<T, Invalid>,
    ) -> Result<T, Invalid> {
        let current = self.0.try_lock().map_err(|_| Invalid)?;
        let (role, epoch) = current.ok_or(Invalid)?;
        use_role(role, epoch)
    }
}

#[test]
fn picker_requires_operator_and_continuous_owner_for_each_device() {
    let (_, dir) = crate::host::runtime::scratch::create("vis-picker-").unwrap();
    std::fs::write(dir.join("host-slot"), empty_seal()).unwrap();
    let gateway = history(Kind::Gateway, 1, 2);
    let human = history(Kind::Human, 3, 4);
    let devices = [5, 7].map(|key| history(Kind::Client, key, key + 1));
    let parties = devices.each_ref().map(|client| Parties {
        gateway: &gateway,
        human: &human,
        client,
    });
    // A runtime home and valid client registry cannot select an identity root.
    assert!(
        crate::client_proof::authority::picker::single_owner(
            ledger(&dir).unwrap(),
            host(&gateway),
            &dir
        )
        .is_err()
    );
    let mut registry = host(&gateway);
    let mut db = ledger(&dir).unwrap();
    let first = enroll(&mut db, &mut registry, &parties[0], 5);
    let second = enroll(&mut db, &mut registry, &parties[1], 7);
    let roles = Roles(Mutex::new(Some((Role::Owner, 1))));
    let mut operator = Operator::new(db, registry, &roles);
    let login =
        [0, 1].map(|i| restart::login(operator.authority(), &parties[i], [5, 7][i], 0, None));
    macro_rules! device {
        ($i:expr) => {
            Client {
                authority: operator.authority(),
                credential: &login[$i],
                target: [first, second][$i],
                parties: &parties[$i],
            }
        };
    }
    assert!(operator.picker().begin(device!(0)).is_err());
    assert!(
        operator
            .approve(
                first,
                Scope::Scoped(File::open(dir.join("host-slot")).unwrap())
            )
            .is_err()
    );
    operator
        .approve(first, Scope::Scoped(File::open(&dir).unwrap()))
        .unwrap();
    let old = operator.picker().begin(device!(0)).unwrap();
    assert!(operator.approve(first, Scope::Full).is_err());
    let mut swapped = device!(0);
    swapped.credential = &login[1];
    assert!(operator.picker().begin(swapped).is_err());
    assert!(operator.picker().begin(device!(1)).is_err());
    assert!(operator.picker().confirm(device!(1), &old).is_err());
    operator.withdraw(first).unwrap();
    assert!(operator.picker().begin(device!(0)).is_err());
    operator.approve(first, Scope::Full).unwrap();
    assert!(operator.picker().confirm(device!(0), &old).is_err());
    let pending = operator.picker().begin(device!(0)).unwrap();
    operator.picker().confirm(device!(0), &pending).unwrap();
    for role in [
        Some(Role::Admin),
        Some(Role::Member),
        Some(Role::Guest),
        None,
    ] {
        *roles.0.lock().unwrap() = role.map(|r| (r, 1));
        assert!(operator.picker().confirm(device!(0), &pending).is_err());
        assert!(operator.approve(second, Scope::Full).is_err());
    }
    *roles.0.lock().unwrap() = Some((Role::Owner, 2));
    assert!(operator.picker().begin(device!(0)).is_err());
    operator.approve(second, Scope::Full).unwrap();
    let pending = operator.picker().begin(device!(1)).unwrap();
    operator.withdraw(first).unwrap();
    operator.approve(first, Scope::Full).unwrap();
    assert!(operator.picker().confirm(device!(0), &pending).is_err());
    let before_restart = operator.picker().begin(device!(0)).unwrap();
    operator.authority().revoke(second).unwrap();
    assert!(operator.picker().confirm(device!(1), &pending).is_err());
    operator.withdraw(second).unwrap();
    assert!(operator.approve(second, Scope::Full).is_err());
    drop(operator);

    // Reopen the anchored ledger with the same gateway and enrollment.
    let mut restored = host(&gateway);
    assert_eq!(approve(&mut restored, &parties[0], 5), first);
    assert_eq!(approve(&mut restored, &parties[1], 7), second);
    operator = Operator::new(ledger(&dir).unwrap(), restored, &roles);
    assert!(operator.picker().begin(device!(0)).is_err());
    operator.approve(first, Scope::Full).unwrap();
    assert!(
        operator
            .picker()
            .confirm(device!(0), &before_restart)
            .is_err()
    );
    let current = operator.picker().begin(device!(0)).unwrap();
    operator.authority().logout(&login[0]).unwrap();
    assert!(operator.picker().confirm(device!(0), &current).is_err());
    let fresh = restart::login(operator.authority(), &parties[0], 5, 0, None);
    let mut next = device!(0);
    next.credential = &fresh;
    assert!(operator.picker().confirm(next, &current).is_err());
    drop(operator);
    std::fs::remove_dir_all(dir).unwrap();
}
