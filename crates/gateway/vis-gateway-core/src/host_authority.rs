//! Private eligibility gate for the host directory picker.

use crate::membership::Role;
use std::collections::BTreeMap;

#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) struct ClientBinding<'a> {
    pub gateway: &'a str,
    pub human: &'a str,
    pub device: &'a str,
}

/// An explicit operator grant to use the picker, not access to any path.
pub(super) struct PickerGrant<'a> {
    pub client: ClientBinding<'a>,
}

/// Pass only a verified human/device binding; legacy tokens and local transport
/// alone give `None`. Use current membership from `gateway` and the live
/// operator grant. Recheck before publishing results or committing changes.
/// Path and protected-root policy still apply after a positive decision.
#[must_use]
pub(super) fn may_use_picker(
    gateway: &str,
    active_members: &BTreeMap<&str, Role>,
    verified_client: Option<ClientBinding<'_>>,
    grant: Option<&PickerGrant<'_>>,
) -> bool {
    let (Some(client), Some(grant)) = (verified_client, grant) else {
        return false;
    };
    client.gateway == gateway
        && [client.gateway, client.human, client.device]
            .into_iter()
            .all(|id| !id.is_empty() && id.trim() == id)
        && active_members.get(client.human) == Some(&Role::Owner)
        && grant.client == client
}

#[cfg(test)]
mod tests {
    use super::*;

    const CLIENT: ClientBinding<'_> = ClientBinding {
        gateway: "gateway-1",
        human: "owner-1",
        device: "device-1",
    };
    const GRANT: PickerGrant<'_> = PickerGrant { client: CLIENT };

    #[test]
    fn requires_both_verified_owner_and_explicit_grant() {
        let members = BTreeMap::from([(CLIENT.human, Role::Owner)]);
        assert!(may_use_picker(
            CLIENT.gateway,
            &members,
            Some(CLIENT),
            Some(&GRANT)
        ));
        assert!(!may_use_picker(
            CLIENT.gateway,
            &members,
            None,
            Some(&GRANT)
        ));
        assert!(!may_use_picker(
            CLIENT.gateway,
            &members,
            Some(CLIENT),
            None
        ));
    }

    #[test]
    fn binds_the_grant_to_the_exact_gateway_human_and_device() {
        let members = BTreeMap::from([(CLIENT.human, Role::Owner), ("owner-2", Role::Owner)]);
        for client in [
            ClientBinding {
                gateway: "gateway-2",
                ..CLIENT
            },
            ClientBinding {
                human: "owner-2",
                ..CLIENT
            },
            ClientBinding {
                device: "device-2",
                ..CLIENT
            },
            ClientBinding {
                device: "Device-1",
                ..CLIENT
            },
        ] {
            assert!(!may_use_picker(
                CLIENT.gateway,
                &members,
                Some(client),
                Some(&GRANT)
            ));
        }
        assert!(!may_use_picker(
            "gateway-2",
            &members,
            Some(CLIENT),
            Some(&GRANT)
        ));
        // The gateway's own Owner still cannot use a grant issued by another gateway.
        let local = ClientBinding {
            gateway: "gateway-2",
            ..CLIENT
        };
        assert!(!may_use_picker(
            local.gateway,
            &members,
            Some(local),
            Some(&GRANT)
        ));
    }

    #[test]
    fn revocation_denies_the_same_still_verified_client() {
        let mut members = BTreeMap::from([(CLIENT.human, Role::Owner)]);
        let mut active_grant = Some(&GRANT);
        assert!(may_use_picker(
            CLIENT.gateway,
            &members,
            Some(CLIENT),
            active_grant
        ));
        // Operator revocation removes the grant without revoking client proof.
        active_grant.take();
        assert!(!may_use_picker(
            CLIENT.gateway,
            &members,
            Some(CLIENT),
            active_grant
        ));
        // An old grant cannot replace live Owner membership.
        for role in [Role::Admin, Role::Member, Role::Guest] {
            members.insert(CLIENT.human, role);
            assert!(!may_use_picker(
                CLIENT.gateway,
                &members,
                Some(CLIENT),
                Some(&GRANT)
            ));
        }
        members.remove(CLIENT.human);
        assert!(!may_use_picker(
            CLIENT.gateway,
            &members,
            Some(CLIENT),
            Some(&GRANT)
        ));
    }

    #[test]
    fn rejects_empty_or_untrimmed_bindings_even_when_rows_match() {
        for invalid in ["", " ", " id", "id "] {
            for client in [
                ClientBinding {
                    gateway: invalid,
                    ..CLIENT
                },
                ClientBinding {
                    human: invalid,
                    ..CLIENT
                },
                ClientBinding {
                    device: invalid,
                    ..CLIENT
                },
            ] {
                let members = BTreeMap::from([(client.human, Role::Owner)]);
                let grant = PickerGrant { client };
                assert!(!may_use_picker(
                    client.gateway,
                    &members,
                    Some(client),
                    Some(&grant)
                ));
            }
        }
    }
}
