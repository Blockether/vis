//! Private eligibility and path policy for the host directory picker.

use crate::membership::Role;
use std::collections::BTreeMap;

#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) struct ClientBinding<'a> {
    pub gateway: &'a str,
    pub human: &'a str,
    pub device: &'a str,
}

/// A live operator grant bound to one verified device.
pub(super) struct PickerGrant<'a> {
    pub client: ClientBinding<'a>,
    pub scope: HostScope<'a>,
}

#[derive(Debug)]
pub enum HostScope<'a> {
    Scoped(&'a [IdentityChain<'a>]),
    Full,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum PathAction {
    Browse,
    /// Candidate root only. Descendants require separate no-follow, same-mount
    /// lookups. This never approves a recursive export or a mount below it.
    Attach,
}

/// The host resolver must assign equal IDs to aliases of the same directory.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct DirectoryId {
    pub filesystem: u64,
    pub object: u128,
}

/// A complete host-resolved chain of directory IDs, from root to target.
/// Never derive this from client claims or lexical path components.
pub type IdentityChain<'a> = &'a [DirectoryId];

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

/// The host must resolve complete ancestry for the target and all policy roots,
/// accounting for aliases. Deny if that cannot be represented by these chains.
/// Pass `None` for an unresolved target, grant or protected policy; never omit
/// unresolved roots from a list.
///
/// Scoped requests must stay under a resolved scope root. Browse may open
/// parents of protected roots for navigation, but check each entry before
/// exposing its name or metadata. Attach cannot include a protected root.
/// Recheck against live grants and the directories actually used.
#[must_use]
pub(super) fn may_use_path(
    gateway: &str,
    active_members: &BTreeMap<&str, Role>,
    verified_client: Option<ClientBinding<'_>>,
    grant: Option<&PickerGrant<'_>>,
    action: PathAction,
    target: Option<IdentityChain<'_>>,
    protected_roots: Option<&[IdentityChain<'_>]>,
) -> bool {
    let (Some(grant), Some(target), Some(protected_roots)) = (grant, target, protected_roots)
    else {
        return false;
    };
    may_use_picker(gateway, active_members, verified_client, Some(grant))
        && grant.scope.permits(action, target, protected_roots)
}

impl HostScope<'_> {
    /// Path policy only. The caller must independently verify the live operator
    /// grant and supply complete, host-resolved chains, never client claims.
    #[must_use]
    pub fn permits(
        &self,
        action: PathAction,
        target: IdentityChain<'_>,
        protected_roots: &[IdentityChain<'_>],
    ) -> bool {
        if !valid_chain(target)
            || !protected_roots.iter().all(|root| valid_chain(root))
            || protected_roots.iter().any(|root| {
                contains(root, target) || (action == PathAction::Attach && contains(target, root))
            })
        {
            return false;
        }
        match self {
            HostScope::Full => true,
            HostScope::Scoped(roots) => {
                roots.iter().all(|root| valid_chain(root))
                    && roots.iter().any(|root| target.starts_with(root))
            }
        }
    }
}

fn valid_chain(chain: IdentityChain<'_>) -> bool {
    !chain.is_empty()
        && !chain
            .iter()
            .enumerate()
            .any(|(i, id)| chain[..i].contains(id))
}

/// Chain endpoints match by object identity, not by the spelling of ancestors.
fn contains(root: IdentityChain<'_>, target: IdentityChain<'_>) -> bool {
    root.last().is_some_and(|id| target.contains(id))
}

#[cfg(test)]
mod tests {
    use super::*;

    const CLIENT: ClientBinding<'_> = ClientBinding {
        gateway: "gateway-1",
        human: "owner-1",
        device: "device-1",
    };
    const GRANT: PickerGrant<'_> = PickerGrant {
        client: CLIENT,
        scope: HostScope::Full,
    };

    fn id(object: u128) -> DirectoryId {
        DirectoryId {
            filesystem: 1,
            object,
        }
    }

    #[test]
    fn scoped_browse_and_attach_require_the_resolved_scope_prefix() {
        let root = [id(1)];
        let scope = [id(1), id(2)];
        let child = [id(1), id(2), id(3)];
        let sibling = [id(1), id(4)];
        let other_volume = [
            id(1),
            DirectoryId {
                filesystem: 2,
                object: 2,
            },
        ];
        let grant = PickerGrant {
            scope: HostScope::Scoped(&[&scope]),
            ..GRANT
        };
        let members = BTreeMap::from([(CLIENT.human, Role::Owner)]);
        let allowed = |action, chain: IdentityChain<'_>| {
            may_use_path(
                CLIENT.gateway,
                &members,
                Some(CLIENT),
                Some(&grant),
                action,
                Some(chain),
                Some(&[]),
            )
        };
        let alias = [id(9), id(2), id(3)];
        for (case, chain, expected) in [
            ("ancestor", &root[..], false),
            ("scope", &scope[..], true),
            ("descendant", &child[..], true),
            ("sibling", &sibling[..], false),
            ("other volume", &other_volume[..], false),
            ("alias outside scope", &alias[..], false),
        ] {
            assert_eq!(
                allowed(PathAction::Browse, chain),
                expected,
                "browse: {case}"
            );
            assert_eq!(
                allowed(PathAction::Attach, chain),
                expected,
                "attach: {case}"
            );
        }
    }

    #[test]
    fn full_grant_can_browse_toward_but_not_attach_over_protected_roots() {
        let parent = [id(1), id(2)];
        let protected = [id(1), id(2), id(3)];
        let child = [id(1), id(2), id(3), id(4)];
        let alias = [id(9), id(3), id(4)];
        let sibling = [id(1), id(2), id(5)];
        let members = BTreeMap::from([(CLIENT.human, Role::Owner)]);
        let allowed = |action, chain: IdentityChain<'_>| {
            may_use_path(
                CLIENT.gateway,
                &members,
                Some(CLIENT),
                Some(&GRANT),
                action,
                Some(chain),
                Some(&[&protected]),
            )
        };
        let parent_alias = [id(9), id(2)];
        for chain in [&parent[..], &parent_alias[..]] {
            assert!(allowed(PathAction::Browse, chain));
            assert!(!allowed(PathAction::Attach, chain));
        }
        for chain in [&protected[..], &child[..], &alias[..]] {
            assert!(!allowed(PathAction::Browse, chain));
            assert!(!allowed(PathAction::Attach, chain));
        }
        assert!(allowed(PathAction::Browse, &sibling));
        assert!(allowed(PathAction::Attach, &sibling));
    }

    #[test]
    fn path_decisions_deny_incomplete_inputs_and_revoked_device_grants() {
        let root = [id(1)];
        let cycle = [id(1), id(1)];
        let members = BTreeMap::from([(CLIENT.human, Role::Owner)]);
        for action in [PathAction::Browse, PathAction::Attach] {
            let allowed = |grant, chain, protected| {
                may_use_path(
                    CLIENT.gateway,
                    &members,
                    Some(CLIENT),
                    grant,
                    action,
                    chain,
                    protected,
                )
            };
            assert!(allowed(Some(&GRANT), Some(&root[..]), Some(&[])));
            assert!(!allowed(None, Some(&root[..]), Some(&[])));
            assert!(!allowed(Some(&GRANT), None, Some(&[])));
            assert!(!allowed(Some(&GRANT), Some(&root[..]), None));
            assert!(!allowed(Some(&GRANT), Some(&[]), Some(&[])));
            assert!(!allowed(Some(&GRANT), Some(&cycle[..]), Some(&[])));
            assert!(!allowed(Some(&GRANT), Some(&root[..]), Some(&[&[]])));
            let invalid = PickerGrant {
                scope: HostScope::Scoped(&[&root, &[]]),
                ..GRANT
            };
            assert!(!may_use_path(
                CLIENT.gateway,
                &members,
                Some(CLIENT),
                Some(&invalid),
                action,
                Some(&root),
                Some(&[])
            ));
        }
    }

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
                let grant = PickerGrant { client, ..GRANT };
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
