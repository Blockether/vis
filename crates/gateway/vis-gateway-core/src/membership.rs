//! Gateway membership policy only. No admission, bootstrap or credential issuance.
//! Use canonical identities from a verified request and current trusted rows from
//! one gateway. Recheck in the transaction that commits a change. A positive
//! decision does not replace credential scopes, resource grants or local policy.
use std::collections::BTreeMap;

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Role {
    Owner,
    Admin,
    Member,
    Guest,
}

/// The same person can operate a machine and have a separate user credential.
/// Neither local transport nor a legacy gateway token identifies a user.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Actor<'a> {
    User { audience: &'a str, subject: &'a str },
    MachineOperator,
    Unidentified,
}

/// Targets are canonical subjects within this gateway, not client or session IDs.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Action<'a> {
    /// Both fields come from the private resource, never the caller.
    ReadPrivate {
        gateway: &'a str,
        owner: &'a str,
    },
    Invite {
        subject: &'a str,
        role: Role,
    },
    ChangeRole {
        subject: &'a str,
        role: Role,
    },
    Remove {
        subject: &'a str,
    },
}

fn valid(id: &str) -> bool {
    !id.is_empty() && id.trim() == id
}

/// Only active members appear in `members`. Absence, including removal, denies.
/// Ownership transfer is not a membership operation. Only the owner can manage
/// admins. Admins may manage members and guests, never themselves or their peers.
#[must_use]
pub fn allows(
    gateway: &str,
    members: &BTreeMap<&str, Role>,
    actor: Actor<'_>,
    action: Action<'_>,
) -> bool {
    let Actor::User { audience, subject } = actor else {
        return false;
    };
    if !valid(gateway) || audience != gateway || !valid(subject) {
        return false;
    }
    let Some(&role) = members.get(subject) else {
        return false;
    };
    let manages = |other| match role {
        Role::Owner => matches!(other, Role::Admin | Role::Member | Role::Guest),
        Role::Admin => matches!(other, Role::Member | Role::Guest),
        Role::Member | Role::Guest => false,
    };
    let distinct = |target: &str| valid(target) && target != subject;
    match action {
        Action::ReadPrivate {
            gateway: home,
            owner,
        } => home == gateway && owner == subject,
        Action::Invite {
            subject: target,
            role,
        } => distinct(target) && !members.contains_key(target) && manages(role),
        Action::ChangeRole {
            subject: target,
            role,
        } => {
            distinct(target)
                && manages(role)
                && members
                    .get(target)
                    .is_some_and(|&old| old != role && manages(old))
        }
        Action::Remove { subject: target } => {
            distinct(target) && members.get(target).is_some_and(|&old| manages(old))
        }
    }
}

#[cfg(test)]
mod tests;
