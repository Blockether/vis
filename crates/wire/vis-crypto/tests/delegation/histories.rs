//! Model for the future federation, not dead code. The event history is a model;
//! the grants are signed and verified by the current `vis-crypto`.
//! Keep it until the federation code has its own tests for these rules.
//!
//! One pinned device, one epoch-zero grant and a read-only child. Enumerate
//! all nonempty prefixes up to six events, including retries. Enrollment
//! installs the root once. Rotation retires it; revocation is permanent.
//! Restart loses cached decisions but not durable facts or monotonic time.
//! These transitions are a model, not storage or a rotation protocol.
use super::{Grant, Kind, READ, Right, WRITE, grant, party};

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum Event {
    Enroll,
    Delegate,
    Write,
    OtherResource,
    Rotate,
    Expire,
    Revoke,
    Restart,
    Read,
}
use Event::{Delegate, Enroll, Expire, OtherResource, Read, Restart, Revoke, Rotate, Write};
const EVENTS: [Event; 9] = [
    Enroll,
    Delegate,
    Write,
    OtherResource,
    Rotate,
    Expire,
    Revoke,
    Restart,
    Read,
];

// Fixed signed inputs make the link decisions a pure function of scope and
// time. Evaluate them once, not once per prefix. Never cache live authority.
struct Links {
    root: bool,
    read: bool,
    write: bool,
    other: bool,
    before: bool,
    at_expiry: bool,
}

fn links() -> Links {
    let (a, issuer) = party(1, Kind::Human);
    let (b, device) = party(5, Kind::Device);
    let (g, _) = party(9, Kind::Gateway);
    let (c, _) = party(13, Kind::Client);
    let root = grant(&a, &b, &g);
    let wire = root.issue(&issuer, 10, None).unwrap();
    let parent = root.verify(&wire, 20, None).unwrap();
    let child = Grant {
        nonce: [2; 32],
        issued_at: 20,
        expires_at: 40,
        depth: 0,
        rights: &[Right {
            delegable: false,
            ..READ
        }],
        ..grant(&b, &c, &g)
    };
    let proof = child.issue(&device, 20, Some(&parent)).unwrap();
    let permitted = |now| child.verify(&proof, now, Some(&parent)).is_ok();
    let can_issue = |right| {
        Grant {
            rights: &[right],
            ..child
        }
        .issue(&device, 20, Some(&parent))
        .is_ok()
    };
    Links {
        root: root.verify(&wire, 39, None).is_ok(),
        read: permitted(20),
        write: can_issue(WRITE),
        other: can_issue(Right {
            resource: [9; 32],
            delegable: false,
            ..READ
        }),
        before: permitted(39),
        at_expiry: permitted(40),
    }
}

// Independent specification over the event log, not the transition state.
fn expected(prefix: &[Event], action: Event) -> bool {
    if prefix.contains(&Rotate) || prefix.contains(&Revoke) {
        return false;
    }
    let Some(start) = prefix.iter().position(|&e| e == Enroll) else {
        return action == Enroll;
    };
    if prefix.contains(&Expire) {
        return false;
    }
    match action {
        Delegate => true,
        Read => prefix.iter().skip(start).any(|&e| e == Delegate),
        _ => false,
    }
}

#[derive(Clone, Copy, Default)]
struct State {
    enrolled: bool,
    delegated: bool,
    retired: bool,
    revoked: bool,
    expired: bool,
    cached_read: Option<bool>,
}
#[derive(Clone, Copy, PartialEq)]
enum Fault {
    None,
    Expand,
    OldKey,
    Inclusive,
    LoseRevocation,
    StaleCache,
}

impl State {
    fn step(&mut self, e: Event, links: &Links, fault: Fault) -> bool {
        let live = (!self.retired || fault == Fault::OldKey) && !self.revoked;
        let valid = if self.expired && fault != Fault::Inclusive {
            links.at_expiry
        } else {
            links.before
        };
        match e {
            Enroll if live && !self.enrolled && links.root => {
                self.enrolled = true;
                self.cached_read = None;
                return true;
            }
            Delegate | Write | OtherResource if live && valid && self.enrolled => {
                let allowed = match e {
                    Write => links.write || fault == Fault::Expand,
                    OtherResource => links.other,
                    _ => links.read,
                };
                if allowed {
                    self.delegated = true;
                    self.cached_read = None;
                }
                return allowed;
            }
            Read => {
                let allowed = live && valid && self.delegated;
                return *self.cached_read.get_or_insert(allowed);
            }
            Rotate => self.retired = true,
            Expire => self.expired = true,
            Revoke => self.revoked = true,
            Restart if fault == Fault::LoseRevocation => self.revoked = false,
            _ => {}
        }
        if e != Revoke || fault != Fault::StaleCache {
            self.cached_read = None;
        }
        false
    }
}

fn explore(
    state: State,
    prefix: &mut Vec<Event>,
    links: &Links,
    fault: Fault,
    limit: usize,
) -> Result<usize, Vec<Event>> {
    let mut count = 0;
    for event in EVENTS {
        let mut next = state;
        prefix.push(event);
        let (action, prior) = prefix.split_last().unwrap();
        if next.step(event, links, fault) != expected(prior, *action) {
            return Err(prefix.clone());
        }
        count += 1;
        if prefix.len() < limit {
            count += explore(next, prefix, links, fault, limit)?;
        }
        prefix.pop();
    }
    Ok(count)
}

#[test]
fn signed_links_match_log_oracle() {
    assert_eq!(
        explore(State::default(), &mut vec![], &links(), Fault::None, 6),
        Ok(597_870)
    );
}

#[test]
fn shortest_counterexamples() {
    let links = links();
    for (fault, trace) in [
        (Fault::Expand, &[Enroll, Write][..]),
        (Fault::OldKey, &[Rotate, Enroll]),
        (Fault::Inclusive, &[Enroll, Expire, Delegate]),
        (Fault::LoseRevocation, &[Revoke, Restart, Enroll]),
        (Fault::StaleCache, &[Enroll, Delegate, Read, Revoke, Read]),
    ] {
        let shortest = (1..=6)
            .find_map(|limit| explore(State::default(), &mut vec![], &links, fault, limit).err());
        assert_eq!(shortest.as_deref(), Some(trace));
    }
}
