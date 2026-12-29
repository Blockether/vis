//! Explicit Send consent for one operator assignment. Nothing here activates routing.
use super::super::{Chat, Running, SharedSpaceId};
use crate::client_proof::{
    credentials::Login,
    portal::{hex, steering::json},
    session::steering::{
        Admissions, Client, Desk, GRANT_LIMIT, IdentityId, Invalid, Live, Origin, Revocation,
        Right, invitations::continuous_ms, operator::Assignment,
    },
};
use crate::store::project_admin::note_share::desk::chat_steering::{Access, audience_id};
use std::{
    collections::{BTreeMap, VecDeque},
    sync::{Arc, Weak},
};
use vis_contract::space_agent::{
    SpaceAgentAccess, SpaceAgentChange, SpaceAgentChanged, SpaceAgentPermission,
    SpaceAgentPermissionKind as Kind, SpaceAgentRoom,
};
use vis_store_sqlite::steering::{Grant, SessionEpoch, SpaceBinding, State};

const MAX_TICKETS: usize = 1024;
const TTL_MS: u64 = 15 * 60 * 1000;
type Party = (SharedSpaceId, [u8; 32]);

#[derive(Default)]
pub(super) struct Permissions {
    tickets: VecDeque<Ticket>,
    // Native invitations do not bind the reviewed chat audience. Keep these
    // offers process-local so the native inbox cannot accept them on its own.
    pending: BTreeMap<Party, Pending>,
    pending_revision: Option<u64>,
}

#[derive(Clone)]
struct Room {
    generation: Weak<()>,
    session: SessionEpoch,
    audience: [u8; 32],
    binding: Option<SpaceBinding>,
}
impl Room {
    fn capture<R: Admissions>(
        live: &Live<'_, '_, R>,
        state: &State,
        access: &Access,
        generation: Weak<()>,
    ) -> Result<Self, Invalid> {
        // A retired audience cannot use the binding. Keep its exact version
        // for review so the owner can still issue fresh consent and detach.
        let binding = state.attachments.get(access.space().as_str()).copied();
        Ok(Self {
            generation,
            session: live.gate.capture(&live.pin),
            audience: audience_id(access.audience()),
            binding,
        })
    }

    fn current<R: Admissions>(&self, live: &Live<'_, '_, R>, now: &Self) -> bool {
        self.generation.ptr_eq(&now.generation)
            && live.gate.current(&live.pin, &self.session)
            && self.audience == now.audience
            && self.binding == now.binding
    }
}

#[derive(PartialEq, Eq)]
struct Row {
    kind: Kind,
    terms: Grant,
}

struct Pending {
    issued: u64,
    room: Room,
    terms: Grant,
}
struct Ticket {
    token: String,
    issued: u64,
    login: Login,
    alias: String,
    space: SharedSpaceId,
    revision: u64,
    room: Room,
    row: Row,
}
impl Ticket {
    fn current<R: Admissions>(
        &self,
        live: &Live<'_, '_, R>,
        room: &Room,
        revision: u64,
        now: u64,
    ) -> bool {
        self.revision == revision && self.room.current(live, room) && fresh(self.issued, now)
    }
}

#[derive(Clone, Copy)]
enum Change {
    Invite,
    Cancel,
    Revoke,
    Accept,
    Decline,
}
impl Change {
    fn parse(action: &str) -> Result<Self, Invalid> {
        match action {
            "invite" => Ok(Self::Invite),
            "cancel" => Ok(Self::Cancel),
            "revoke" => Ok(Self::Revoke),
            "accept" => Ok(Self::Accept),
            "decline" => Ok(Self::Decline),
            _ => Err(Invalid),
        }
    }

    fn kind(self) -> Kind {
        match self {
            Self::Invite => Kind::Propose,
            Self::Cancel => Kind::Pending,
            Self::Revoke => Kind::Granted,
            Self::Accept | Self::Decline => Kind::Invited,
        }
    }
}

// The generated wire structs do not deny unknown fields. Mirror their only
// field for strict input, and reject Serde's positional struct representation.
#[derive(serde::Deserialize)]
#[serde(remote = "SpaceAgentRoom", deny_unknown_fields)]
struct RoomFields {
    space: String,
}
#[derive(serde::Deserialize)]
#[serde(remote = "SpaceAgentChange", deny_unknown_fields)]
struct ChangeFields {
    ticket: String,
}
fn object(body: &[u8]) -> Result<serde_json::Deserializer<serde_json::de::SliceRead<'_>>, Invalid> {
    if body.len() > 256 || body.iter().find(|c| !c.is_ascii_whitespace()) != Some(&b'{') {
        return Err(Invalid);
    }
    Ok(serde_json::Deserializer::from_slice(body))
}
fn read_room(body: &[u8]) -> Result<SharedSpaceId, Invalid> {
    let mut input = object(body)?;
    let request = RoomFields::deserialize(&mut input).map_err(|_| Invalid)?;
    input.end().map_err(|_| Invalid)?;
    SharedSpaceId::parse(&request.space).ok_or(Invalid)
}
fn read_ticket(body: &[u8]) -> Result<String, Invalid> {
    let mut input = object(body)?;
    let request = ChangeFields::deserialize(&mut input).map_err(|_| Invalid)?;
    input.end().map_err(|_| Invalid)?;
    let token = request.ticket;
    if token.len() != 64
        || !token
            .bytes()
            .all(|b| b.is_ascii_digit() || matches!(b, b'a'..=b'f'))
    {
        return Err(Invalid);
    }
    Ok(token)
}

fn fresh(issued: u64, now: u64) -> bool {
    now.checked_sub(issued).is_some_and(|age| age < TTL_MS)
}

fn person<R>(
    assignment: &Assignment,
    live: &Live<'_, '_, R>,
    access: &Access,
    actor: IdentityId,
    human: &[u8; 32],
) -> Option<IdentityId> {
    let owner = live.owner.human;
    if !access.people().contains(&owner)
        || (actor != owner && actor.as_bytes() != human)
        || !assignment
            .send
            .iter()
            .any(|sender| &sender.space == access.space() && &sender.human == human)
    {
        return None;
    }
    access
        .people()
        .iter()
        .copied()
        .find(|id| *id != owner && id.as_bytes() == human)
}

fn row<R: Admissions>(
    live: &Live<'_, '_, R>,
    state: &State,
    access: &Access,
    person: IdentityId,
    owner: bool,
    pending: Option<&Pending>,
) -> Result<Option<Row>, Invalid> {
    let terms = Grant {
        admissions: Some(live.admissions(person)?),
        person: *person.as_bytes(),
        space: Some(access.space().as_str().to_owned()),
        rights: vec![Right::Send],
        epoch: live
            .current(person, &Origin::Space(access.space().clone()))?
            .epoch,
        revision: 0,
    };
    Ok(review(state, terms, owner, pending.map(|p| &p.terms)))
}

fn review(state: &State, terms: Grant, owner: bool, pending: Option<&Grant>) -> Option<Row> {
    let same_terms = |g: &Grant| {
        Grant {
            revision: 0,
            ..g.clone()
        } == terms
    };
    if let Some(grant) = state.grants.iter().find(|g| same_terms(g)) {
        // A live grant supersedes a pending review; never advertise it to the member here.
        return owner.then(|| Row {
            kind: Kind::Granted,
            terms: grant.clone(),
        });
    }
    if let Some(offer) = pending.filter(|g| same_terms(g)) {
        return Some(Row {
            kind: if owner { Kind::Pending } else { Kind::Invited },
            terms: offer.clone(),
        });
    }
    owner.then_some(Row {
        kind: Kind::Propose,
        terms,
    })
}

impl Permissions {
    pub(super) fn contains(&self, ticket: &str) -> bool {
        self.tickets.iter().any(|review| review.token == ticket)
    }

    fn sweep(&mut self, now: u64, generation: &Weak<()>) {
        self.tickets
            .retain(|t| fresh(t.issued, now) && t.room.generation.ptr_eq(generation));
        self.pending
            .retain(|_, p| fresh(p.issued, now) && p.room.generation.ptr_eq(generation));
    }

    fn align_pending(&mut self, revision: u64) {
        if self.pending_revision != Some(revision) {
            // Legacy permission changes (including detach and revoke) do not
            // know about this inbox. Never renew a review across their writes.
            self.pending.clear();
            self.pending_revision = Some(revision);
        }
    }

    fn visible_pending<R: Admissions>(
        &self,
        key: &Party,
        live: &Live<'_, '_, R>,
        room: &Room,
        revision: u64,
        now: u64,
    ) -> Option<&Pending> {
        self.pending.get(key).filter(|p| {
            self.pending_revision == Some(revision)
                && fresh(p.issued, now)
                && p.room.current(live, room)
        })
    }

    pub(super) fn access<R: Admissions>(
        &mut self,
        body: &[u8],
        active: &mut Running<'_, R>,
        chat: &mut Chat,
        client: &Client<'_, R>,
        assignment: &Assignment,
    ) -> Result<SpaceAgentAccess, Invalid> {
        let space = read_room(body)?;
        if active.desk.access.id != assignment.session {
            return Err(Invalid);
        }
        let (access, _) = chat.select_for_session(client, &space, None)?.into_parts();
        let generation = Arc::downgrade(&active.generation);
        self.sweep(continuous_ms()?, &generation);
        let (response, tickets, revision) = active.desk.pinned(
            client,
            || None,
            |live, state, _, _| {
                let guard = live.pin_chat(&access, Some(client.credential))?;
                let room = Room::capture(live, state, &access, generation)?;
                let review = self.collect(live, state, &access, &room, client, assignment)?;
                Ok((guard, review, state.revision))
            },
            |(_guard, (response, tickets), revision), _, current| {
                current()
                    .then_some((response, tickets, revision))
                    .ok_or(Invalid)
            },
        )?;
        self.align_pending(revision);
        for ticket in tickets {
            if self.tickets.len() == MAX_TICKETS {
                self.tickets.pop_front();
            }
            self.tickets.push_back(ticket);
        }
        Ok(response)
    }

    fn collect<R: Admissions>(
        &self,
        live: &Live<'_, '_, R>,
        state: &State,
        access: &Access,
        room: &Room,
        client: &Client<'_, R>,
        assignment: &Assignment,
    ) -> Result<(SpaceAgentAccess, Vec<Ticket>), Invalid> {
        let space = access.space();
        let now = continuous_ms()?;
        let actor = client.target.human;
        let owner = actor == live.owner.human;
        let mut rows = Vec::new();
        let mut tickets = Vec::new();
        for sender in assignment.send.iter().filter(|s| &s.space == space) {
            let Some(person) = person(assignment, live, access, actor, &sender.human) else {
                continue;
            };
            let key = (space.clone(), sender.human);
            let pending = self.visible_pending(&key, live, room, state.revision, now);
            let Ok(Some(row)) = row(live, state, access, person, owner, pending) else {
                continue;
            };
            let mut nonce = [0; 32];
            getrandom::fill(&mut nonce).map_err(|_| Invalid)?;
            let token = hex(&nonce);
            let counterpart = if owner { person } else { live.owner.human };
            rows.push(SpaceAgentPermission {
                ticket: token.clone(),
                alias: assignment.alias.clone(),
                human: hex(counterpart.as_bytes()),
                kind: row.kind,
            });
            tickets.push(Ticket {
                token,
                issued: now,
                login: client.credential.login(),
                alias: assignment.alias.clone(),
                space: key.0,
                revision: state.revision,
                room: room.clone(),
                row,
            });
        }
        Ok((
            SpaceAgentAccess {
                audience: hex(&room.audience),
                rows,
            },
            tickets,
        ))
    }

    fn take_ticket<R>(
        &mut self,
        change: Change,
        token: &str,
        alias: &str,
        client: &Client<'_, R>,
    ) -> Result<Ticket, Invalid> {
        let pos = self
            .tickets
            .iter()
            .position(|t| {
                t.token == token
                    && t.alias == alias
                    && t.row.kind == change.kind()
                    && t.login.matches(client.credential)
            })
            .ok_or(Invalid)?;
        self.tickets.remove(pos).ok_or(Invalid)
    }

    pub(super) fn dispatch<R: Admissions>(
        &mut self,
        action: &str,
        body: &[u8],
        active: &mut Running<'_, R>,
        chat: &mut Chat,
        client: &Client<'_, R>,
        assignment: &Assignment,
    ) -> Result<hyper::Response<Vec<u8>>, Invalid> {
        if action == "access" {
            return json(&self.access(body, active, chat, client, assignment)?);
        }
        let change = Change::parse(action)?;
        let token = read_ticket(body)?;
        let generation = Arc::downgrade(&active.generation);
        let now = continuous_ms()?;
        self.sweep(now, &generation);
        if active.desk.access.id != assignment.session {
            return Err(Invalid);
        }
        let ticket = self.take_ticket(change, &token, &assignment.alias, client)?;
        let (access, _) = chat
            .select_for_session(client, &ticket.space, None)?
            .into_parts();
        let key = (ticket.space.clone(), ticket.row.terms.person);
        let reviewed_revision = ticket.revision;
        let (replacement, revision) = active.desk.pinned(
            client,
            || None,
            |live, state, actor, _| {
                let guard = live.pin_chat(&access, Some(client.credential))?;
                let room = Room::capture(live, state, &access, generation)?;
                let now = continuous_ms()?;
                if !ticket.current(live, &room, state.revision, now) {
                    return Err(Invalid);
                }
                let person = person(assignment, live, &access, actor, &key.1).ok_or(Invalid)?;
                let owner = actor == live.owner.human;
                let pending = self.visible_pending(&key, live, &room, state.revision, now);
                if row(live, state, &access, person, owner, pending)?.as_ref() != Some(&ticket.row)
                {
                    return Err(Invalid);
                }
                let origin = Origin::Space(key.0.clone());
                let replacement = apply::<R>(state, &origin, person, change, ticket.row.terms)?;
                Ok((
                    guard,
                    replacement.map(|terms| Pending {
                        issued: now,
                        room,
                        terms,
                    }),
                    state.revision,
                ))
            },
            |(_guard, replacement, revision), _, current| {
                current().then_some((replacement, revision)).ok_or(Invalid)
            },
        )?;
        self.align_pending(reviewed_revision);
        self.pending_revision = Some(revision);
        if let Some(pending) = replacement {
            self.pending.insert(key, pending);
        } else {
            self.pending.remove(&key);
        }
        json(&SpaceAgentChanged { accepted: true })
    }
}

fn apply<R: Admissions>(
    state: &mut State,
    origin: &Origin,
    person: IdentityId,
    change: Change,
    mut terms: Grant,
) -> Result<Option<Grant>, Invalid> {
    state.revision = state.revision.checked_add(1).ok_or(Invalid)?;
    match change {
        Change::Invite => {
            terms.revision = state.revision;
            return Ok(Some(terms));
        }
        Change::Accept | Change::Revoke => {
            Desk::<R>::remove(state, person, Revocation::Origin(origin));
            if matches!(change, Change::Accept) {
                if state.grants.len() >= GRANT_LIMIT {
                    return Err(Invalid);
                }
                terms.revision = state.revision;
                state.grants.push(terms);
            }
        }
        Change::Cancel | Change::Decline => {}
    }
    Ok(None)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::client_proof::roster::Roster;
    use std::num::NonZeroU64;
    use vis_store_sqlite::steering::SeatPins;

    const SPACE: &str = "space:00000000000000000000000000000001";

    fn send(person: IdentityId) -> Grant {
        Grant {
            person: *person.as_bytes(),
            admissions: Some(SeatPins {
                participant: [1; 32],
                bindings: [2; 32],
            }),
            space: Some(SPACE.to_owned()),
            rights: vec![Right::Send],
            epoch: NonZeroU64::MIN,
            revision: 0,
        }
    }

    #[test]
    fn first_send_requires_acceptance_and_only_owner_sees_granted() {
        let person = IdentityId::from_genesis(b"{}").unwrap();
        let origin = Origin::Space(SharedSpaceId::parse(SPACE).unwrap());
        let mut state = State::default();
        let terms = send(person);
        assert_eq!(
            review(&state, terms.clone(), true, None).unwrap().kind,
            Kind::Propose
        );
        assert!(review(&state, terms.clone(), false, None).is_none());
        let offer = apply::<Roster>(&mut state, &origin, person, Change::Invite, terms.clone())
            .unwrap()
            .unwrap();
        assert!(state.grants.is_empty() && state.invitations.is_empty());
        assert_eq!(
            review(&state, terms.clone(), true, Some(&offer))
                .unwrap()
                .kind,
            Kind::Pending
        );
        assert_eq!(
            review(&state, terms.clone(), false, Some(&offer))
                .unwrap()
                .kind,
            Kind::Invited
        );
        apply::<Roster>(&mut state, &origin, person, Change::Accept, offer).unwrap();
        assert_eq!(state.grants.len(), 1);
        assert_eq!(state.grants[0].rights, [Right::Send]);
        assert_eq!(state.grants[0].revision, 2);
        assert!(review(&state, terms.clone(), false, None).is_none());
        let grant = review(&state, terms, true, None).unwrap();
        assert_eq!(grant.kind, Kind::Granted);
        apply::<Roster>(&mut state, &origin, person, Change::Revoke, grant.terms).unwrap();
        assert!(state.grants.is_empty());
    }

    #[test]
    fn offer_for_an_old_admission_or_policy_epoch_is_not_visible_or_granted() {
        let person = IdentityId::from_genesis(b"{}").unwrap();
        let terms = send(person);
        let state = State::default();
        let mut old = terms.clone();
        old.epoch = NonZeroU64::new(2).unwrap();
        assert!(review(&state, terms.clone(), false, Some(&old)).is_none());
        old.epoch = terms.epoch;
        old.admissions = None;
        assert!(review(&state, terms.clone(), false, Some(&old)).is_none());
        assert_eq!(
            review(&state, terms, true, Some(&old)).unwrap().kind,
            Kind::Propose
        );
    }

    #[test]
    fn cancellation_and_decline_leave_no_send_grant() {
        let person = IdentityId::from_genesis(b"{}").unwrap();
        let origin = Origin::Space(SharedSpaceId::parse(SPACE).unwrap());
        for change in [Change::Cancel, Change::Decline] {
            let mut state = State::default();
            let offer = apply::<Roster>(&mut state, &origin, person, Change::Invite, send(person))
                .unwrap()
                .unwrap();
            assert!(
                apply::<Roster>(&mut state, &origin, person, change, offer)
                    .unwrap()
                    .is_none()
            );
            assert!(state.grants.is_empty() && state.invitations.is_empty());
            assert_eq!(state.revision, 2);
        }
        assert_eq!(Change::Cancel.kind(), Kind::Pending);
        assert_eq!(Change::Decline.kind(), Kind::Invited);
    }

    #[test]
    fn strict_inputs_and_exclusive_deadline() {
        assert!(read_room(format!(r#"{{"space":"{SPACE}"}}"#).as_bytes()).is_ok());
        assert!(
            read_room(format!(r#"{{"space":"{SPACE}","human":"ignored"}}"#).as_bytes()).is_err()
        );
        assert!(read_room(format!(r#"["{SPACE}"]"#).as_bytes()).is_err());
        let ticket = "a".repeat(64);
        assert_eq!(
            read_ticket(format!(r#"{{"ticket":"{ticket}"}}"#).as_bytes()).unwrap(),
            ticket
        );
        assert!(
            read_ticket(format!(r#"{{"ticket":"{ticket}","ticket":"{ticket}"}}"#).as_bytes())
                .is_err()
        );
        assert!(read_ticket(format!(r#"{{"ticket":"{}"}}"#, "A".repeat(64)).as_bytes()).is_err());
        assert!(fresh(7, 7 + TTL_MS - 1));
        assert!(!fresh(7, 7 + TTL_MS));
        assert!(!fresh(7, 6));
    }
}
