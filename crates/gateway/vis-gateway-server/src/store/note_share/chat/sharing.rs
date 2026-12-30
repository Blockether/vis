//! Space sharing uses ordinary sessions and the caller's live room and project fences.
#[path = "sharing/catalog.rs"]
pub(crate) mod catalog;
use super::{Channel, Desk, Stamp, digest, hex, project_work};
use crate::client_proof::session;
use std::{collections::BTreeMap, sync::Arc};
use vis_contract::space_sharing::{
    SpacePermission, SpacePermissionState, SpaceShare, SpaceShareAction, SpaceSharing,
};
use vis_crypto::{IdentityId, jws::Invalid};
use vis_store::{SessionListFilter, SessionPageFacts, SessionProject, SessionStore};
use vis_store_sqlite::{
    SqliteStore,
    handoff::{SpaceLease, SpacePin},
    ownership::session::{Binding, MAIN_OWNER},
    spaces::sharing::{Change, Consent, Grant, GrantState, Right, Scope, Sharing},
};

type Checked<T> = Result<T, Invalid>;

#[derive(Default)]
pub(super) struct Links {
    store: Sharing,
    boot: Option<Stamp>,
    locals: BTreeMap<String, LocalRoom>,
}

#[derive(Clone)]
struct LocalRoom {
    lease: Arc<SpaceLease>,
    stamp: Stamp,
}

struct RoomAccess {
    boot: Stamp,
    local: Option<LocalRoom>,
}

impl RoomAccess {
    fn pin(&self) -> Checked<Option<SpacePin<'_>>> {
        self.local
            .as_ref()
            .map(|local| local.lease.pin())
            .transpose()
            .map_err(|_| Invalid)
    }

    fn incarnation(&self) -> Stamp {
        self.local.as_ref().map_or(self.boot, |local| local.stamp)
    }
}

fn fresh_stamp() -> Checked<Stamp> {
    let mut stamp = [0; 32];
    getrandom::fill(&mut stamp).map_err(|_| Invalid)?;
    Ok(stamp)
}

impl Links {
    fn access(&mut self, store: &SqliteStore, local: Option<&str>) -> Checked<RoomAccess> {
        let boot = if let Some(boot) = self.boot {
            boot
        } else {
            *self.boot.insert(fresh_stamp()?)
        };
        let Some(id) = local else {
            return Ok(RoomAccess { boot, local: None });
        };
        if let Some(room) = self.locals.get(id).filter(|room| !room.lease.retired()) {
            return Ok(RoomAccess {
                boot,
                local: Some(room.clone()),
            });
        }
        let room = LocalRoom {
            lease: Arc::new(SpaceLease::capture(store, id).map_err(|_| Invalid)?),
            stamp: fresh_stamp()?,
        };
        self.locals.insert(id.to_owned(), room.clone());
        Ok(RoomAccess {
            boot,
            local: Some(room),
        })
    }
}

/// The private session ID never leaves the host. The token can appear in Space chat.
#[derive(Clone)]
pub(crate) struct Address {
    pub session: String,
    pub token: String,
    pub epoch: u64,
    membership: u64,
    direct_history: DirectHistoryScope,
    owner: Stamp,
    actor: Stamp,
    consent: Consent,
    can_interrupt: bool,
    gate: vis_store_sqlite::handoff::SessionEpoch,
}

struct Room<'a> {
    channel: &'a Channel,
    actor: Stamp,
    audience: Vec<Stamp>,
    review: Stamp,
    boot: Stamp,
    incarnation: Stamp,
    membership: u64,
    _pin: Option<SpacePin<'a>>,
}

impl<'a> Room<'a> {
    fn new(
        channel: &'a Channel,
        me: IdentityId,
        access: &'a RoomAccess,
        main: &SqliteStore,
        spaces: &vis_store_sqlite::spaces::Spaces,
    ) -> Checked<Self> {
        let actor = channel.author(me)?;
        let pin = access.pin()?;
        if !channel.live(main) {
            return Err(Invalid);
        }
        let review = digest(&[&channel.audience.concat()]);
        let mut audience = channel.audience.clone();
        audience.sort_unstable();
        Ok(Self {
            channel,
            actor,
            audience,
            review,
            boot: access.boot,
            incarnation: access.incarnation(),
            membership: spaces
                .chat_membership_epoch(&channel.space)
                .map_err(|_| Invalid)?,
            _pin: pin,
        })
    }

    fn direct_history_scope(&self) -> DirectHistoryScope {
        direct_history_scope(
            self.channel.space.as_str(),
            &self.actor,
            &self.audience,
            &self.incarnation,
            self.membership,
        )
    }

    fn token(&self, sid: &str) -> String {
        hex(&digest(&[
            b"space-session",
            &self.boot,
            self.channel.space.as_str().as_bytes(),
            sid.as_bytes(),
        ]))
    }

    fn human(&self, author: Stamp) -> Option<IdentityId> {
        self.channel
            .audience
            .iter()
            .position(|stamp| *stamp == author)
            .and_then(|i| self.channel.people.get(i).copied())
    }

    fn recipient(&self, input: &str) -> Checked<Stamp> {
        let recipient = self
            .channel
            .people
            .iter()
            .find(|id| hex(id.as_bytes()) == input)
            .ok_or(Invalid)?;
        let stamp = self.channel.author(*recipient)?;
        (stamp != self.actor).then_some(stamp).ok_or(Invalid)
    }
}

struct Eligible {
    owner: IdentityId,
    stamp: Stamp,
    assignment: Stamp,
    epoch: u64,
    title: String,
}

impl Eligible {
    fn scope<'a>(&self, room: &'a Room<'_>, session: &'a str) -> Scope<'a> {
        Scope {
            space: &room.channel.space,
            session,
            owner: self.stamp,
            assignment: self.assignment,
            boot: room.boot,
            audience: &room.audience,
        }
    }

    fn review<'a>(&'a self, room: &Room<'_>, token: &'a str) -> Review<'a> {
        Review {
            token,
            assignment: self.assignment,
            actor: room.actor,
            audience: room.review,
            title: &self.title,
        }
    }
}

#[derive(Clone, Copy)]
struct Review<'a> {
    token: &'a str,
    assignment: Stamp,
    actor: Stamp,
    audience: Stamp,
    title: &'a str,
}

impl Review<'_> {
    fn revision(self, stored: Option<Stamp>, version: u64) -> String {
        // A no-link review must not survive an attach + detach round trip.
        let detached = version.to_le_bytes();
        let revision = stored
            .as_ref()
            .map_or(detached.as_slice(), |stamp| stamp.as_slice());
        hex(&digest(&[
            b"space-session-review",
            self.token.as_bytes(),
            &self.assignment,
            &self.actor,
            &self.audience,
            self.title.as_bytes(),
            revision,
        ]))
    }
}

fn ordinary(page: &SessionPageFacts) -> bool {
    page.agent.is_none() && page.session.external_id.is_none()
}

#[cfg(test)]
#[path = "sharing/rights_tests.rs"]
mod rights_tests;

use vis_contract::space_sharing::SpaceRight;

fn requested_right(right: Option<SpaceRight>) -> Right {
    match right.unwrap_or(SpaceRight::Send) {
        SpaceRight::Send => Right::Send,
        SpaceRight::Direct => Right::Direct,
        SpaceRight::Read => Right::Read,
        SpaceRight::Interrupt => Right::Interrupt,
        SpaceRight::Approve => Right::Approve,
    }
}

fn permission_right(right: Right) -> Option<SpaceRight> {
    match right {
        Right::Send => None,
        Right::Direct => Some(SpaceRight::Direct),
        Right::Read => Some(SpaceRight::Read),
        Right::Interrupt => Some(SpaceRight::Interrupt),
        Right::Approve => Some(SpaceRight::Approve),
    }
}

fn can_send(actor: Stamp, grant: &Grant) -> bool {
    grant.right == Right::Send && grant.recipient == actor && grant.state == GrantState::Granted
}

fn grant_change(
    action: SpaceShareAction,
    recipient: Stamp,
    right: Right,
    grants: &[Grant],
) -> Checked<Change> {
    use SpaceShareAction::{Accept, Cancel, Decline, Invite, Leave, Revoke};
    if action == Invite {
        return Ok(Change::Invite { recipient, right });
    }
    let state = match action {
        Accept | Decline | Cancel => GrantState::Pending,
        Revoke | Leave => GrantState::Granted,
        _ => return Err(Invalid),
    };
    let id = grants
        .iter()
        .find(|g| g.right == right && g.recipient == recipient && g.state == state)
        .ok_or(Invalid)?
        .id;
    Ok(match action {
        Accept => Change::Accept { invite: id },
        Decline => Change::Decline { invite: id },
        Cancel => Change::Cancel { invite: id },
        Revoke => Change::Revoke { grant: id },
        Leave => Change::Leave { grant: id },
        _ => return Err(Invalid),
    })
}

impl Desk {
    fn sharing_owner(&self, human: IdentityId, row: &str) -> Checked<bool> {
        if human == self.owner.id() || row == MAIN_OWNER {
            return Ok(human == self.owner.id() && row == MAIN_OWNER);
        }
        Binding {
            row: row.to_owned(),
            subject: session::label(self.host.id(), human),
        }
        .bound(&self.main)
        .map_err(|_| Invalid)
    }

    fn sharing_choices(&self, row: &str) -> Checked<Vec<String>> {
        let filter = SessionListFilter {
            owner_id: Some(row.to_owned()),
            archived: Some(false),
            ..Default::default()
        };
        Ok(self
            .main
            .session_pages(&filter)
            .map_err(|_| Invalid)?
            .into_iter()
            .filter(ordinary)
            .map(|page| page.session.id)
            .collect())
    }

    fn sharing_eligible(
        &self,
        room: &Room<'_>,
        sid: &str,
        owner: IdentityId,
        row: Option<&str>,
    ) -> Checked<Option<Eligible>> {
        let epoch = project_work::generation(sid);
        if !project_work::accepts(sid, epoch) {
            return Ok(None);
        }
        let Some(facts) = self.main.session_scope(sid).map_err(|_| Invalid)? else {
            return Ok(None);
        };
        let assigned = facts.owner_id.as_deref().unwrap_or(MAIN_OWNER);
        let member = assigned != MAIN_OWNER;
        if row.is_some_and(|pinned| pinned != assigned)
            || facts.is_archived
            || facts.project.is_closed(member)
            || (facts.project_id.is_some() && facts.project != SessionProject::Own)
            || !self.sharing_owner(owner, assigned)?
        {
            return Ok(None);
        }
        let (Some(root_id), Some(root)) = (facts.root_id, facts.root.filter(|r| !r.is_empty()))
        else {
            return Ok(None);
        };
        let mark = self.main.steering_assignment(sid).map_err(|_| Invalid)?;
        let assignment = digest(&[
            b"space-session-assignment",
            &room.incarnation,
            &room.membership.to_le_bytes(),
            assigned.as_bytes(),
            facts.project_id.as_deref().unwrap_or_default().as_bytes(),
            root_id.as_bytes(),
            root.as_bytes(),
            &mark.to_le_bytes(),
            &epoch.to_le_bytes(),
        ]);
        Ok(Some(Eligible {
            owner,
            stamp: room.channel.author(owner)?,
            assignment,
            epoch,
            title: facts
                .title
                .filter(|title| !title.trim().is_empty())
                .unwrap_or_else(|| "Untitled session".into()),
        }))
    }

    fn sharing_linked(
        &mut self,
        room: &Room<'_>,
        sid: &str,
        owner: Stamp,
    ) -> Checked<Option<Eligible>> {
        // The row was pinned on attach. A matching name is insufficient: the
        // current row, placement, assignment and roster must also match Scope.
        let current = if let Some(person) = room.human(owner)
            && self
                .main
                .session_page(sid)
                .map_err(|_| Invalid)?
                .as_ref()
                .is_some_and(ordinary)
        {
            self.sharing_eligible(room, sid, person, None)?
        } else {
            None
        };
        if current.is_none() {
            self.chat.sharing.store.retire(&room.channel.space, sid);
        }
        Ok(current)
    }

    fn sharing_find(&self, room: &Room<'_>, token: &str) -> Checked<(String, Stamp)> {
        self.chat
            .sharing
            .store
            .linked(&self.spaces, &room.channel.space)
            .into_iter()
            .find(|(sid, _)| room.token(sid) == token)
            .ok_or(Invalid)
    }

    fn sharing_view(
        &mut self,
        room: &Room<'_>,
        sid: &str,
        eligible: Eligible,
    ) -> Checked<Option<SpaceSharing>> {
        let scope = eligible.scope(room, sid);
        let store = &mut self.chat.sharing.store;
        let stored = store.revision(&self.spaces, scope).map_err(|_| Invalid)?;
        let attached = stored.is_some();
        let mine = room.actor == scope.owner;
        let grants = if attached {
            store
                .grants(&self.spaces, scope, room.actor)
                .map_err(|_| Invalid)?
        } else {
            Vec::new()
        };
        let mut permissions = Vec::new();
        let mut send = mine && attached;
        for grant in grants {
            if !mine && grant.recipient != room.actor {
                continue;
            }
            let human = room.human(grant.recipient).ok_or(Invalid)?;
            let state = match grant.state {
                GrantState::Pending => SpacePermissionState::Invited,
                GrantState::Granted => SpacePermissionState::Granted,
            };
            send |= can_send(room.actor, &grant);
            permissions.push(SpacePermission {
                human: hex(human.as_bytes()),
                state,
                right: permission_right(grant.right),
            });
        }
        if !mine && permissions.is_empty() {
            return Ok(None);
        }
        let token = room.token(sid);
        Ok(Some(SpaceSharing {
            revision: eligible
                .review(room, &token)
                .revision(stored, *self.chat.version.lock()),
            session: token,
            title: eligible.title,
            owner: hex(eligible.owner.as_bytes()),
            mine,
            send,
            attached,
            permissions,
        }))
    }

    // The caller holds the verified roster and project handover fences. Do not
    // enter either authority or hand_over from any of these methods.
    pub(super) fn change_session(
        &mut self,
        room: &Channel,
        me: IdentityId,
        row: &str,
        change: SpaceShare,
    ) -> Checked<()> {
        use SpaceShareAction::{Accept, Attach, Cancel, Decline, Detach, Invite, Leave, Revoke};
        let action = change.action;
        if change.space != room.space.as_str()
            || (matches!(action, Attach | Detach) && change.right.is_some())
            || !self.sharing_owner(me, row)?
        {
            return Err(Invalid);
        }
        let access = self
            .chat
            .sharing
            .access(&self.main, room.local.as_deref())?;
        let room = Room::new(room, me, &access, &self.main, &self.spaces)?;
        if change.audience != hex(&room.review) {
            return Err(Invalid);
        }
        let recipient = match (action, change.human.as_deref()) {
            (Invite | Cancel | Revoke, Some(human)) => room.recipient(human)?,
            (Accept | Attach | Decline | Detach | Leave, None) => room.actor,
            _ => return Err(Invalid),
        };
        let (sid, eligible) = if action == Attach {
            let sid = self
                .sharing_choices(row)?
                .into_iter()
                .find(|id| room.token(id) == change.session)
                .ok_or(Invalid)?;
            let eligible = self
                .sharing_eligible(&room, &sid, me, Some(row))?
                .ok_or(Invalid)?;
            (sid, eligible)
        } else {
            let (sid, owner) = self.sharing_find(&room, &change.session)?;
            let eligible = self.sharing_linked(&room, &sid, owner)?.ok_or(Invalid)?;
            if owner == room.actor && self.sharing_eligible(&room, &sid, me, Some(row))?.is_none() {
                return Err(Invalid);
            }
            (sid, eligible)
        };
        if (eligible.stamp == room.actor)
            != matches!(action, Attach | Detach | Invite | Cancel | Revoke)
        {
            return Err(Invalid);
        }
        let scope = eligible.scope(&room, &sid);
        let store = &mut self.chat.sharing.store;
        let revision = store.revision(&self.spaces, scope).map_err(|_| Invalid)?;
        if revision.is_some() == (action == Attach)
            || eligible
                .review(&room, &change.session)
                .revision(revision, *self.chat.version.lock())
                != change.revision
        {
            return Err(Invalid);
        }
        if action == Attach {
            store
                .link(&mut self.spaces, scope, room.actor)
                .map_err(|_| Invalid)?;
        } else {
            let operation = if action == Detach {
                Change::Detach
            } else {
                let grants = store
                    .grants(&self.spaces, scope, room.actor)
                    .map_err(|_| Invalid)?;
                grant_change(action, recipient, requested_right(change.right), &grants)?
            };
            store
                .change(&mut self.spaces, scope, room.actor, operation)
                .map_err(|_| Invalid)?;
        }
        self.chat.invalidate();
        Ok(())
    }

    pub(super) fn shared_access(
        &mut self,
        room: &Channel,
        me: IdentityId,
        session: &str,
        revision: &str,
        right: Right,
    ) -> Checked<Address> {
        let access = self
            .chat
            .sharing
            .access(&self.main, room.local.as_deref())?;
        let room = Room::new(room, me, &access, &self.main, &self.spaces)?;
        let (sid, owner) = self.sharing_find(&room, session)?;
        let gate =
            vis_store_sqlite::handoff::SessionGate::open(&self.main, &sid).map_err(|_| Invalid)?;
        let main = self.main.share();
        let pin = gate.pin(&main).map_err(|_| Invalid)?;
        let eligible = self.sharing_linked(&room, &sid, owner)?.ok_or(Invalid)?;
        let scope = eligible.scope(&room, &sid);
        let store = &mut self.chat.sharing.store;
        let stored = store
            .revision(&self.spaces, scope)
            .map_err(|_| Invalid)?
            .ok_or(Invalid)?;
        if eligible.review(&room, session).revision(Some(stored), 0) != revision {
            return Err(Invalid);
        }
        let consent = store
            .authorize(&self.spaces, scope, room.actor, right)
            .map_err(|_| Invalid)?;
        Ok(Address {
            can_interrupt: right == Right::Read
                && store
                    .authorize(&self.spaces, scope, room.actor, Right::Interrupt)
                    .is_ok(),
            session: sid,
            token: session.to_owned(),
            epoch: eligible.epoch,
            membership: room.membership,
            direct_history: room.direct_history_scope(),
            owner,
            actor: room.actor,
            consent,
            gate: gate.capture(&pin),
        })
    }

    fn shared_current(
        &mut self,
        permit: &super::Permit,
        me: IdentityId,
        address: &Address,
        deliver: impl FnOnce(&mut vis_store_sqlite::spaces::Spaces),
    ) -> bool {
        let [room] = permit.rooms.as_slice() else {
            return false;
        };
        let Ok(access) = self.chat.sharing.access(&self.main, room.local.as_deref()) else {
            return false;
        };
        let Ok(room) = Room::new(room, me, &access, &self.main, &self.spaces) else {
            return false;
        };
        // The addressed room's epoch, not the global chat review revision,
        // determines whether this handoff survived a membership change.
        if room.membership != address.membership
            || room.actor != address.actor
            || room.direct_history_scope() != address.direct_history
            || room.token(&address.session) != address.token
            || !project_work::accepts(&address.session, address.epoch)
        {
            return false;
        }
        // A delayed address is not a linked candidate. Never retire a newer
        // link just because the address remembers an old owner or project.
        let Some(owner) = room.human(address.owner) else {
            return false;
        };
        let main = self.main.share();
        let sessions: Vec<_> = std::iter::once((&main, address.session.as_str()))
            .chain(
                room.channel
                    .link
                    .iter()
                    .flat_map(|link| link.sessions(&main)),
            )
            .collect();
        // Both stores stay pinned through the callback, including SQLite commit.
        vis_store_sqlite::handoff::with_session_pins(&sessions, |pins| {
            if !pins.current(&address.gate)
                || room
                    .channel
                    .link
                    .as_ref()
                    .is_some_and(|link| !link.live(&main))
            {
                return false;
            }
            let Ok(Some(eligible)) = self.sharing_eligible(&room, &address.session, owner, None)
            else {
                return false;
            };
            if eligible.epoch != address.epoch
                || !self
                    .chat
                    .sharing
                    .store
                    .current(
                        &self.spaces,
                        eligible.scope(&room, &address.session),
                        &address.consent,
                    )
                    .unwrap_or(false)
            {
                return false;
            }
            deliver(&mut self.spaces);
            true
        })
        .unwrap_or(false)
    }
}

use crate::client_proof::{authority::RegistryAccess, site::projects::Caller};
use std::sync::{Mutex, Weak};
use vis_gateway_core::{
    Gateway,
    turns::{
        Call, CopyFile, DirectHistoryScope, Handoff, HandoffBusy, Operation, Query,
        Sharing as Origin, Submission,
    },
};
use vis_store_sqlite::spaces::chat::{File, SessionPost};

pub(crate) enum Kind {
    Mention(i64),
    Direct(String),
    Receipt,
    Interrupt(String),
}
pub(crate) struct Question {
    pub address: Address,
    pub text: String,
    pub kind: Kind,
    pub author: String,
    pub files: Vec<File>,
}

/// Live consent travels with one ordinary turn. Neither the login nor any
/// send capability is serialized in the queue or handed to the provider.
pub(crate) struct Sender {
    public: bool,
    upload_message: Option<i64>,
    desk: Weak<Mutex<Desk>>,
    gateway: Weak<Gateway>,
    caller: Arc<Caller>,
    permit: Arc<Mutex<super::Permit>>,
    address: Address,
    key: Stamp,
}
impl Sender {
    fn checked(
        &self,
        work: impl FnOnce(&mut vis_store_sqlite::spaces::Spaces, &Channel, &dyn Fn() -> bool),
    ) -> Result<(), RegistryAccess> {
        let desk = self.desk.upgrade().ok_or(Invalid)?;
        let mut desk = desk.lock().map_err(|_| Invalid)?;
        let permit = self.permit.lock().map_err(|_| Invalid)?;
        let [room] = permit.rooms.as_slice() else {
            return Err(RegistryAccess::Refused);
        };
        let caller = &self.caller;
        let parties = caller.people.parties(caller.target)?;
        let me = caller.target.human;
        caller.authority.try_interactive_registry(
            &caller.credential,
            caller.target,
            &parties,
            |proof, roster| {
                for (id, admission) in &permit.people {
                    if roster.person(*id)?.admission != *admission {
                        return Err(Invalid);
                    }
                }
                if roster.person(me)?.role == super::Role::Guest {
                    return Err(Invalid);
                }
                crate::host::hand_over(|| {
                    if room.local.is_some() {
                        let id = room.space.as_str().to_owned();
                        let rooms = desk.direct(roster, me, Some(&id))?;
                        if !matches!(rooms.as_slice(),[current] if current.audience==room.audience)
                        {
                            return Err(Invalid);
                        }
                    }
                    desk.shared_current(&permit, me, &self.address, |db| {
                        if proof.current()
                            && self.upload_message.is_none_or(|id| {
                                room.author(me).is_ok_and(|author| {
                                    db.chat_has_uploads(&room.space, &author, id)
                                        .unwrap_or(false)
                                })
                            })
                        {
                            work(db, room, &|| proof.current());
                        }
                    })
                    .then_some(())
                    .ok_or(Invalid)
                })
            },
        )
    }
}
impl Handoff for Sender {
    fn try_guarded(&self, work: &mut dyn FnMut()) -> Result<(), HandoffBusy> {
        match self.checked(|_, _, _| work()) {
            Err(RegistryAccess::Busy) if !self.address.can_interrupt => Err(HandoffBusy),
            _ => Ok(()), // No callback means access was denied.
        }
    }

    fn guarded(&self, work: &mut dyn FnMut()) {
        // Retry only contention before the callback. Every attempt rechecks
        // the login and consent; checked releases its guards before backoff.
        for delay_ms in [0, 1, 2, 4, 8, 16] {
            if delay_ms != 0 {
                std::thread::sleep(std::time::Duration::from_millis(delay_ms));
            }
            if self.try_guarded(work).is_ok() {
                return;
            }
        }
    }
    fn publish(&self, text: String, files: Vec<CopyFile>) -> vis_codec::future::BoxFuture<'_, ()> {
        Box::pin(async move {
            if !self.public {
                return;
            }
            let Some(gw) = self.gateway.upgrade() else {
                return;
            };
            let files: Vec<_> = files
                .into_iter()
                .map(|file| File {
                    name: file.name,
                    bytes: file.bytes,
                    media_type: "text/plain".into(),
                })
                .collect();
            let publish = |db: &mut vis_store_sqlite::spaces::Spaces,
                           room: &Channel,
                           current: &dyn Fn() -> bool| {
                let Ok(sent_at) = i64::try_from(crate::server::wall_ms()) else {
                    return;
                };
                // Repeat the secret check under the actual publication lock.
                let mut secrets = gw.secrets().lock();
                let sid = &self.address.session;
                if secrets.cover_known(sid, &text) != text
                    || files.iter().any(|file| {
                        let content = String::from_utf8_lossy(&file.bytes);
                        secrets.cover_known(sid, &file.name) != file.name
                            || secrets.cover_known(sid, &content) != content
                    })
                {
                    return;
                }
                let _ = db.chat_publish_session(
                    &room.space,
                    SessionPost {
                        key: self.key,
                        session: &self.address.token,
                        sender: "Shared session",
                        audience: &room.audience,
                        sent_at,
                        body: &text,
                        files: &files,
                    },
                    current,
                );
            };
            // A busy registry never entered the callback. Reacquire every pin on retry.
            let mut delay_ms = 1;
            while matches!(self.checked(publish), Err(RegistryAccess::Busy)) {
                if !self.caller.credential.access_current() {
                    return;
                }
                tokio::time::sleep(std::time::Duration::from_millis(delay_ms)).await;
                delay_ms = (delay_ms * 2).min(50);
            }
        })
    }
}
fn turn_key(space: &str, message: i64, token: &str) -> Stamp {
    digest(&[
        b"space-question",
        space.as_bytes(),
        &message.to_be_bytes(),
        token.as_bytes(),
    ])
}
fn direct_history_scope(
    space: &str,
    actor: &Stamp,
    sorted_audience: &[Stamp],
    incarnation: &Stamp,
    membership: u64,
) -> DirectHistoryScope {
    DirectHistoryScope(digest(&[
        b"direct-history",
        space.as_bytes(),
        actor,
        &sorted_audience.concat(),
        incarnation,
        &membership.to_le_bytes(),
    ]))
}

fn direct_key(space: &str, me: IdentityId, request: &str) -> Stamp {
    digest(&[
        b"direct-session",
        space.as_bytes(),
        me.as_bytes(),
        request.as_bytes(),
    ])
}
impl Desk {
    pub(super) fn own_status(
        &self,
        room: &Channel,
        message: i64,
        target: &str,
    ) -> Option<vis_contract::turns::TurnStatus> {
        // Only called for rows belonging to the authenticated author. The old
        // token is part of the receipt key, never proof of current authority.
        let key = turn_key(room.space.as_str(), message, target);
        crate::store::turns::shared_mention_status(&self.main, &hex(&key))
    }
    pub(super) fn direct_status(
        &self,
        address: &Address,
        room: &Channel,
        me: IdentityId,
        request: &str,
        text: &str,
    ) -> Checked<vis_contract::space_sharing::SpaceTurn> {
        let key = direct_key(room.space.as_str(), me, request);
        crate::store::turns::shared_direct_status(&self.main, &address.session, &hex(&key), text)
            .ok_or(Invalid)
    }
    pub(super) fn shared_history(
        &self,
        address: &Address,
    ) -> Checked<vis_contract::space_sharing::SpaceSessionHistory> {
        crate::store::turns::shared_history(&self.main, &address.session, address.direct_history)
            .ok_or(Invalid)
    }
}
impl Sender {
    pub(crate) async fn interruptible(&self) -> Option<String> {
        if !self.address.can_interrupt {
            return None;
        }
        let room = self.permit.lock().ok()?.rooms.first()?.space.clone();
        let gateway = self.gateway.upgrade()?;
        gateway
            .services()
            .turns
            .interruptible(&self.address.session, room.as_str())
            .await
            .ok()?
    }

    pub(crate) fn deliver<T>(&self, release: impl FnOnce() -> T) -> Option<T> {
        let mut valid = None;
        self.checked(|_, _, _| valid = Some(release())).ok()?;
        valid
    }
}

pub(crate) enum QueueRefusal {
    Full,
    Unavailable,
}

pub(crate) enum SubmitError {
    Invalid,
    QueueRefused(QueueRefusal, Arc<Sender>),
}

impl From<Invalid> for SubmitError {
    fn from(_: Invalid) -> Self {
        Self::Invalid
    }
}

impl Question {
    pub(crate) async fn submit(
        self,
        desk: Weak<Mutex<Desk>>,
        gateway: Weak<Gateway>,
        caller: Arc<Caller>,
        permit: Arc<Mutex<super::Permit>>,
    ) -> Result<(Arc<Sender>, Option<vis_contract::space_sharing::SpaceTurn>), SubmitError> {
        let space = permit
            .lock()
            .map_err(|_| Invalid)?
            .rooms
            .first()
            .ok_or(Invalid)?
            .space
            .as_str()
            .to_owned();
        let message = match &self.kind {
            Kind::Mention(id) => Some(*id),
            _ => None,
        };
        let key = match &self.kind {
            Kind::Mention(id) => turn_key(&space, *id, &self.address.token),
            Kind::Direct(request) => direct_key(&space, caller.target.human, request),
            Kind::Receipt | Kind::Interrupt(_) => [0; 32],
        };
        let grant = Arc::new(Sender {
            desk,
            gateway,
            caller,
            permit,
            address: self.address,
            key,
            public: message.is_some(),
            upload_message: message.filter(|_| !self.files.is_empty()),
        });
        if matches!(self.kind, Kind::Receipt) {
            return Ok((grant, None));
        }
        let gw = grant.gateway.upgrade().ok_or(Invalid)?;
        let service = gw.services();
        let session = service
            .store
            .session_get(grant.address.session.clone())
            .await
            .map_err(|_| Invalid)?
            .ok_or(Invalid)?;
        if session.session.archived_at.is_some() {
            return Err(SubmitError::Invalid);
        }
        let direct = matches!(self.kind, Kind::Direct(_));
        let origin = match message {
            Some(id) => Origin::new(space, id, grant.clone()),
            None => {
                let mut origin = Origin::direct(space, grant.clone());
                if direct {
                    origin.set_request_fingerprint(&self.text);
                    origin.bind_direct_history(grant.address.direct_history);
                }
                origin
            }
        };
        if let Kind::Interrupt(turn_id) = self.kind {
            let response = service
                .turns
                .call(Call {
                    op: Operation::Interrupt(origin),
                    session,
                    turn_id,
                    query: Query::default(),
                })
                .await
                .map_err(|_| Invalid)?;
            if response.status != 202 {
                return Err(SubmitError::Invalid);
            }
            return Ok((grant, None));
        }
        let attachments: Vec<_> = self
            .files
            .into_iter()
            .map(|file| vis_contract::turns::RequestFile {
                filename: Some(file.name),
                media_type: Some(file.media_type),
                base64: Some(vis_contract::base64::base64_encode(&file.bytes)),
                ..Default::default()
            })
            .collect();
        let request = if self.text.trim().is_empty() && !attachments.is_empty() {
            // The native queue requires a non-blank request. Keep the Space row unchanged.
            "See the attached files.".into()
        } else {
            self.text
        };
        let input = Submission {
            sharing: Some(origin),
            request,
            attachments,
            idempotency_key: Some(hex(&key)),
            ..Submission::default()
        };
        let response = service
            .turns
            .call(Call {
                op: Operation::Submit(Box::new(input)),
                session,
                turn_id: String::new(),
                query: Query {
                    author_person_id: Some(self.author),
                    ..Query::default()
                },
            })
            .await
            .map_err(|error| {
                let refusal = match (direct, error.status, error.kind()) {
                    (true, 429, "member/queue-limit") => QueueRefusal::Full,
                    (true, 503, "queue-unavailable") => QueueRefusal::Unavailable,
                    _ => return SubmitError::Invalid,
                };
                SubmitError::QueueRefused(refusal, grant.clone())
            })?;
        if !(200..300).contains(&response.status) {
            return Err(SubmitError::Invalid);
        }
        let vis_gateway_core::Body::Bytes(body) = response.body else {
            return Err(SubmitError::Invalid);
        };
        let turn: vis_contract::turns::Turn = serde_json::from_slice(&body).map_err(|_| Invalid)?;
        Ok((
            grant,
            message
                .is_none()
                .then(|| vis_contract::space_sharing::SpaceTurn {
                    id: turn.turn_id.to_string(),
                    status: turn.status,
                }),
        ))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn direct_history_scope_changes_with_sender_space_audience_incarnation_and_membership() {
        let alice = [1; 32];
        let bob = [2; 32];
        let audience = [alice, bob];
        let incarnation = [3; 32];
        let original = direct_history_scope("space-a", &alice, &audience, &incarnation, 1);
        assert_eq!(
            original,
            direct_history_scope("space-a", &alice, &audience, &incarnation, 1)
        );
        for changed in [
            direct_history_scope("space-b", &alice, &audience, &incarnation, 1),
            direct_history_scope("space-a", &bob, &audience, &incarnation, 1),
            direct_history_scope("space-a", &alice, &[alice], &incarnation, 1),
            direct_history_scope("space-a", &alice, &audience, &[4; 32], 1),
            direct_history_scope("space-a", &alice, &audience, &incarnation, 2),
        ] {
            assert_ne!(original, changed);
        }
    }

    #[test]
    fn detached_revision_cannot_replay_after_share_changes() {
        let stamp = [1; 32];
        let shape = Review {
            token: "opaque",
            assignment: stamp,
            actor: stamp,
            audience: stamp,
            title: "Session",
        };
        let detached = shape.revision(None, 1);
        assert_ne!(detached, shape.revision(None, 3));
        assert_ne!(detached, shape.revision(Some(stamp), 1));
        assert_ne!(
            shape.revision(Some(stamp), 1),
            shape.revision(Some([2; 32]), 1)
        );
        assert_ne!(
            detached,
            Review {
                actor: [2; 32],
                ..shape
            }
            .revision(None, 1)
        );
        assert_ne!(
            detached,
            Review {
                audience: [2; 32],
                ..shape
            }
            .revision(None, 1)
        );
    }

    #[test]
    fn only_the_recipient_can_accept_the_selected_right() {
        let actor = [1; 32];
        let invited = Grant {
            id: [4; 32],
            recipient: actor,
            right: Right::Send,
            state: GrantState::Pending,
        };
        let read = Grant {
            id: [5; 32],
            right: Right::Read,
            ..invited
        };
        let grants = [invited, read];
        assert!(matches!(
            grant_change(SpaceShareAction::Accept, actor, Right::Send, &grants),
            Ok(Change::Accept { invite }) if invite == invited.id
        ));
        assert!(matches!(
            grant_change(SpaceShareAction::Accept, actor, Right::Read, &grants),
            Ok(Change::Accept { invite }) if invite == read.id
        ));
        assert!(grant_change(SpaceShareAction::Accept, [2; 32], Right::Send, &grants).is_err());
        assert!(grant_change(SpaceShareAction::Accept, actor, Right::Direct, &grants).is_err());
        assert!(grant_change(SpaceShareAction::Revoke, actor, Right::Send, &grants).is_err());
    }

    #[test]
    fn restoring_a_space_does_not_restore_sharing_continuity() {
        use vis_store::{NavigationStore, SpacePatch};

        let db = SqliteStore::memory().unwrap();
        let local = db.space_create(None, "Room", None).unwrap().id;
        let mut links = Links::default();
        let before = links.access(&db, Some(&local)).unwrap();
        let unchanged = links.access(&db, Some(&local)).unwrap();
        assert_eq!(before.incarnation(), unchanged.incarnation());
        for archived in [true, false] {
            db.space_update(
                &local,
                &SpacePatch {
                    archived: Some(archived),
                    ..Default::default()
                },
            )
            .unwrap();
        }
        assert!(before.pin().is_err());
        let restored = links.access(&db, Some(&local)).unwrap();
        assert!(restored.pin().is_ok());
        assert_eq!(restored.boot, before.boot);
        assert_ne!(restored.incarnation(), before.incarnation());
    }

    #[test]
    fn sharing_rejects_restored_audience_without_intermediate_reads() {
        use crate::client_proof::tests::{pair, verified_genesis};
        use crate::store::project_admin::note_share::desk;
        use vis_crypto::genesis::Kind;
        use vis_store::{NavigationStore, NewSession};
        let (_, home) = crate::host::runtime::scratch::create("vis-test-composition-").unwrap();
        let host = verified_genesis(Kind::Gateway, pair(1), pair(2));
        let owner = verified_genesis(Kind::Human, pair(3), pair(4))
            .human_id()
            .unwrap();
        let member = verified_genesis(Kind::Human, pair(5), pair(6))
            .human_id()
            .unwrap();
        let main = SqliteStore::memory().unwrap();
        let local = main.space_create(None, "Fixture", None).unwrap();
        main.session_create(&NewSession {
            root: home.to_str().unwrap().into(),
            claimed: Some(true),
            ..Default::default()
        })
        .unwrap();
        let mut spaces = desk::spaces(&home, &host).unwrap();
        spaces
            .direct_grant(&local.id, &[1; 32], member.id().as_bytes(), &[2; 32])
            .unwrap();
        let space = spaces.direct_rooms().unwrap().remove(0).space;
        let channel = Channel {
            space,
            local: Some(local.id.clone()),
            link: None,
            name: local.name,
            people: vec![owner.id(), member.id()],
            audience: vec![[1; 32], [2; 32]],
        };
        let mut desk = Desk::new(
            host,
            owner,
            (main, SqliteStore::memory().unwrap()),
            spaces,
            |_| Ok(None),
        )
        .unwrap();
        let review = |desk: &mut Desk| {
            desk.shared_sessions(&channel, owner.id(), MAIN_OWNER)
                .unwrap()
                .sessions
                .remove(0)
        };
        let first = review(&mut desk);
        desk.spaces
            .direct_grant(&local.id, &[1; 32], &[3; 32], &[4; 32])
            .unwrap();
        desk.spaces
            .direct_revoke(&local.id, &[1; 32], &[3; 32], &[4; 32])
            .unwrap();
        assert_ne!(first.revision, review(&mut desk).revision);
        drop(desk);
        std::fs::remove_dir_all(home).unwrap();
    }

    fn sender_fixture(
        right: Right,
    ) -> (
        std::path::PathBuf,
        Arc<Mutex<Desk>>,
        vis_codec::id::SharedSpaceId,
        Sender,
    ) {
        use super::super::{Permit, tests::CouncilFixture};
        use crate::client_proof::tests::{pair, verified_genesis};
        use crate::store::project_admin::note_share::desk;
        use vis_crypto::genesis::Kind;

        let (_, home) = crate::host::runtime::scratch::create("vis-test-share-sender-").unwrap();
        let host = || verified_genesis(Kind::Gateway, pair(1), pair(2));
        let caller = publication_caller(&home, host);
        let host = host();
        let owner = verified_genesis(Kind::Human, pair(3), pair(4))
            .human_id()
            .unwrap();
        let member = caller.target.human;
        let fixture = CouncilFixture::new([owner.id(), member]);
        let anchor = fixture.main_session();
        let target = fixture.main_session();
        let mut spaces = desk::spaces(&home, &host).unwrap();
        let space = spaces.create_owned(owner).unwrap();
        let channel = Channel {
            link: Some(fixture.capture(space.clone(), &[&anchor])),
            local: None,
            name: "Council".into(),
            people: vec![owner.id(), member],
            audience: vec![[1; 32], [2; 32]],
            space: space.clone(),
        };
        let mut desk = Desk::new(
            host,
            owner,
            (fixture.main.share(), SqliteStore::memory().unwrap()),
            spaces,
            |_| Ok(None),
        )
        .unwrap();
        let address = grant(&mut desk, &channel, member, owner.id(), &target, right);
        let permit = Permit {
            question: None,
            main: desk.main.share(),
            rooms: vec![channel],
            version: desk.chat.version.clone(),
            at: *desk.chat.version.lock(),
            people: vec![(
                member,
                caller
                    .authority
                    .registry(|roster| Ok(roster.person(member)?.admission))
                    .unwrap(),
            )],
        };
        let desk = Arc::new(Mutex::new(desk));
        let sender = Sender {
            public: right == Right::Send,
            upload_message: None,
            desk: Arc::downgrade(&desk),
            gateway: Weak::new(),
            caller: Arc::new(caller),
            permit: Arc::new(Mutex::new(permit)),
            key: turn_key(space.as_str(), 1, &address.token),
            address,
        };
        (home, desk, space, sender)
    }

    #[test]
    fn withdrawn_upload_closes_the_live_mention_handoff() {
        use vis_store_sqlite::spaces::chat::TextPost;

        let (home, desk, space, mut sender) = sender_fixture(Right::Send);
        let author = [2; 32];
        let post = TextPost {
            key: [3; 32],
            author,
            sender: "Member".into(),
            audience: vec![[1; 32], author],
            sent_at: 1,
            text: String::new(),
            mentions: vec![],
            files: vec![File {
                name: "file.txt".into(),
                media_type: "text/plain".into(),
                bytes: b"content".to_vec(),
            }],
            target: Some(sender.address.token.clone()),
            revision: Some("revision".into()),
        };
        let id = desk
            .lock()
            .unwrap()
            .spaces
            .chat_write(&space, &post)
            .unwrap();
        sender.upload_message = Some(id);
        assert_eq!(sender.deliver(|| ()), Some(()));
        desk.lock()
            .unwrap()
            .spaces
            .chat_withdraw(&space, &author, id)
            .unwrap();
        assert_eq!(sender.deliver(|| ()), None);
        drop(sender);
        drop(desk);
        std::fs::remove_dir_all(home).unwrap();
    }

    #[tokio::test]
    async fn shared_send_waits_for_the_registry_without_replaying_the_request() {
        use vis_engine::driver::ProviderFrame;
        let (home, desk, space, sender) = sender_fixture(Right::Send);
        let authority = sender.caller.authority.clone();
        let share = Origin::new(space.as_str().into(), 1, Arc::new(sender));
        let mut stream = crate::turns::guard::tests::shared_send_stream(share).await;
        let (tx, rx) = std::sync::mpsc::sync_channel(0);
        let (release, wait) = std::sync::mpsc::channel();
        let holder = std::thread::spawn(move || {
            authority.test_registry(|_| {
                tx.send(()).unwrap();
                let _ = wait.recv_timeout(std::time::Duration::from_secs(3));
            })
        });
        rx.recv().unwrap();
        let first =
            std::future::poll_fn(|cx| std::task::Poll::Ready(stream.as_mut().poll_frame(cx))).await;
        release.send(()).unwrap();
        holder.join().unwrap();
        assert!(
            first.is_pending(),
            "contention was reported as revoked sharing"
        );
        let next = std::future::poll_fn(|cx| stream.as_mut().poll_frame(cx)).await;
        assert!(matches!(next, Some(ProviderFrame::Reply(_))));
        drop(stream);
        drop(desk);
        std::fs::remove_dir_all(home).unwrap();
    }

    #[tokio::test]
    async fn shared_send_rechecks_logout_before_resuming_a_busy_stream() {
        use vis_engine::driver::ProviderFrame;
        let (home, desk, space, sender) = sender_fixture(Right::Send);
        let caller = sender.caller.clone();
        let share = Origin::new(space.as_str().into(), 1, Arc::new(sender));
        let mut stream = crate::turns::guard::tests::shared_send_stream(share).await;
        caller.authority.test_busy_at(0);
        assert!(
            std::future::poll_fn(|cx| std::task::Poll::Ready(stream.as_mut().poll_frame(cx)))
                .await
                .is_pending()
        );
        caller.authority.logout(&caller.credential).unwrap();
        let next = std::future::poll_fn(|cx| stream.as_mut().poll_frame(cx)).await;
        let Some(ProviderFrame::Failure(failure)) = next else {
            panic!("expected a refusal")
        };
        assert_eq!(
            failure.known(),
            Some(vis_llm_providers::canonical::FailureCode::SharingRevoked)
        );
        drop(stream);
        drop(caller);
        drop(desk);
        std::fs::remove_dir_all(home).unwrap();
    }

    #[tokio::test]
    async fn queued_shared_turn_survives_one_busy_authority_attempt() {
        for right in [Right::Direct, Right::Send] {
            let (home, desk, space, sender) = sender_fixture(right);
            let caller = sender.caller.clone();
            let share = if right == Right::Direct {
                Origin::direct(space.as_str().into(), Arc::new(sender))
            } else {
                Origin::new(space.as_str().into(), 1, Arc::new(sender))
            };
            Box::pin(crate::turns::assert_queued_sharing_completes(
                share.clone(),
                || {
                    caller.authority.test_busy_at(0);
                },
            ))
            .await;
            assert!(caller.authority.test_busy_at(-1));

            caller.authority.logout(&caller.credential).unwrap();
            caller.authority.test_busy_at(1);
            assert!(!share.current());
            assert!(
                !caller.authority.test_busy_at(-1),
                "a refusal must not retry"
            );
            drop(share);
            drop(caller);
            drop(desk);
            std::fs::remove_dir_all(home).unwrap();
        }
    }

    #[tokio::test]
    async fn publication_survives_one_busy_authority_attempt() {
        use crate::server::{NativeClock, NativeRandom, NativeSpawner};
        use vis_gateway_core::{Config, Ports, ports::Readiness};

        let (home, desk, space, mut sender) = sender_fixture(Right::Send);
        let gateway = Arc::new(Gateway::new(
            Config::default(),
            Ports {
                clock: Arc::new(NativeClock(std::time::Instant::now())),
                random: Arc::new(NativeRandom),
                spawner: Arc::new(NativeSpawner),
            },
            Readiness::Ready,
        ));
        sender.gateway = Arc::downgrade(&gateway);
        let authority = sender.caller.authority.clone();
        let (tx, rx) = std::sync::mpsc::sync_channel(0);

        let holder = std::thread::spawn(move || {
            authority.test_registry(|_| {
                tx.send(()).unwrap();
                std::thread::sleep(std::time::Duration::from_millis(75));
            })
        });
        rx.recv().unwrap();
        sender
            .publish(
                "Selected text".into(),
                vec![CopyFile {
                    name: "selection.txt".into(),
                    bytes: b"Selected file".to_vec(),
                }],
            )
            .await;
        holder.join().unwrap();
        {
            let mut desk = desk.lock().unwrap();
            let posts = desk.spaces.chat_history(&space, &[2; 32], 0).unwrap();
            let [post] = posts.as_slice() else {
                panic!("expected one publication")
            };
            assert_eq!(post.text.as_deref(), Some("Selected text"));
            let file = desk.spaces.chat_open(&space, &[2; 32], post.id, 0).unwrap();
            assert_eq!(file.name, "selection.txt");
            assert_eq!(file.bytes, b"Selected file");
        }

        let authority = &sender.caller.authority;
        authority.logout(&sender.caller.credential).unwrap();
        sender.key = turn_key(space.as_str(), 2, &sender.address.token);
        authority.test_busy_at(1);
        sender.publish("Refused text".into(), Vec::new()).await;
        assert!(!authority.test_busy_at(-1), "a refusal must not retry");
        assert_eq!(
            desk.lock()
                .unwrap()
                .spaces
                .chat_history(&space, &[2; 32], 0)
                .unwrap()
                .len(),
            1
        );
        drop(sender);
        drop(desk);
        std::fs::remove_dir_all(home).unwrap();
    }

    fn publication_caller(
        root: &std::path::Path,
        host: fn() -> vis_crypto::genesis::Genesis,
    ) -> Caller {
        use crate::client_proof::{
            site::{Installation, Site},
            tests::pair,
        };
        use vis_crypto::{
            genesis::{
                Genesis, Kind, body,
                history::{History, Journal},
            },
            jws::{Context, Purpose},
        };
        struct Installed(fn() -> Genesis);
        impl Installation for Installed {
            fn gateway(&self) -> Checked<Genesis> {
                Ok((self.0)())
            }
            fn owner(&self) -> Checked<Option<Stamp>> {
                Ok(None)
            }
            fn invited(&self, _: &Stamp) -> Checked<()> {
                Ok(())
            }
            fn claim(&self, _: &Stamp, _: &History, _: &impl Journal, _: &[u8]) -> Checked<()> {
                Ok(())
            }
        }
        let sign = |seed, signer, purpose, doc: &[u8]| {
            pair(seed)
                .sign(
                    Context {
                        signer,
                        epoch: 0,
                        purpose,
                    },
                    doc,
                )
                .unwrap()
        };
        let evidence = |kind, seed| {
            let doc = body(
                kind,
                &pair(seed).public_keys().unwrap(),
                &pair(seed + 1).public_keys().unwrap(),
            )
            .unwrap();
            let id = IdentityId::from_genesis(&doc).unwrap();
            let proofs = [
                sign(seed, id, Purpose::Genesis, &doc),
                sign(seed + 1, id, Purpose::GenesisRecovery, &doc),
            ];
            let [genesis, recovery] = proofs;
            let raw = vis_codec::json::to_vec(
                &[doc, genesis, recovery].map(|bytes| String::from_utf8(bytes).unwrap()),
            )
            .unwrap();
            (id, raw)
        };
        let (human, person) = evidence(Kind::Human, 5);
        let (client, device) = evidence(Kind::Client, 7);
        let mut site = Site::open(Installed(host), root).unwrap();
        let (attempt, doc) = site
            .begin_claim(zeroize::Zeroizing::new([1; 32]), [person, device], [2; 32])
            .unwrap();
        site.finish_claim(
            &attempt,
            &[],
            &sign(5, human, Purpose::ClientEnrollment, &doc),
            &sign(7, client, Purpose::ClientProof, &doc),
        )
        .unwrap();
        let (attempt, doc) = site.begin_login(client.as_bytes()).unwrap();
        let credential = site
            .finish_login(&attempt, &sign(7, client, Purpose::ClientProof, &doc))
            .unwrap();
        let (state, target, credential) =
            site.resume(client.as_bytes(), credential.ticket()).unwrap();
        Caller {
            authority: state.authority.clone(),
            people: state.people.clone(),
            target,
            credential,
        }
    }

    fn grant(
        desk: &mut Desk,
        room: &Channel,
        member: IdentityId,
        owner: IdentityId,
        target: &str,
        right: Right,
    ) -> Address {
        let access = desk.chat.sharing.access(&desk.main, None).unwrap();
        let current = Room::new(room, member, &access, &desk.main, &desk.spaces).unwrap();
        let eligible = desk
            .sharing_eligible(&current, target, owner, None)
            .unwrap()
            .unwrap();
        let scope = eligible.scope(&current, target);
        let store = &mut desk.chat.sharing.store;
        store.link(&mut desk.spaces, scope, scope.owner).unwrap();
        store
            .change(
                &mut desk.spaces,
                scope,
                scope.owner,
                Change::Invite {
                    recipient: current.actor,
                    right,
                },
            )
            .unwrap();
        let invite = store
            .grants(&desk.spaces, scope, scope.owner)
            .unwrap()
            .remove(0)
            .id;
        store
            .change(
                &mut desk.spaces,
                scope,
                current.actor,
                Change::Accept { invite },
            )
            .unwrap();
        let token = current.token(target);
        let revision = eligible
            .review(&current, &token)
            .revision(store.revision(&desk.spaces, scope).unwrap(), 0);
        drop(current);
        desk.shared_access(room, member, &token, &revision, right)
            .unwrap()
    }

    #[test]
    fn a_council_turn_survives_another_spaces_membership_change() {
        use super::super::{Permit, tests::CouncilFixture};
        use crate::client_proof::tests::{pair, verified_genesis};
        use crate::store::project_admin::note_share::desk;
        use std::{sync::mpsc, time::Duration};
        use vis_crypto::genesis::{Kind, Participant};
        use vis_store_sqlite::spaces::membership::{
            Address as Member, Change as MembershipChange, Role,
        };

        let (_, home) = crate::host::runtime::scratch::create("vis-test-council-room-").unwrap();
        let host = verified_genesis(Kind::Gateway, pair(1), pair(2));
        let owner = verified_genesis(Kind::Human, pair(3), pair(4))
            .human_id()
            .unwrap();
        let member = verified_genesis(Kind::Human, pair(5), pair(6)).id();
        let fixture = CouncilFixture::new([owner.id(), member]);
        let anchor = fixture.main_session();
        let spare = fixture.main_session();
        let target = fixture.main_session();
        let added =
            Member::verified(Participant::Session(host.session(&target).unwrap()), &host).unwrap();
        let mut spaces = desk::spaces(&home, &host).unwrap();
        let room_a = spaces.create_owned(owner).unwrap();
        let room_b = spaces.create_owned(owner).unwrap();
        let room = Channel {
            link: Some(fixture.capture(room_a.clone(), &[&anchor, &spare])),
            local: None,
            name: "Council".into(),
            people: vec![owner.id(), member],
            audience: vec![[1; 32], [2; 32]],
            space: room_a.clone(),
        };
        let mut desk = Desk::new(
            host,
            owner,
            (fixture.main.share(), SqliteStore::memory().unwrap()),
            spaces,
            |_| Ok(None),
        )
        .unwrap();
        let address = grant(&mut desk, &room, member, owner.id(), &target, Right::Send);
        let token = address.token.clone();
        let permit = Permit {
            question: None,
            main: desk.main.share(),
            rooms: vec![room],
            version: desk.chat.version.clone(),
            at: *desk.chat.version.lock(),
            people: Vec::new(),
        };
        let change_membership = |desk: &mut Desk, space| {
            let admin = desk
                .spaces
                .membership(space, &Member::person(owner))
                .unwrap()
                .unwrap();
            desk.spaces
                .change(&admin, MembershipChange::Join(&added, Role::Member))
                .unwrap();
            desk.chat.invalidate();
        };
        change_membership(&mut desk, &room_b);
        let main = fixture.main.share();
        let (started, ready) = mpsc::channel();
        let (archived, done) = mpsc::channel();
        let mut blocker = None;
        assert!(desk.shared_current(&permit, member, &address, |db| {
            blocker = Some(std::thread::spawn(move || {
                started.send(()).unwrap();
                archived
                    .send(main.session_set_archived(&anchor, true))
                    .unwrap();
            }));
            ready.recv_timeout(Duration::from_secs(5)).unwrap();
            assert!(matches!(
                done.recv_timeout(Duration::from_millis(50)),
                Err(mpsc::RecvTimeoutError::Timeout)
            ));
            db.chat_publish_session(
                &room_a,
                SessionPost {
                    key: [3; 32],
                    session: &token,
                    sender: "Shared session",
                    audience: &permit.rooms[0].audience,
                    sent_at: 1,
                    body: "Fixture reply",
                    files: &[],
                },
                || true,
            )
            .unwrap();
        }));
        assert!(
            done.recv_timeout(Duration::from_secs(5))
                .unwrap()
                .unwrap()
                .is_some()
        );
        blocker.unwrap().join().unwrap();
        change_membership(&mut desk, &room_a);
        assert!(!desk.shared_current(&permit, member, &address, |_| panic!("retired room")));
        drop(desk);
        std::fs::remove_dir_all(home).unwrap();
    }

    #[test]
    fn address_is_safe_to_move_to_delayed_work() {
        fn check<T: Clone + Send + Sync>() {}
        check::<Address>();
    }
}
