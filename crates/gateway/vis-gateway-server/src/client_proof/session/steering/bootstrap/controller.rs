//! Offline controller for one host-selected session, login and room. No router.
use super::super::attachment;
use super::*;
use crate::client_proof::portal::{
    hex,
    steering::{Post, json, response},
};
use crate::store::project_admin::note_share::desk::chat_steering::Access;
use hyper::{Request, StatusCode};
use vis_contract::space_agent::{
    SpaceAgentChange, SpaceAgentChanged, SpaceAgentDiscovery, SpaceAgentListing,
};

struct Ticket {
    token: String,
    generation: std::sync::Weak<()>,
    revision: u64,
    access: Access,
    binding: Option<vis_store_sqlite::steering::SpaceBinding>,
    login: crate::client_proof::credentials::Login,
}
pub(crate) struct Controller {
    space: SharedSpaceId,
    alias: String,
    ticket: Option<Ticket>,
    slot: Slot,
}
impl Controller {
    pub(crate) fn new(space: SharedSpaceId, alias: String) -> Result<Self, Invalid> {
        if !(1..=48).contains(&alias.len())
            || !alias
                .bytes()
                .enumerate()
                .all(|(i, b)| b.is_ascii_alphanumeric() || i > 0 && matches!(b, b'-' | b'_'))
        {
            return Err(Invalid);
        }
        Ok(Self {
            space,
            alias,
            ticket: None,
            slot: Slot::default(),
        })
    }
    pub(crate) fn dispatch<R: Admissions>(
        &mut self,
        active: &mut Running<'_, R>,
        client: &Client<'_, R>,
        chat: &mut Chat,
        request: &Request<Vec<u8>>,
    ) -> Option<Reply> {
        if request.uri().path() == Action::Ask.as_str()
            || request.uri().path() == Action::Read.as_str()
        {
            return active.dispatch(
                client,
                chat,
                Selection {
                    space: &self.space,
                    message: None,
                    slot: &mut self.slot,
                },
                request,
            );
        }
        if !matches!(
            request.uri().path(),
            "/list" | "/discover" | "/attach" | "/detach"
        ) {
            return None;
        }
        let post = Post {
            origin: active.origin,
            request,
        };
        let result = post
            .verify_view(client)
            .and_then(|()| self.handle(active, client, chat, request));
        Some(Reply {
            response: result.unwrap_or_else(|_| response(StatusCode::FORBIDDEN, None, Vec::new())),
            mention: None,
        })
    }
    fn handle<R: Admissions>(
        &mut self,
        active: &mut Running<'_, R>,
        client: &Client<'_, R>,
        chat: &mut Chat,
        request: &Request<Vec<u8>>,
    ) -> Result<hyper::Response<Vec<u8>>, Invalid> {
        if !std::ptr::eq(client.authority, active.desk.access.sessions.authority) {
            return Err(Invalid);
        }
        let path = request.uri().path();
        let body = request.body();
        if body.len() > 256 || body.iter().find(|c| !c.is_ascii_whitespace()) != Some(&b'{') {
            return Err(Invalid);
        }
        if matches!(path, "/list" | "/discover") {
            let _: crate::client_proof::portal::steering::Empty =
                serde_json::from_slice(body).map_err(|_| Invalid)?;
        }
        let desk = &mut active.desk;
        if path == "/discover" {
            let _route = active.routes.ready(desk, client, &self.space)?;
            let offer = desk.offer(chat, client, &self.space, None)?;
            let reply = json(&SpaceAgentDiscovery {
                alias: self.alias.clone(),
                human: hex(desk.access.owner.human.as_bytes()),
                audience: audience(offer.audience()),
                offer: offer.view()?,
            })?;
            self.slot = Slot {
                offer: Some(offer),
                generation: Arc::downgrade(&active.generation),
                login: Some(client.credential.login()),
            };
            return Ok(reply);
        }
        if client.target.human != desk.access.owner.human {
            return Err(Invalid);
        }
        if path == "/list" {
            let (access, _) = chat
                .select_for_session(client, &self.space, None)?
                .into_parts();
            let (revision, binding) = desk.live(client, |live, state, _| {
                let _guard = live.pin_chat(&access, Some(client.credential))?;
                Ok((
                    state.revision,
                    state.attachments.get(self.space.as_str()).copied(),
                ))
            })?;
            let mut nonce = [0; 32];
            getrandom::fill(&mut nonce).map_err(|_| Invalid)?;
            let token = hex(&nonce);
            let reply = json(&SpaceAgentListing {
                ticket: token.clone(),
                alias: self.alias.clone(),
                attached: binding.is_some(),
                audience: audience(access.audience()),
            })?;
            self.ticket = Some(Ticket {
                token,
                revision,
                binding,
                login: client.credential.login(),
                access,
                generation: Arc::downgrade(&active.generation),
            });
            return Ok(reply);
        }
        #[derive(serde::Deserialize)]
        #[serde(deny_unknown_fields)]
        struct Change {
            ticket: String,
        }
        let Change { ticket } = serde_json::from_slice(body).map_err(|_| Invalid)?;
        let change = SpaceAgentChange { ticket };
        let pending = self.ticket.as_ref().ok_or(Invalid)?;
        if pending.token != change.ticket
            || !pending.login.matches(client.credential)
            || pending.binding.is_some() != (path == "/detach")
            || !pending
                .generation
                .ptr_eq(&Arc::downgrade(&active.generation))
            || (pending.binding.is_none() && !chat.owns_selection(&pending.access))
        {
            return Err(Invalid);
        }
        let ticket = self.ticket.take().ok_or(Invalid)?;
        desk.pinned(
            client,
            || None,
            |live, state, actor, _| {
                // Removal only reduces access. The original owner login and
                // exact binding must still match, but the chat may be closed.
                let guard = if ticket.binding.is_none() {
                    Some(live.pin_chat(&ticket.access, Some(client.credential))?)
                } else {
                    None
                };
                if actor != live.owner.human
                    || state.revision != ticket.revision
                    || ticket.binding != state.attachments.get(self.space.as_str()).copied()
                {
                    return Err(Invalid);
                }
                if ticket.binding.is_some() {
                    attachment::remove(state, self.space.as_str())?;
                } else {
                    attachment::insert(live, state, actor, &ticket.access)?;
                }
                Ok(guard)
            },
            |_guard, _, current| {
                if !current() {
                    return Err(Invalid);
                }
                json(&SpaceAgentChanged { accepted: true })
            },
        )
    }
}
fn audience(stamps: &[[u8; 32]]) -> String {
    hex(&crate::store::project_admin::note_share::desk::chat_steering::audience_id(stamps))
}
