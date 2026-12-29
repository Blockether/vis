//! Private, bounded catalog. A handle selects one assignment; it never grants access.
mod permissions;
mod policy;
use super::super::executor::Model;
use super::super::{Origin, Right, attachment, operator::Assignment};
use super::{
    Admissions, Chat, Client, Invalid, Reply, Running, SharedSpaceId, controller::Controller,
};
use crate::client_proof::{
    credentials::Login,
    portal::{
        hex,
        steering::{Post, json, response},
    },
};
use crate::store::project_admin::note_share::desk::chat_steering::{Access, audience_id};
use hyper::{Request, Response, StatusCode};
use permissions::Permissions;
pub(crate) use policy::Policy;
use std::{
    collections::VecDeque,
    sync::{Arc, Weak},
};
use vis_contract::space_agent::{
    SpaceAgentAccess, SpaceAgentCatalog, SpaceAgentChange, SpaceAgentOwn, SpaceAgentRoom,
};

pub(crate) const PREFIX: &str = "/v1/identity/agents/";
const MAX_HANDLES: usize = 256;
struct Handle {
    token: String,
    login: Login,
    generation: Weak<()>,
    access: Access,
    grant: Option<u64>,
    controller: Controller,
}

pub(crate) struct Entry<'s, 'a, R> {
    active: &'s mut Running<'a, R>,
    config: &'s Assignment,
    policy: &'s Policy<'s>,
    model: Model<'a>,
    handles: VecDeque<Handle>,
    permissions: Permissions,
}

impl<'s, 'a, R: Admissions> Entry<'s, 'a, R> {
    pub(crate) fn new(
        active: &'s mut Running<'a, R>,
        policy: &'s Policy<'s>,
        model: Model<'a>,
    ) -> Result<Self, Invalid> {
        let config = policy.assignment;
        if active.desk.access.id != config.session
            || config.model != model.name
            || config.provider != model.provider_id
            || model.account.is_some()
        {
            return Err(Invalid);
        }
        Ok(Self {
            active,
            config,
            policy,
            model,
            handles: VecDeque::new(),
            permissions: Permissions::default(),
        })
    }
    fn allowed(&self, client: &Client<'_, R>, space: &SharedSpaceId) -> bool {
        let owner = self.active.desk.access.owner.human;
        self.config.send.iter().any(|s| {
            &s.space == space
                && (client.target.human == owner || s.human == *client.target.human.as_bytes())
        })
    }
    fn grant(
        active: &mut Running<'_, R>,
        client: &Client<'_, R>,
        access: &Access,
    ) -> Result<Option<u64>, Invalid> {
        let member = client.target.human != active.desk.access.owner.human;
        let _route = member
            .then(|| {
                active
                    .routes
                    .ready(&mut active.desk, client, access.space())
            })
            .transpose()?;
        active.desk.live(client, |live, state, actor| {
            let _guard = live.pin_chat(access, Some(client.credential))?;
            if !access.people().contains(&live.owner.human) || !access.people().contains(&actor) {
                return Err(Invalid);
            }
            if !member {
                return Ok(None);
            }
            attachment::current(state, access)?;
            let (revision, _) = live.require(
                state,
                actor,
                &live.id,
                &Origin::Space(access.space().clone()),
                Right::Send,
            )?;
            Ok(Some(revision))
        })
    }
    fn issue(
        &mut self,
        client: &Client<'_, R>,
        chat: &mut Chat,
        space: &SharedSpaceId,
        audience: &str,
    ) -> Result<String, Invalid> {
        let (access, _) = chat.select_for_session(client, space, None)?.into_parts();
        if hex(&audience_id(access.audience())) != audience {
            return Err(Invalid);
        }
        if client.target.human != self.active.desk.access.owner.human {
            self.active
                .routes
                .bind_space(&mut self.active.desk, client, space, self.model)?;
        }
        let grant = Self::grant(self.active, client, &access)?;
        let generation = Arc::downgrade(&self.active.generation);
        if let Some(h) = self.handles.iter().find(|h| {
            h.access.space() == space
                && h.login.matches(client.credential)
                && h.generation.ptr_eq(&generation)
                && h.grant == grant
                && chat.owns_selection(&h.access)
                && h.access.alive()
                && h.access.audience() == access.audience()
        }) {
            return Ok(h.token.clone());
        }
        let controller = Controller::new(space.clone(), self.config.alias.clone())?;
        let mut nonce = [0; 32];
        getrandom::fill(&mut nonce).map_err(|_| Invalid)?;
        let token = hex(&nonce);
        if self.handles.len() >= MAX_HANDLES {
            self.handles.pop_front();
        }
        self.handles.push_back(Handle {
            token: token.clone(),
            login: client.credential.login(),
            generation,
            access,
            grant,
            controller,
        });
        Ok(token)
    }
    fn action(
        &mut self,
        client: &Client<'_, R>,
        chat: &mut Chat,
        token: &str,
        action: &str,
        mut req: Request<Vec<u8>>,
    ) -> Result<Reply, Invalid> {
        let handle = self
            .handles
            .iter_mut()
            .find(|h| h.token == token)
            .ok_or(Invalid)?;
        if !handle.login.matches(client.credential)
            || !handle
                .generation
                .ptr_eq(&Arc::downgrade(&self.active.generation))
        {
            return Err(Invalid);
        }
        // A ticket can remove its exact binding even after access to chat ends.
        if action != "detach"
            && (!chat.owns_selection(&handle.access)
                || Self::grant(self.active, client, &handle.access)? != handle.grant)
        {
            return Err(Invalid);
        }
        let path = match (handle.grant.is_some(), action) {
            (false, "list") => "/list",
            (false, "attach") => "/attach",
            (false, "detach") => "/detach",
            (true, "discover") => "/discover",
            (true, "ask") => "/ask",
            (_, "read") => "/read",
            _ => return Err(Invalid),
        };
        *req.uri_mut() = hyper::Uri::from_static(path);
        handle
            .controller
            .dispatch(self.active, client, chat, &req)
            .ok_or(Invalid)
    }
}

fn plain(response: Response<Vec<u8>>) -> Reply {
    Reply {
        response,
        mention: None,
    }
}
fn object<T: serde::de::DeserializeOwned>(bytes: &[u8]) -> Result<T, Invalid> {
    if bytes.len() > 256 || bytes.iter().find(|c| !c.is_ascii_whitespace()) != Some(&b'{') {
        return Err(Invalid);
    }
    serde_json::from_slice(bytes).map_err(|_| Invalid)
}

/// No registered assignments means no route, including for unauthenticated requests.
pub(crate) fn dispatch<R: Admissions>(
    entries: &mut [Entry<'_, '_, R>],
    client: &Client<'_, R>,
    chat: &mut Chat,
    req: Request<Vec<u8>>,
) -> Option<Reply> {
    if entries.is_empty() || !req.uri().path().starts_with(PREFIX) {
        return None;
    }
    Some(
        handle(entries, client, chat, req)
            .unwrap_or_else(|_| plain(response(StatusCode::FORBIDDEN, None, Vec::new()))),
    )
}
fn handle<R: Admissions>(
    entries: &mut [Entry<'_, '_, R>],
    client: &Client<'_, R>,
    chat: &mut Chat,
    req: Request<Vec<u8>>,
) -> Result<Reply, Invalid> {
    let origin = entries.first().ok_or(Invalid)?.active.origin;
    if entries.iter().any(|e| {
        e.active.origin != origin
            || !std::ptr::eq(e.active.desk.access.sessions.authority, client.authority)
    }) {
        return Err(Invalid);
    }
    Post {
        origin,
        request: &req,
    }
    .verify_view(client)?;
    let uri = req.uri().clone();
    let path = uri.path().strip_prefix(PREFIX).ok_or(Invalid)?;
    if let Some((token, action)) = path.split_once('/') {
        let entry = entries
            .iter_mut()
            .find(|e| e.handles.iter().any(|h| h.token == token))
            .ok_or(Invalid)?;
        return entry.action(client, chat, token, action, req);
    }
    let body = req.body();
    if matches!(path, "invite" | "cancel" | "accept" | "decline" | "revoke") {
        let change: SpaceAgentChange = object(body)?;
        let e = entries
            .iter_mut()
            .find(|e| e.permissions.contains(&change.ticket))
            .ok_or(Invalid)?;
        return e
            .permissions
            .dispatch(path, body, e.active, chat, client, e.config)
            .map(plain);
    }
    if !matches!(path, "catalog" | "access") {
        return Err(Invalid);
    }
    #[derive(serde::Deserialize)]
    #[serde(deny_unknown_fields)]
    struct Room {
        space: String,
    }
    let room = SpaceAgentRoom {
        space: object::<Room>(body)?.space,
    };
    let space = SharedSpaceId::parse(&room.space).ok_or(Invalid)?;
    let (access, _) = chat.select_for_session(client, &space, None)?.into_parts();
    let audience = hex(&audience_id(access.audience()));
    let mut catalog = SpaceAgentCatalog {
        audience: audience.clone(),
        own: Vec::new(),
        peers: Vec::new(),
    };
    let mut grants = SpaceAgentAccess {
        audience: audience.clone(),
        rows: Vec::new(),
    };
    for e in entries.iter_mut().filter(|e| e.allowed(client, &space)) {
        let (proof, _) = chat.select_for_session(client, &space, None)?.into_parts();
        if hex(&audience_id(proof.audience())) != audience {
            return Err(Invalid);
        }
        e.policy.observe(chat, proof)?;
        if path == "access" {
            let rows = e
                .permissions
                .access(body, e.active, chat, client, e.config)?;
            if rows.audience != audience {
                return Err(Invalid);
            }
            grants.rows.extend(rows.rows);
        } else if let Ok(handle) = e.issue(client, chat, &space, &audience) {
            if client.target.human == e.active.desk.access.owner.human {
                catalog.own.push(SpaceAgentOwn {
                    session: e.config.session.clone(),
                    handle,
                });
            } else {
                catalog.peers.push(handle);
            }
        }
    }
    if !chat.owns_selection(&access) || !access.alive() {
        return Err(Invalid);
    }
    Post {
        origin,
        request: &req,
    }
    .verify_view(client)?;
    if path == "access" {
        json(&grants).map(plain)
    } else {
        json(&catalog).map(plain)
    }
}
