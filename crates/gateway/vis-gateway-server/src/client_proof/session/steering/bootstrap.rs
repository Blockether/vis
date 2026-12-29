//! One explicitly installed, exclusive host per assignment. No startup hook.
pub(crate) mod controller;
pub(crate) mod registry;
use super::{
    Admissions, Client, Desk, Invalid, Sessions, SharedSpaceId, SteeringStorage,
    delivery::{Delivery, Host, Route, Routes},
    executor::actions::{self, Offer},
    mention::Mention,
    scope_key, session,
};
use crate::client_proof::portal::steering::{Dispatcher, Path as Action, Reply, Scope};
use crate::store::project_admin::note_share::desk::Desk as Chat;
use std::{num::NonZeroU64, path::Path};

/// Supplied by the launcher after fencing the previous executor. Never derive
/// the generation from the database, wall clock, or an HTTP request.
pub(crate) struct Assignment<'a, 'p> {
    pub session: &'a str,
    pub personal: Option<session::PersonalPin<'a>>,
    pub database: &'p Path,
    pub anchor: &'p Path,
    pub executor: NonZeroU64,
}

pub(crate) struct Service<'a, R> {
    directory: Arc<Directory>,
    active: Option<Box<Running<'a, R>>>,
}
impl<R> Default for Service<'_, R> {
    fn default() -> Self {
        Self {
            directory: Arc::default(),
            active: None,
        }
    }
}
pub(crate) struct Running<'a, R> {
    desk: Desk<'a, R>,
    routes: Routes<'a>,
    generation: Arc<()>,
    directory: Arc<Directory>,
    requests: mpsc::Receiver<Query>,
    origin: &'a str,
}
impl<'a, R: Admissions> Service<'a, R> {
    pub(crate) fn install(
        &mut self,
        sessions: &'a Sessions<'a, R>,
        owner: &Client<'_, R>,
        host: &'a Host<'a>,
        assignment: Assignment<'a, '_>,
        origin: &'a str,
        routes: Vec<Route<'a>>,
    ) -> Result<(), Invalid> {
        if self.active.is_some()
            || !std::ptr::eq(owner.authority, sessions.authority)
            || assignment.session.is_empty()
        {
            return Err(Invalid);
        }
        let uri = origin.parse::<hyper::Uri>().map_err(|_| Invalid)?;
        let authority = uri.authority().ok_or(Invalid)?;
        if authority.as_str().contains('@') || origin != format!("https://{authority}") {
            return Err(Invalid);
        }
        let key = scope_key(owner.target, assignment.session, assignment.personal);
        let mut storage = SteeringStorage::open(
            assignment.database,
            assignment.anchor,
            owner.target.gateway,
            key,
        )
        .map_err(|_| Invalid)?;
        storage
            .require_fresh(assignment.executor)
            .map_err(|_| Invalid)?;
        let desk = Desk::open(
            sessions,
            owner,
            assignment.session,
            assignment.personal,
            host,
            storage,
            assignment.executor,
        )?;
        self.launch(desk, owner, origin, routes)
    }
    /// A separately provisioned pair of roots is mandatory. Never initialize on open failure.
    pub(crate) fn reopen(
        &mut self,
        sessions: &'a Sessions<'a, R>,
        owner: &Client<'_, R>,
        host: &'a Host<'a>,
        roots: &crate::identity_files::bootstrap::AssignmentRoots,
        assignment: &super::operator::Assignment,
        origin: &'a str,
    ) -> Result<(), Invalid> {
        if self.active.is_some()
            || !std::ptr::eq(owner.authority, sessions.authority)
            || !super::operator::canonical_origin(origin)
        {
            return Err(Invalid);
        }
        owner
            .authority
            .interactive(owner.credential, owner.target, owner.parties, |_| ())?;
        let key = scope_key(owner.target, &assignment.session, None);
        let mut storage = roots.open(owner.target.gateway, key).map_err(|_| Invalid)?;
        let executor = storage.next_executor().map_err(|_| Invalid)?;
        let desk = Desk::open(
            sessions,
            owner,
            &assignment.session,
            None,
            host,
            storage,
            executor,
        )?;
        self.launch(desk, owner, origin, Vec::new())
    }
    fn launch(
        &mut self,
        mut desk: Desk<'a, R>,
        owner: &Client<'_, R>,
        origin: &'a str,
        routes: Vec<Route<'a>>,
    ) -> Result<(), Invalid> {
        let host = desk.access.host;
        let routes = host.configure(&mut desk, owner, routes)?;
        let (sender, requests) = mpsc::channel(32);
        *self.directory.0.lock().map_err(|_| Invalid)? = Some(sender);
        self.active = Some(Box::new(Running {
            generation: Arc::new(()),
            directory: self.directory.clone(),
            requests,
            desk,
            routes,
            origin,
        }));
        Ok(())
    }
    pub(crate) fn stop(&mut self) {
        self.active = None;
        if let Ok(mut channel) = self.directory.0.lock() {
            *channel = None;
        }
    }
    pub(crate) fn running(&mut self) -> Option<&mut Running<'a, R>> {
        self.active.as_deref_mut()
    }
}

#[derive(Default)]
pub(crate) struct Slot {
    offer: Option<Offer>,
    generation: std::sync::Weak<()>,
    login: Option<crate::client_proof::credentials::Login>,
}
/// A trusted, per-login selection. Never resolve a session from request JSON.
pub(crate) struct Selection<'a> {
    pub space: &'a SharedSpaceId,
    pub message: Option<i64>,
    pub slot: &'a mut Slot,
}
impl<'a, R: Admissions> Running<'a, R> {
    pub(crate) fn with_desk<T>(&mut self, work: impl FnOnce(&mut Desk<'a, R>) -> T) -> T {
        work(&mut self.desk)
    }
    /// Refresh standing grants without recreating the assignment or its executor.
    pub(crate) fn configure(
        &mut self,
        owner: &Client<'_, R>,
        routes: Vec<Route<'a>>,
    ) -> Result<(), Invalid> {
        let host = self.desk.access.host;
        self.routes = host.configure(&mut self.desk, owner, routes)?;
        self.generation = Arc::new(());
        Ok(())
    }
    pub(crate) fn dispatch(
        &mut self,
        client: &Client<'_, R>,
        chat: &mut Chat,
        selected: Selection<'_>,
        request: &hyper::Request<Vec<u8>>,
    ) -> Option<Reply> {
        if !std::ptr::eq(client.authority, self.desk.access.sessions.authority) {
            return None;
        }
        let agent = actions::agent(selected.space, self.desk.ledger.scope());
        let mut route_pin = None;
        let reply = Dispatcher::installed(self.origin, client).dispatch(request, |path| {
            Some(match path {
                Action::Read => Scope::Read {
                    chat,
                    space: selected.space,
                    agent: &agent,
                },
                Action::Offer | Action::Ask => {
                    let slot = selected.slot;
                    if !slot.generation.ptr_eq(&Arc::downgrade(&self.generation))
                        || !slot
                            .login
                            .as_ref()
                            .is_some_and(|login| login.matches(client.credential))
                        || slot.offer.as_ref().is_some_and(|offer| {
                            &offer.target().space != selected.space
                                || offer.target().message != selected.message
                        })
                    {
                        *slot = Slot::default();
                    }
                    let Ok(pin) = self.routes.ready(&mut self.desk, client, selected.space) else {
                        *slot = Slot::default();
                        return None;
                    };
                    route_pin = Some(pin);
                    slot.generation = Arc::downgrade(&self.generation);
                    slot.login = Some(client.credential.login());
                    Scope::Send {
                        desk: &mut self.desk,
                        chat,
                        space: selected.space,
                        message: selected.message,
                        slot: &mut slot.offer,
                    }
                }
            })
        });
        drop(route_pin);
        reply
    }
    /// A failed claim leaves queued work with the caller. Never retry a started job.
    pub(crate) async fn execute(
        &mut self,
        client: &Client<'_, R>,
        chat: &mut Chat,
        mention: &Mention,
    ) -> Result<Option<Delivery>, Invalid> {
        let permit = self
            .routes
            .authorize(&mut self.desk, client, mention.request())?;
        let Some(result) = self.desk.execute(client, &permit).await? else {
            return Ok(None);
        };
        match result.publish(&mut self.desk, client, chat) {
            Ok(delivery) => Ok(Some(delivery)),
            Err(error) => {
                self.desk.stopped(result.run(), super::Stop::Unpublished)?;
                Err(error)
            }
        }
    }
}
use crate::host::runtime::space_agents::{WorkerDelivery, WorkerDirectory, WorkerQuery};
use std::sync::Arc;
use tokio::sync::{mpsc, oneshot};

enum Query {
    Assignment(String, oneshot::Sender<Option<u64>>),
    Origins(WorkerQuery, WorkerDelivery),
}
#[derive(Default)]
struct Directory(std::sync::Mutex<Option<mpsc::Sender<Query>>>);
impl Directory {
    fn submit(&self, query: Query) {
        if let Ok(channel) = self.0.lock()
            && let Some(sender) = channel.as_ref()
        {
            let _ = sender.try_send(query);
        }
    }
}
impl WorkerDirectory for Directory {
    fn assignment(&self, session: String) -> oneshot::Receiver<Option<u64>> {
        let (tx, rx) = oneshot::channel();
        self.submit(Query::Assignment(session, tx));
        rx
    }
    fn origins(&self, query: WorkerQuery, deliver: WorkerDelivery) {
        self.submit(Query::Origins(query, deliver));
    }
}
impl<R: Admissions> Running<'_, R> {
    /// A stopped assignment drops its queue. A new host never inherits queries.
    pub(crate) fn directory(&self) -> Arc<dyn WorkerDirectory> {
        self.directory.clone()
    }
    pub(crate) fn serve_one(&mut self, chat: &mut Chat) -> bool {
        let Ok(query) = self.requests.try_recv() else {
            return false;
        };
        let access = &self.desk.access;
        match query {
            Query::Assignment(id, tx) => {
                let epoch = (id == access.id)
                    .then(|| access.sessions.store.steering_assignment(&id).ok())
                    .flatten();
                let _ = tx.send(epoch);
            }
            Query::Origins(query, delivery) => {
                if query.session() == access.id {
                    let _ = query.with_scope(|scope| {
                        self.desk
                            .project_origins(chat, scope, |ids| delivery.send(ids))
                    });
                }
            }
        }
        true
    }
}
