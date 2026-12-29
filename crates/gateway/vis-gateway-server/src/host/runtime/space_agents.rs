//! Session-local projection only. A Space ID in ctx does not authorize an operation.
use super::{Installed, SessionFacts, peer, retained::Lease};
#[cfg(any(target_os = "macos", target_os = "linux"))]
use crate::client_proof::session::steering::attachment::WorkerScope;
use std::{sync::Arc, time::Duration};
use tokio::sync::oneshot;
use vis_codec::id::SharedSpaceId;
use vis_store_sqlite::ownership::session::MAIN_OWNER;

pub(crate) trait WorkerDirectory: Send + Sync {
    fn assignment(&self, session: String) -> oneshot::Receiver<Option<u64>>;
    fn origins(&self, query: WorkerQuery, deliver: WorkerDelivery);
}

pub(super) struct Projection(pub WorkerQuery, pub Arc<dyn WorkerDirectory>);

type Enqueue = Box<dyn FnOnce(&[SharedSpaceId]) + Send>;
pub(crate) struct WorkerDelivery(Enqueue);

impl WorkerDelivery {
    /// Call synchronously inside Desk::project_origins, never after returning IDs.
    pub(crate) fn send(self, ids: &[SharedSpaceId]) {
        (self.0)(ids);
    }
}

#[derive(Clone)]
pub(crate) struct WorkerQuery {
    session: String,
    owner_row: String,
    runtime: String,
    root: String,
    epoch: u64,
    assignment: u64,
    lease: Lease,
}

const WAIT: Duration = Duration::from_secs(2);

impl Installed {
    pub(crate) fn install_worker_directory(
        &self,
        directory: Arc<dyn WorkerDirectory>,
    ) -> Result<(), Arc<dyn WorkerDirectory>> {
        self.retained.install_worker_directory(directory)
    }

    pub(super) async fn worker_query(
        &self,
        facts: &SessionFacts,
        lease: &Lease,
    ) -> Option<WorkerQuery> {
        let directory = self.retained.worker_directory()?;
        let session = &facts.session;
        let root = facts.root.clone()?;
        let assignment = tokio::time::timeout(WAIT, directory.assignment(session.id.clone()))
            .await
            .ok()?
            .ok()??;
        if !lease.current() || !super::project_work::current(facts) {
            return None;
        }
        Some(WorkerQuery {
            session: session.id.clone(),
            owner_row: session.owner_id.as_deref().unwrap_or(MAIN_OWNER).to_owned(),
            runtime: session.runtime_id.clone(),
            root,
            epoch: facts.project_epoch,
            assignment,
            lease: lease.clone(),
        })
    }
}

impl WorkerQuery {
    pub(crate) fn session(&self) -> &str {
        &self.session
    }

    #[cfg(any(target_os = "macos", target_os = "linux"))]
    pub(crate) fn with_scope<T>(&self, work: impl FnOnce(WorkerScope<'_>) -> T) -> T {
        work(WorkerScope {
            session: &self.session,
            owner_row: &self.owner_row,
            runtime: &self.runtime,
            root: &self.root,
            epoch: self.epoch,
            assignment: self.assignment,
            current: &|| self.lease.current() && !self.lease.released(),
            hand_over: &|send| self.lease.if_current(send),
        })
    }

    pub(super) fn project(
        self,
        directory: &dyn WorkerDirectory,
        mut ctx: peer::Context,
        enqueue: impl FnOnce(peer::Context) + Send + 'static,
    ) {
        if ctx.session.id != self.session
            || ctx.session.runtime.as_deref() != Some(&self.runtime)
            || !self.lease.current()
        {
            return;
        }
        directory.origins(
            self,
            WorkerDelivery(Box::new(move |ids| {
                if !ids.is_empty() {
                    let council = ctx.council.get_or_insert_with(|| peer::Council {
                        space_ids: Vec::new(),
                        pending: Vec::new(),
                    });
                    for id in ids {
                        if !council.space_ids.iter().any(|held| held == id.as_str()) {
                            council.space_ids.push(id.as_str().to_owned());
                        }
                    }
                }
                enqueue(ctx);
            })),
        );
    }
}

#[cfg(all(test, any(target_os = "macos", target_os = "linux")))]
mod tests {
    use super::super::{SessionContext, retained::Cache};
    use super::*;

    const ROOM: &str = "space:0123456789abcdef0123456789abcdef";

    fn query(cache: &Cache) -> WorkerQuery {
        WorkerQuery {
            session: "s".into(),
            owner_row: "row".into(),
            runtime: "toy".into(),
            root: "/project".into(),
            epoch: super::super::project_work::generation("s"),
            assignment: 4,
            lease: cache.checkout("s").0,
        }
    }

    struct Directory;
    impl WorkerDirectory for Directory {
        fn assignment(&self, _: String) -> oneshot::Receiver<Option<u64>> {
            let (send, receive) = oneshot::channel();
            send.send(Some(4)).unwrap();
            receive
        }
        fn origins(&self, query: WorkerQuery, deliver: WorkerDelivery) {
            assert_eq!(query.session(), "s");
            query.with_scope(|scope| {
                assert_eq!(scope.assignment, 4);
                assert_eq!(scope.owner_row, "row");
                assert!((scope.current)());
                let mut send = Some(deliver);
                (scope.hand_over)(&mut || {
                    let room = SharedSpaceId::parse(ROOM).unwrap();
                    send.take().unwrap().send(&[room.clone(), room]);
                });
            });
        }
    }

    #[tokio::test]
    async fn private_origins_leave_public_facts_and_local_pending_alone() {
        let cache = Cache::default();
        let query = query(&cache);
        let mut data = SessionContext::live(
            "s",
            Some("toy".into()),
            None,
            peer::Access::default(),
            vec![],
        )
        .unwrap();
        data.set_council(
            vec!["local".into()],
            vec![peer::DueReply {
                entry_id: 1,
                thread_id: 1,
                author_session_id: "a".into(),
                due_iteration: 2,
            }],
        );
        let public = data.public_facts();
        let (send, receive) = oneshot::channel();
        query.project(&Directory, data.runtime(), move |ctx| {
            send.send(ctx).unwrap()
        });
        let ctx = receive.await.unwrap();
        assert_eq!(public.council.unwrap().space_ids, ["local"]);
        let council = ctx.council.unwrap();
        assert_eq!(council.space_ids, ["local", ROOM]);
        assert_eq!(council.pending.len(), 1);
        assert_eq!(council.pending.first().unwrap().entry_id, 1);
    }

    #[test]
    fn checkout_between_request_and_handoff_blocks_the_old_delivery() {
        struct Replace(Cache);
        impl WorkerDirectory for Replace {
            fn assignment(&self, _: String) -> oneshot::Receiver<Option<u64>> {
                unreachable!()
            }
            fn origins(&self, query: WorkerQuery, delivery: WorkerDelivery) {
                query.with_scope(|scope| {
                    assert!((scope.current)());
                    let (_new, _) = self.0.checkout(scope.session);
                    let mut delivery = Some(delivery);
                    (scope.hand_over)(&mut || {
                        delivery
                            .take()
                            .unwrap()
                            .send(&[SharedSpaceId::parse(ROOM).unwrap()])
                    });
                });
            }
        }
        let directory = Replace(Cache::default());
        let worker = query(&directory.0);
        let ctx = SessionContext::live(
            "s",
            Some("toy".into()),
            None,
            peer::Access::default(),
            vec![],
        )
        .unwrap()
        .runtime();
        worker.project(&directory, ctx, |_| panic!("sent after checkout"));
    }

    #[test]
    fn superseded_and_released_workers_cannot_receive_origins() {
        let cache = Cache::default();
        let old = query(&cache);
        let new = query(&cache);
        cache.release("s");
        for query in [old, new] {
            query.with_scope(|scope| {
                assert!(!(scope.current)());
                (scope.hand_over)(&mut || panic!("retired worker"));
            });
            let ctx = SessionContext::live(
                "s",
                Some("toy".into()),
                None,
                peer::Access::default(),
                vec![],
            )
            .unwrap()
            .runtime();
            query.project(&Directory, ctx, |_| panic!("retired delivery"));
        }
    }
}
