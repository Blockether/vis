use super::*;
use crate::store::{
    backend::Backend,
    project_admin::{Execution, ProjectAdmin, ProjectStore, Right},
};
use vis_crypto::genesis::HumanId;

pub(super) const LEFT: &str = "11111111-2222-4333-8444-555555555555";
pub(super) const RIGHT: &str = "11111111-2222-4333-8444-555555555556";

pub(super) struct Projects {
    rt: tokio::runtime::Runtime,
    admin: ProjectAdmin,
    requests: ProjectStore,
    thread: std::thread::JoinHandle<()>,
    humans: [HumanId; 2],
}
impl Projects {
    pub(super) fn open(dir: &Path, gateway: IdentityId) -> Self {
        use std::os::unix::fs::DirBuilderExt;
        fs::DirBuilder::new()
            .mode(0o700)
            .create(dir.join("council"))
            .unwrap();
        let rt = tokio::runtime::Builder::new_current_thread()
            .enable_all()
            .build()
            .unwrap();
        let (requests, admin, thread) = rt
            .block_on(ProjectAdmin::fixture(
                Backend::SqliteMemory,
                dir.to_owned(),
                gateway,
            ))
            .unwrap();
        let humans = [3, 7].map(|seed| {
            crate::client_proof::tests::verified_genesis(Kind::Human, pair(seed), pair(seed + 1))
                .human_id()
                .unwrap()
        });
        Self {
            rt,
            admin,
            requests,
            thread,
            humans,
        }
    }
    pub(super) fn issue(
        &mut self,
        index: usize,
        project: &'static str,
        right: Right,
    ) -> Option<Execution> {
        let offer = self
            .rt
            .block_on(self.admin.appoint(
                self.humans[index],
                project,
                u64::MAX,
                vec![(right, u64::MAX)],
            ))
            .unwrap();
        self.rt
            .block_on(self.requests.call(move |mut requests| {
                let mut result = None;
                council::with_clients(|clients| {
                    let pin = requests
                        .accept(clients.client(index), project, &offer)
                        .unwrap();
                    assert!(
                        requests
                            .execution(&clients.client(1 - index), project, &pin)
                            .is_err()
                    );
                    result = requests
                        .execution(&clients.client(index), project, &pin)
                        .ok();
                });
                Ok(result)
            }))
            .unwrap()
    }
    pub(super) fn withdraw(&mut self, index: usize, project: &str) {
        self.rt
            .block_on(self.admin.withdraw(self.humans[index], project))
            .unwrap();
    }
    pub(super) fn close(self, execution: &Execution, target: Target) {
        let guard = execution.guard(target, LEFT).unwrap();
        let (ready, started) = std::sync::mpsc::sync_channel(0);
        let (done, finished) = std::sync::mpsc::channel();
        let closing = std::thread::spawn(move || {
            ready.send(()).unwrap();
            drop(self.admin);
            done.send(()).unwrap();
        });
        started.recv().unwrap();
        let early = finished.recv_timeout(std::time::Duration::from_millis(100));
        drop(guard);
        closing.join().unwrap();
        assert_eq!(early, Err(std::sync::mpsc::RecvTimeoutError::Timeout));
        assert!(execution.guard(target, LEFT).is_err());
        drop(self.requests);
        self.thread.join().unwrap();
    }
}
