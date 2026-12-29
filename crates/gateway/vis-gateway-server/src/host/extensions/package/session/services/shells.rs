//! The timed shells of the tool calls that run in one worker.

use std::{
    collections::{HashMap, VecDeque},
    sync::{Arc, Weak},
};
use tokio::sync::oneshot;
use vis_codec::lock::Lock;
use vis_contract::worker::CallId;
use vis_gateway_core::{
    ApiError, Gateway,
    services::{ExtensionShell, ShellCall, ShellReply, WorkCall},
};

/// How many ended calls to remember. A start can come in after the end of its call.
const ENDED: usize = 32;

/// A call that ends without a result leaves nobody to read its shells, so they end too.
/// A shell without a time limit, such as a REPL, can serve later calls and stays.
pub(in super::super) struct Shells {
    gateway: Weak<Gateway>,
    session: Option<String>,
    calls: Lock<Calls>,
}

#[derive(Default)]
struct Calls {
    running: HashMap<CallId, Vec<String>>,
    ended: VecDeque<Ended>,
}

struct Ended {
    call: CallId,
    /// The shells that the call left running on purpose.
    left: Vec<String>,
}

/// The shells of one running call.
pub(in super::super) struct CallShells {
    shells: Arc<Shells>,
    call: CallId,
    has_result: bool,
}

impl Shells {
    pub(super) fn new(gateway: Weak<Gateway>, session: Option<String>) -> Arc<Self> {
        Arc::new(Self {
            gateway,
            session,
            calls: Lock::default(),
        })
    }

    pub(in super::super) fn begin(self: &Arc<Self>, call: CallId) -> CallShells {
        self.calls.lock().running.insert(call.clone(), Vec::new());
        CallShells {
            shells: Arc::clone(self),
            call,
            has_result: false,
        }
    }

    /// Start a timed shell for a call. The start goes on when the call ends first: only its
    /// answer names the shell to stop.
    pub(super) async fn start(
        self: &Arc<Self>,
        call: CallId,
        caller: ExtensionShell,
        start: ShellCall,
    ) -> Result<ShellReply, ApiError> {
        let gone = || ApiError::new(503, "shell-unavailable", "The gateway stops.");
        let (gateway, session) = self.host().ok_or_else(gone)?;
        let shells = Arc::clone(self);
        let (send, answer) = oneshot::channel();
        crate::server::spawn(Box::pin(async move {
            let host = &gateway.services().shell;
            let reply = host.extension_shell(session, caller, start).await;
            if let Ok(ShellReply::Process(process)) = &reply {
                shells.started(&call, process.result.id.clone());
            }
            let _ = send.send(reply);
        }));
        answer.await.map_err(|_| gone())?
    }

    fn host(&self) -> Option<(Arc<Gateway>, String)> {
        Some((self.gateway.upgrade()?, self.session.clone()?))
    }

    fn started(&self, call: &CallId, id: String) {
        let mut calls = self.calls.lock();
        // The same command joins a shell that runs. It stays with the call that left it.
        if calls.ended.iter().any(|ended| ended.left.contains(&id)) {
            return;
        }
        if let Some(ids) = calls.running.get_mut(call) {
            ids.push(id);
            return;
        }
        let is_late = calls.ended.iter().any(|ended| ended.call == *call);
        drop(calls);
        if is_late {
            self.stop(vec![id]);
        }
    }

    fn end(&self, call: &CallId, has_result: bool) {
        let mut calls = self.calls.lock();
        let ids = calls.running.remove(call).unwrap_or_default();
        let (left, stopped) = if has_result {
            (ids, Vec::new())
        } else {
            let is_shared = |id: &String| calls.running.values().any(|ids| ids.contains(id));
            let stopped = ids.into_iter().filter(|id| !is_shared(id)).collect();
            (Vec::new(), stopped)
        };
        if calls.ended.len() == ENDED {
            calls.ended.pop_front();
        }
        let call = call.clone();
        calls.ended.push_back(Ended { call, left });
        drop(calls);
        self.stop(stopped);
    }

    fn stop(&self, ids: Vec<String>) {
        let Some((gateway, session)) = self.host().filter(|_| !ids.is_empty()) else {
            return;
        };
        crate::server::spawn(Box::pin(async move {
            let host = &gateway.services().shell;
            let ended = host.work(session.clone(), WorkCall::WaiterEnded(ids)).await;
            if let Err(error) = ended {
                glog!(session = session; "Cannot stop the shells of an ended tool call: {error:?}");
            }
        }));
    }
}

impl CallShells {
    pub(in super::super) fn has_result(&mut self) {
        self.has_result = true;
    }
}

impl Drop for CallShells {
    fn drop(&mut self) {
        self.shells.end(&self.call, self.has_result);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::host::extensions::package::session::Extensions;
    use serde_json::{Value, json};
    use tokio::sync::{Notify, mpsc};
    use vis_contract::{services::Arguments, worker::Operation};
    use vis_gateway_core::{
        Config, Ports,
        ports::Readiness,
        services::{ApiFuture, Services, ShellHost, ShellProcess, ShellStart, WorkAnswer},
        testing::{CountedIds, InlineSpawner, ManualClock},
    };
    use vis_tools::worker::runtime::{RuntimeFuture, RuntimeWorker};

    /// A shell whose id is its command.
    struct Host {
        stopped: mpsc::UnboundedSender<Vec<String>>,
        starts: Notify,
    }

    impl ShellHost for Host {
        fn extension_shell<'a>(
            &'a self,
            _: String,
            _: ExtensionShell,
            call: ShellCall,
        ) -> ApiFuture<'a, ShellReply> {
            Box::pin(async move {
                let ShellCall::Start(start) = call else {
                    unreachable!()
                };
                if start.command == "slow" {
                    self.starts.notified().await;
                }
                let row = json!({"already_running":false,"command":"","cwd":"/","id":start.command,
                    "idle_ms":0,"pid":1,"shell":"bash","stage":"run","started_at":0,
                    "status":"running","uptime_ms":0,"waiting_for_input":false});
                Ok(ShellReply::Process(Box::new(ShellProcess {
                    result: serde_json::from_value(row).unwrap(),
                    name: "shell".into(),
                    session_id: "session".into(),
                })))
            })
        }

        fn work<'a>(&'a self, session: String, call: WorkCall) -> ApiFuture<'a, WorkAnswer> {
            assert_eq!(session, "session");
            let WorkCall::WaiterEnded(ids) = call else {
                unreachable!()
            };
            self.stopped.send(ids).unwrap();
            Box::pin(async { Ok(WorkAnswer::Ended) })
        }
    }

    type Stopped = mpsc::UnboundedReceiver<Vec<String>>;

    fn setup() -> (Arc<Gateway>, Arc<Host>, Arc<Shells>, Stopped) {
        let (send, stopped) = mpsc::unbounded_channel();
        let host = Arc::new(Host {
            stopped: send,
            starts: Notify::new(),
        });
        let gateway = Arc::new(Gateway::with_services(
            Config::default(),
            Ports {
                clock: Arc::new(ManualClock::default()),
                random: Arc::new(CountedIds::default()),
                spawner: Arc::new(InlineSpawner),
            },
            Readiness::Ready,
            Services {
                shell: host.clone(),
                ..Services::default()
            },
        ));
        let shells = Shells::new(Arc::downgrade(&gateway), Some("session".into()));
        (gateway, host, shells, stopped)
    }

    async fn start(shells: &Arc<Shells>, call: &str, command: &str) {
        let start = ShellCall::Start(ShellStart {
            command: command.into(),
            timeout: Some(900.0),
            ..ShellStart::default()
        });
        shells
            .start(CallId(call.into()), ExtensionShell::default(), start)
            .await
            .unwrap();
    }

    #[tokio::test]
    async fn a_call_without_a_result_stops_the_shells_that_nobody_else_holds() {
        let (_gateway, host, shells, mut stopped) = setup();
        let begin = |call: &str| shells.begin(CallId(call.into()));

        let mut first = begin("first");
        start(&shells, "first", "job").await;
        first.has_result();
        drop(first);

        // "job" stays for the call that left it, and "both" for the call that still runs.
        let (second, third) = (begin("second"), begin("third"));
        for command in ["job", "tests", "both"] {
            start(&shells, "second", command).await;
        }
        start(&shells, "third", "both").await;
        drop(second);
        assert_eq!(stopped.recv().await.unwrap(), ["tests"]);
        drop(third);
        assert_eq!(stopped.recv().await.unwrap(), ["both"]);

        // The end of the call comes while the host still starts the shell.
        let fourth = begin("fourth");
        {
            let mut late = std::pin::pin!(start(&shells, "fourth", "slow"));
            tokio::select! {
                biased;
                () = &mut late => panic!("the start did not wait"),
                () = tokio::task::yield_now() => {}
            }
        }
        drop(fourth);
        host.starts.notify_one();
        assert_eq!(stopped.recv().await.unwrap(), ["slow"]);
        assert!(stopped.try_recv().is_err());
    }

    #[tokio::test]
    async fn a_tool_call_that_is_stopped_or_hangs_stops_its_shell_and_a_finished_one_does_not() {
        struct Peer(Arc<Shells>);
        impl RuntimeWorker for Peer {
            fn abort(&self) {}
            fn request(&self, op: Operation) -> RuntimeFuture<'_, Value> {
                let Operation::Call(call) = op else {
                    unreachable!()
                };
                Box::pin(async move {
                    start(&self.0, &call.call.0, &call.target).await;
                    if call.target == "hang" {
                        std::future::pending::<()>().await;
                    }
                    Ok(json!("passed"))
                })
            }
        }
        let (_gateway, _, shells, mut stopped) = setup();
        let tools = json!([
            {"id":"pass"},
            {"id":"hang"},
        ]);
        let peer = Box::new(Peer(shells.clone()));
        let extensions = Extensions::with_tools(tools, peer, Some(shells));
        let call = |name| extensions.call(name, Arguments::default());
        assert_eq!(call("fixture/pass").await.unwrap(), "passed");
        let limit = std::time::Duration::from_millis(50);
        assert!(
            tokio::time::timeout(limit, call("fixture/hang"))
                .await
                .is_err()
        );
        assert_eq!(stopped.recv().await.unwrap(), ["hang"]);

        // Nobody stops this one, so the host does.
        let late = extensions
            .call_within("fixture/hang", Arguments::default(), limit)
            .await;
        let late = late.unwrap_err().envelope().to_string();
        assert!(late.contains("did not end within"), "{late}");
        assert_eq!(stopped.recv().await.unwrap(), ["hang"]);
        assert!(stopped.try_recv().is_err());
    }
}
