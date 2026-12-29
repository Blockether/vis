//! The login shell of the person answers while the gateway already serves. A reader that needs
//! a variable which only that shell can give waits here. A process that reads no login shell
//! never waits.

use super::Var;
use std::{
    sync::{
        Condvar, Mutex, OnceLock, PoisonError,
        atomic::{AtomicBool, Ordering},
    },
    task::{Context, Poll, Waker},
};

static GATE: OnceLock<Gate> = OnceLock::new();

#[derive(Default)]
struct Gate {
    is_open: AtomicBool,
    waiting: Mutex<Vec<Waker>>,
    opened: Condvar,
}

impl Gate {
    fn open(&self) {
        let mut waiting = self.waiting.lock().unwrap_or_else(PoisonError::into_inner);
        self.is_open.store(true, Ordering::Release);
        for waker in waiting.drain(..) {
            waker.wake();
        }
        self.opened.notify_all();
    }

    fn wait(&self) {
        let waiting = self.waiting.lock().unwrap_or_else(PoisonError::into_inner);
        let _open = self
            .opened
            .wait_while(waiting, |_| !self.is_open.load(Ordering::Acquire));
    }

    fn poll(&self, cx: &Context<'_>) -> Poll<()> {
        let mut waiting = self.waiting.lock().unwrap_or_else(PoisonError::into_inner);
        if self.is_open.load(Ordering::Acquire) {
            return Poll::Ready(());
        }
        if !waiting.iter().any(|waker| waker.will_wake(cx.waker())) {
            waiting.push(cx.waker().clone());
        }
        Poll::Pending
    }
}

/// Lets the readers go on when it goes out of scope, also after a panic.
#[derive(Debug)]
#[must_use]
pub struct Pending(());

impl Drop for Pending {
    fn drop(&mut self) {
        if let Some(gate) = GATE.get() {
            gate.open();
        }
    }
}

/// Readers wait from now on. The holder of [`Pending`] has the limit: it must drop it in time.
/// `None` when this process already read its login shell.
pub fn begin() -> Option<Pending> {
    GATE.set(Gate::default()).ok().map(|()| Pending(()))
}

/// Let the readers go on without the shell: this process ends.
pub fn give_up() {
    if let Some(gate) = gate() {
        gate.open();
    }
}

fn gate() -> Option<&'static Gate> {
    GATE.get()
        .filter(|gate| !gate.is_open.load(Ordering::Acquire))
}

/// Whether the login shell has not answered yet.
#[must_use]
pub fn is_pending() -> bool {
    gate().is_some()
}

/// Whether this process reads its login shell, also when that shell already answered.
#[must_use]
pub fn is_read() -> bool {
    GATE.get().is_some()
}

/// Hold this thread until the login shell answered.
pub fn wait() {
    if let Some(gate) = gate() {
        gate.wait();
    }
}

/// Hold this task until the login shell answered.
pub async fn ready() {
    if let Some(gate) = gate() {
        std::future::poll_fn(|cx| gate.poll(cx)).await;
    }
}

/// Whether a gateway takes this variable from the login shell. The state of a shell or a
/// terminal, the folders of the gateway and the names of Vis stay as the process has them.
#[must_use]
pub fn gives(name: &str) -> bool {
    !(super::is_own(name)
        || name.starts_with("XPC_")
        || name.starts_with("TERM")
        || matches!(
            Var::of(name),
            Some(
                Var::LastArgument
                    | Var::Pwd
                    | Var::OldPwd
                    | Var::ShellLevel
                    | Var::Home
                    | Var::User
                    | Var::LogName
                    | Var::Shell
                    | Var::TmpDir
                    | Var::Ps1
                    | Var::Ps2
                    | Var::Ps4
                    | Var::PromptCommand
                    | Var::Columns
                    | Var::Lines
                    | Var::ColorTerm
                    | Var::ItermSessionId
                    | Var::Tmux
                    | Var::TmuxPane
                    | Var::Sty
                    | Var::Window
                    | Var::OsLogRateLimit
            )
        ))
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::{sync::Arc, thread, time::Duration};

    #[test]
    fn a_waiting_thread_and_a_waiting_task_go_on_when_the_shell_answered() {
        let gate = Arc::new(Gate::default());
        let mut cx = Context::from_waker(Waker::noop());
        assert!(gate.poll(&cx).is_pending());
        assert!(gate.poll(&cx).is_pending());
        assert_eq!(gate.waiting.lock().unwrap().len(), 1, "one waker each");
        let held = thread::spawn({
            let gate = gate.clone();
            move || gate.wait()
        });
        thread::sleep(Duration::from_millis(20));
        assert!(!held.is_finished());
        gate.open();
        held.join().unwrap();
        gate.wait();
        cx = Context::from_waker(Waker::noop());
        assert!(gate.poll(&cx).is_ready());
    }

    #[test]
    fn a_process_without_a_login_shell_never_waits() {
        assert!(!is_pending());
        wait();
        assert_eq!(
            Var::Lang.os(),
            super::super::filled(std::env::var_os("LANG"))
        );
    }

    #[test]
    fn the_state_of_the_process_does_not_come_from_the_shell() {
        for name in [
            "HOME",
            "VIS_HOME",
            "vis_home",
            "TERM_PROGRAM",
            "SHLVL",
            "TMPDIR",
        ] {
            assert!(!gives(name), "{name}");
        }
        assert!(gives("PATH") && gives("JAVA_HOME") && gives("MY_API_KEY"));
    }
}
