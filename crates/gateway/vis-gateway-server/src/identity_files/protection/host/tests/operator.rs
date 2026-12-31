//! Exercise the serving gate with a controlling terminal and synthetic operator state.
use super::Host;
use std::fs::File;
use std::io::{self, IsTerminal, Write};
use std::os::unix::net::{UnixListener, UnixStream};
use std::process::{Command, Stdio};
use vis_contract::env::Var;

pub(crate) fn run(case: &str, child: impl Fn(&str) -> Command) {
    if case == "operator-worker" {
        UnixStream::connect("agent").unwrap();
        File::create_new(".profile").unwrap();
        File::options()
            .write(true)
            .open("/dev/tty")
            .unwrap()
            .write_all(b"worker")
            .unwrap();
        return;
    }
    if let Some(mode) = case.strip_prefix("operator-start-") {
        assert!(io::stdin().is_terminal());
        crate::main_with_startup(
            vec![
                "gateway".into(),
                "start".into(),
                format!("--identity={mode}"),
            ],
            |_, _, _| {
                assert!(child("operator-worker").status()?.success());
                Err(io::Error::other("control stopped before serving"))
            },
        )
        .unwrap();
        panic!("start bypassed the hook");
    }
    assert_eq!(case, "operator-boundary");
    // Disabled still calls the vacancy hook. Prove the same fixture observes
    // a child, startup-file mutation, agent connection and terminal output.
    for mode in ["auto", "local", "remote", "disabled"] {
        let host = Host::new("gate");
        let profile = host.dir.join(".profile");
        let agent = UnixListener::bind(host.dir.join("agent")).unwrap();
        agent.set_nonblocking(true).unwrap();
        let result = child(&format!("operator-start-{mode}"))
            .current_dir(&host.dir)
            .env(Var::Home.name(), &host.dir)
            .env(Var::VisHome.name(), &host.home)
            .env(Var::TmpDir.name(), &host.dir)
            .env(Var::LoginEnv.name(), "0")
            .stdin(Stdio::inherit())
            .output()
            .unwrap();
        assert_eq!(result.status.code(), Some(1), "{mode}: {result:?}");
        let error = String::from_utf8(result.stderr).unwrap();
        if mode == "disabled" {
            assert!(error.contains("control stopped before serving"), "{error}");
            assert!(profile.is_file());
            agent.accept().unwrap();
        } else {
            assert!(
                error.contains("separate worker identity"),
                "{mode}: {error}"
            );
            assert!(!profile.try_exists().unwrap());
            assert_eq!(
                agent.accept().unwrap_err().kind(),
                io::ErrorKind::WouldBlock
            );
        }
    }
}
