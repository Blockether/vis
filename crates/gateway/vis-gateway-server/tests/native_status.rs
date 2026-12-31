//! Only an explicitly launched CLI may consume the anonymous status channel.
#![cfg(any(target_os = "macos", target_os = "linux"))]
use std::process::{Command, Stdio};

fn command() -> Command {
    let mut command = Command::new(env!("CARGO_BIN_EXE_vis"));
    command.env_clear().args(["gateway", "status", "--native"]);
    command
}

#[test]
fn no_channel_never_falls_back_to_discovery() {
    let output = command().stdin(Stdio::null()).output().unwrap();
    assert!(!output.status.success());
    assert!(output.stdout.is_empty());
    assert!(!String::from_utf8_lossy(&output.stderr).contains("gateway stopped"));
}

#[cfg(feature = "identity-bootstrap")]
#[test]
fn native_status_consumes_only_a_complete_reply() {
    use std::{
        io::{Read, Write},
        os::{fd::OwnedFd, unix::net::UnixStream},
        time::Duration,
    };
    let reply = [1u8; 64];
    for size in [64, 63, 65] {
        let (mut host, peer) = UnixStream::pair().unwrap();
        host.set_read_timeout(Some(Duration::from_secs(5))).unwrap();
        let child = command()
            .stdin(Stdio::from(OwnedFd::from(peer)))
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .unwrap();
        let mut request = Vec::new();
        (&host).take(2).read_to_end(&mut request).unwrap();
        assert_eq!(request, [1]);
        host.write_all(&vec![1; size]).unwrap();
        drop(host);
        let output = child.wait_with_output().unwrap();
        if size == reply.len() {
            assert!(
                output.status.success(),
                "{}: {}",
                output.status,
                String::from_utf8_lossy(&output.stderr)
            );
            let id = "01".repeat(32);
            assert_eq!(
                output.stdout,
                format!("Gateway: {id}\nAuthenticated native device: {id}\n").as_bytes()
            );
        } else {
            assert!(!output.status.success());
            assert!(output.stdout.is_empty());
        }
    }
}
