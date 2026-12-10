use std::{
    io,
    process::Stdio,
    time::{Duration, Instant},
};

use serde_json::json;
use tokio::process::Command;
use vis_extension_test::Host;

async fn sample(path: &std::ffi::OsStr) -> io::Result<Duration> {
    let started = Instant::now();
    let mut child = Command::new(path)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .kill_on_drop(true)
        .spawn()?;
    let read = child
        .stdout
        .take()
        .ok_or_else(|| io::Error::other("Missing worker stdout."))?;
    let write = child
        .stdin
        .take()
        .ok_or_else(|| io::Error::other("Missing worker stdin."))?;
    let mut host = Host::new(read, write);
    host.hello().await?;
    let hello = started.elapsed();
    host.bind(json!({"tools":[{"id":"greet"}]})).await?;
    let request = host.call("one", "greet", json!({"name":"Ada"})).await?;
    if host.success(request).await? != "Hello, Ada!" {
        return Err(io::Error::other("Unexpected greeting."));
    }
    host.stop().await?;
    if !child.wait().await?.success() {
        return Err(io::Error::other("The worker exited with an error."));
    }
    Ok(hello)
}

#[tokio::main(flavor = "current_thread")]
async fn main() -> io::Result<()> {
    let path = std::env::args_os()
        .nth(1)
        .ok_or_else(|| io::Error::other("Supply the greet binary path."))?;
    let mut times = Vec::new();
    for _ in 0..21 {
        times.push(tokio::time::timeout(Duration::from_secs(5), sample(&path)).await??);
    }
    times.sort_unstable();
    println!(
        "{} bytes; spawn-to-hello median {:?}, min {:?}, max {:?} (n={})",
        std::fs::metadata(path)?.len(),
        times[times.len() / 2],
        times[0],
        times[times.len() - 1],
        times.len()
    );
    Ok(())
}
