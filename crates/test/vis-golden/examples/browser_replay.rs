//! Line transport for the browser test. Diagnostics go to stderr.

use serde_json::Value;
use std::{
    io::{self, BufRead, Write},
    path::Path,
};
use vis_golden::{Options, Result, replay_with};

fn main() -> Result<()> {
    let args: Vec<_> = std::env::args().skip(1).collect();
    let [fixture, origin, home, token] = &args[..] else {
        return Err("usage: browser_replay FIXTURE ORIGIN TEST_HOME TOKEN_FILE".into());
    };
    let stdin = io::stdin().lock();
    let mut replies = stdin.lines();
    let mut stdout = io::stdout().lock();
    let summary = replay_with(
        Path::new(fixture),
        &Options {
            base_url: origin,
            shadow_home: Path::new(home),
            workspace: &Path::new(home).join("workspace"),
            token_file: Some(Path::new(token)),
        },
        io::stderr().lock(),
        |request| {
            serde_json::to_writer(&mut stdout, &request)?;
            writeln!(stdout)?;
            stdout.flush()?;
            let line = replies.next().ok_or("browser transport closed")??;
            let reply: Value = serde_json::from_str(&line)?;
            if let Some(error) = reply["error"].as_str() {
                return Err(error.to_owned().into());
            }
            let mut observed = reply["reply"].clone();
            if let Some(body) = observed.get_mut("body")
                && let Some(source) = body.get("json_source").and_then(Value::as_str)
            {
                let json = serde_json::from_str::<Value>(source)?;
                *body = serde_json::json!({"json": json});
            }
            Ok(observed)
        },
    )?;
    eprintln!(
        "browser golden: {} match / {} diff / {} unimplemented",
        summary.matched, summary.diff, summary.unimplemented
    );
    if summary.all_match() {
        Ok(())
    } else {
        Err("browser golden replay differs".into())
    }
}
