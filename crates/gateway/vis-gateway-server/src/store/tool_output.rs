//! Large tool output is a short-lived execution log, not an attachment.
use super::*;
use crate::log_retention;
use std::io::Write;

const URI: &str = "vis-tool-output://";
// Do not retain oversized logs.
const MAX_BYTES: usize = 64 * 1024 * 1024;

fn directory(home: &Path) -> PathBuf {
    home.join(log_retention::OUTPUT_DIR)
}

pub(super) fn is_output(uri: Option<&str>) -> bool {
    uri.is_some_and(|uri| uri.starts_with(URI))
}

pub(super) fn save(home: &Path, sid: &str, turn: &str, step: &mut vis_engine::transcript::Step) {
    for (index, form) in step.forms.iter_mut().enumerate() {
        let result = &mut form.result;
        let Some(raw) = result.stdout.as_deref() else {
            continue;
        };
        let display = result.display_stdout().map(|text| text.into_owned());
        if raw.len() > vis_gateway_core::tool_output::MAX_INLINE_BYTES
            && let Err(error) = write(home, sid, turn, raw, step.position, index.saturating_add(1))
        {
            glog!(session = sid; "vis: cannot retain tool execution log: {error}");
        }
        // Replay must not change after a restart. Only store a separate model
        // projection if it cannot be derived from the display text.
        let replay = result.replay_text();
        result.stdout = display;
        if result.model_text.is_none() && result.replay_text() != replay {
            result.model_text = Some(replay);
        }
    }
}

fn write(home: &Path, sid: &str, turn: &str, raw: &str, step: u64, form: usize) -> io::Result<()> {
    if raw.len() > MAX_BYTES {
        return Err(io::Error::other("Tool output exceeds the retention limit."));
    }
    let id = vis_gateway_core::ports::Random::uuid(&crate::server::NativeRandom)
        .ok_or_else(|| io::Error::other("Cannot name tool output."))?;
    let date = db::logs::utc_date(i64::try_from(log_retention::now_ms()).unwrap_or(i64::MAX));
    if !db::logs::safe_name(sid) || !db::logs::safe_name(turn) {
        return Err(io::Error::other("Invalid tool execution log session."));
    }
    let root = directory(home);
    let day = root.join(date);
    let runtime = day.join("runtime");
    let session = runtime.join(sid);
    for dir in [&root, &day, &runtime, &session] {
        create_directory(dir)?;
    }
    // read_session finds the block of this output by its name.
    let path = session.join(format!("turn-{turn}-step-{step}-form-{form}-{id}.log"));
    let mut options = fs::OpenOptions::new();
    options.write(true).create_new(true);
    #[cfg(unix)]
    {
        use std::os::unix::fs::OpenOptionsExt;
        options.mode(0o600);
    }
    let mut out = options.open(&path)?;
    if let Err(error) = out
        .write_all(raw.as_bytes())
        .and_then(|()| crate::disk::flush(&out))
    {
        drop(out);
        let _ = fs::remove_file(path);
        return Err(error);
    }
    Ok(())
}

fn create_directory(dir: &Path) -> io::Result<()> {
    let directory = &mut fs::DirBuilder::new();
    #[cfg(unix)]
    {
        use std::os::unix::fs::DirBuilderExt;
        directory.mode(0o700);
    }
    match directory.create(dir) {
        Ok(()) => (),
        Err(error) if error.kind() == io::ErrorKind::AlreadyExists => (),
        Err(error) => return Err(error),
    }
    if !fs::symlink_metadata(dir)?.is_dir() {
        return Err(io::Error::other("Use a regular tool output directory."));
    }
    Ok(())
}
