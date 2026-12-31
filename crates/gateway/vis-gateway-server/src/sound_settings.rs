//! A preview starts the machine player without blocking the gateway.

#[cfg(any(unix, windows))]
use serde::Deserialize as _;
#[cfg(any(unix, windows))]
use serde_json::Value;
use std::{
    env,
    path::{Path, PathBuf},
    process::{Child, Command, Stdio},
    time::Duration,
};
use tokio::task::JoinHandle;
use vis_codec::lock::Lock;
use vis_config::settings::SOUND_BUILTINS;
#[cfg(any(unix, windows))]
use vis_contract::{env::Var, settings::SoundPresets};
use vis_gateway_core::{ApiError, services::ApiFuture};
use vis_tools::worker::host::exit;

fn file_path(value: &str) -> Option<PathBuf> {
    let path = Path::new(value);
    let path = if let Ok(tail) = path.strip_prefix("~") {
        vis_contract::env::home()?.join(tail)
    } else {
        path.to_owned()
    };
    std::path::absolute(path).ok().filter(|path| path.is_file())
}

#[cfg(any(unix, windows))]
pub(crate) fn check_files(value: &Value) -> Result<(), ApiError> {
    // The setting refuses a value of another shape before this check.
    let presets = SoundPresets::deserialize(value).map(|presets| presets.custom);
    for preset in presets.unwrap_or_default() {
        for path in preset.slots.values() {
            if !path.trim().is_empty()
                && !SOUND_BUILTINS.contains(&path.as_str())
                && file_path(path).is_none()
            {
                return Err(ApiError::new(
                    400,
                    "invalid-setting",
                    format!("Preset {}: no sound file at {path}.", preset.name),
                )
                .detail(|error| error.id = Some("sound_presets".into())));
            }
        }
    }
    Ok(())
}

fn bundled_file(preset: &str, slot: &str) -> Option<PathBuf> {
    // Release packages may install the CC0 sound files here.
    let path = env::current_exe()
        .ok()?
        .parent()?
        .join("../share/vis/sounds")
        .join(preset)
        .join(format!("{slot}.wav"));
    path.is_file().then_some(path)
}

fn command(program: &str, path: &Path) -> Command {
    let mut child = Command::new(program);
    child.arg(path);
    child
}

fn player(path: &Path) -> Option<Command> {
    vis_gateway_core::host_helpers::require().ok()?;
    match env::consts::OS {
        "macos" => Some(command("afplay", path)),
        "windows" => {
            let mut child = Command::new("powershell.exe");
            child.args([
                "-NoProfile",
                "-NonInteractive",
                "-Command",
                &format!(
                    "[System.Media.SoundPlayer]::new($env:{}).PlaySync()",
                    Var::PreviewSoundPath
                ),
            ]);
            child.env(Var::PreviewSoundPath, path);
            Some(child)
        }
        _ => {
            use std::io::ErrorKind;
            let path_env = Var::Path.os()?;
            for name in ["pw-play", "paplay", "aplay"] {
                for dir in env::split_paths(&path_env) {
                    let program = dir.join(name);
                    match program.metadata() {
                        Ok(meta) if meta.is_file() => {
                            #[cfg(unix)]
                            {
                                use std::os::unix::fs::PermissionsExt;
                                if meta.permissions().mode() & 0o111 == 0 {
                                    continue;
                                }
                            }
                            let mut child = Command::new(program);
                            child.arg(path);
                            return Some(child);
                        }
                        Err(e) if e.kind() == ErrorKind::NotFound => continue,
                        _ => {}
                    }
                }
            }
            None
        }
    }
}

struct Playing(Child);

impl Drop for Playing {
    fn drop(&mut self) {
        if !matches!(self.0.try_wait(), Ok(Some(_))) {
            let _ = self.0.kill();
            let _ = self.0.wait();
        }
    }
}

#[derive(Default)]
pub(crate) struct PreviewPlayer(Lock<Option<JoinHandle<()>>>);

impl Drop for PreviewPlayer {
    fn drop(&mut self) {
        if let Some(task) = self.0.get_mut().take() {
            task.abort();
        }
    }
}

impl PreviewPlayer {
    pub(crate) fn preview(&self, id: String, slot: String, value: String) -> ApiFuture<'_, bool> {
        Box::pin(async move {
            if id != "sound_presets" {
                return Err(
                    ApiError::new(404, "unknown-setting", "This setting has no preview")
                        .detail(|error| error.id = Some(id)),
                );
            }
            let invalid = |message| {
                ApiError::new(400, "invalid-preview", message)
                    .detail(|error| error.id = Some(id.as_str().into()))
            };
            let value = value.trim();
            if value.is_empty() {
                return Ok(false);
            }
            let path = if SOUND_BUILTINS.contains(&value) {
                let Some(path) = bundled_file(value, &slot) else {
                    return Ok(false);
                };
                path
            } else {
                file_path(value).ok_or_else(|| invalid(format!("Sound file not found: {value}")))?
            };
            let Some(mut player) = player(&path) else {
                return Ok(false);
            };
            if let Some(task) = self.0.lock().take() {
                task.abort();
            }
            let child = player
                .stdin(Stdio::null())
                .stdout(Stdio::null())
                .stderr(Stdio::null())
                .spawn()
                .map_err(|_| invalid("Cannot start the sound player".into()))?;
            let playing = Playing(child);
            let task = tokio::spawn(async move {
                // The end of this task stops a player that is still busy.
                if let Ok(ended) = exit::watch(playing.0.id()) {
                    drop(tokio::time::timeout(Duration::from_secs(10), ended.wait()).await);
                }
            });
            self.0.replace(Some(task));
            Ok(true)
        })
    }
}
