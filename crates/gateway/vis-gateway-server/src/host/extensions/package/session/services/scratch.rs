//! One temporary directory per active extension call.

#[cfg(windows)]
use crate::compat::fs::DirBuilderExt;
use serde_json::Value;
#[cfg(unix)]
use std::os::unix::fs::DirBuilderExt;
use std::{
    fs::{self, DirBuilder},
    path::PathBuf,
    sync::Mutex,
};
use vis_contract::worker::CallId;
use vis_gateway_core::ports::Random;
use vis_tools::worker::host::{CallbackCancel, HostFailure};

pub(super) struct Directories {
    root: PathBuf,
    live: Mutex<Vec<(CallId, PathBuf)>>,
    runtime: tokio::runtime::Handle,
    // The host services outlive the worker handle while the reader reaps the process.
    _owner: super::super::Scratch,
}

impl Directories {
    pub(super) fn new(root: PathBuf, owner: super::super::Scratch) -> Self {
        Self {
            root,
            live: Mutex::default(),
            runtime: tokio::runtime::Handle::current(),
            _owner: owner,
        }
    }

    pub(super) fn root(&self) -> &std::path::Path {
        &self.root
    }

    pub(super) fn open(
        &self,
        call: CallId,
        payload: Value,
        cancel: CallbackCancel,
    ) -> Result<String, HostFailure> {
        let mut live = self.live.lock().map_err(|_| HostFailure)?;
        // Check under the same lock as close. A callback which has not started yet
        // must not create a directory after its call has ended.
        if !payload.is_null() || cancel.is_cancelled() {
            return Err(HostFailure);
        }
        if let Some((_, path)) = live.iter().find(|(owner, _)| *owner == call) {
            return path_result(path);
        }
        let id = crate::server::NativeRandom.uuid().ok_or(HostFailure)?;
        let path = self.root.join(format!("extension-{id}"));
        let result = path_result(&path)?;
        DirBuilder::new()
            .mode(0o700)
            .create(&path)
            .map_err(|_| HostFailure)?;
        live.push((call, path));
        Ok(result)
    }

    pub(super) fn close(&self, call: Option<&CallId>) {
        let paths = {
            let Ok(mut live) = self.live.lock() else {
                return;
            };
            if let Some(call) = call {
                let Some(index) = live.iter().position(|(owner, _)| owner == call) else {
                    return;
                };
                vec![live.swap_remove(index)]
            } else {
                std::mem::take(&mut *live)
            }
        };
        if !paths.is_empty() {
            let _runtime = self.runtime.enter();
            // Submitting the work is eager. The result is not used.
            drop(crate::host::spawn_blocking(move || {
                for (_, path) in paths {
                    // Do not follow links made by the worker inside the directory.
                    let _ = fs::remove_dir_all(&path);
                }
            }));
        }
    }
}

fn path_result(path: &std::path::Path) -> Result<String, HostFailure> {
    Ok(path.to_str().ok_or(HostFailure)?.to_owned())
}
