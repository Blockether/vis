//! Call-scoped host services. The host checks scope and permissions on every request.

mod files;
mod gateway;
mod generate;
mod infer;
mod input;
mod messaging;
mod shell;
mod speech;

pub use files::*;
pub use generate::*;
pub use infer::*;
pub use input::*;
pub use messaging::*;
pub use shell::*;
pub use speech::*;

use std::path::PathBuf;

pub use vis_contract::{extensions::Caller, ids::SessionId};

use serde::{Serialize, de::DeserializeOwned};
use serde_json::{Map, Value};

use crate::{CallContext, Result};

#[derive(Serialize)]
struct Key<'a> {
    key: &'a str,
}

#[derive(Serialize)]
struct StateValue<'a, T> {
    key: &'a str,
    value: T,
}

#[derive(Serialize)]
struct StateUpdate {
    values: Map<String, Value>,
}

#[derive(Serialize)]
struct SettingDefault<'a, T> {
    id: &'a str,
    default: T,
}

impl CallContext {
    /// The session and the turn that run this call. A call outside a session has none, and the
    /// host refuses.
    pub async fn caller(&self) -> Result<Caller> {
        self.host_call("caller", ()).await
    }

    pub async fn state_get<T: DeserializeOwned>(&self, key: &str) -> Result<Option<T>> {
        self.host_call("state-get", Key { key }).await
    }

    pub async fn state_set(&self, key: &str, value: impl Serialize) -> Result<()> {
        self.host_call("state-set", StateValue { key, value }).await
    }

    pub async fn state_delete(&self, key: &str) -> Result<()> {
        self.host_call("state-delete", Key { key }).await
    }

    pub async fn state_pop<T: DeserializeOwned>(&self, key: &str) -> Result<Option<T>> {
        self.host_call("state-pop", Key { key }).await
    }

    pub async fn state_keys(&self) -> Result<Vec<String>> {
        self.host_call("state-keys", ()).await
    }

    pub async fn state_items<T: DeserializeOwned>(&self) -> Result<Vec<(String, T)>> {
        self.host_call("state-items", ()).await
    }

    pub async fn state_update(&self, values: Map<String, Value>) -> Result<()> {
        self.host_call("state-update", StateUpdate { values }).await
    }

    pub async fn state_clear(&self) -> Result<()> {
        self.host_call("state-clear", ()).await
    }

    pub async fn setting<T: DeserializeOwned>(&self, id: &str) -> Result<Option<T>> {
        self.host_call("setting", id).await
    }

    pub async fn setting_or<T: DeserializeOwned + Serialize>(
        &self,
        id: &str,
        default: T,
    ) -> Result<T> {
        self.host_call("setting", SettingDefault { id, default })
            .await
    }

    pub async fn setting_root(&self) -> Result<PathBuf> {
        self.host_call("setting-root", ()).await
    }

    pub async fn session_root(&self) -> Result<Option<PathBuf>> {
        self.host_call("session-root", ()).await
    }

    pub async fn project_root(&self) -> Result<Option<PathBuf>> {
        self.host_call("project-root", ()).await
    }

    pub async fn temp_dir(&self) -> Result<PathBuf> {
        self.host_call("temp-dir", ()).await
    }

    pub async fn state_dir(&self) -> Result<PathBuf> {
        self.host_call("state-dir", ()).await
    }

    /// Calls another bound tool. The host may call this worker again before it replies.
    pub async fn tool_call<T: DeserializeOwned>(
        &self,
        name: &str,
        args: &[Value],
        kwargs: &Map<String, Value>,
    ) -> Result<T> {
        self.host_call("tool-call", (name, args, kwargs)).await
    }
}
