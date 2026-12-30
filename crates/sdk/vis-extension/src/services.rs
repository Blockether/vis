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

use vis_contract::{extension_host::StateKey, extensions::StateUpdate};
pub use vis_contract::{extensions::Caller, ids::SessionId, worker::HostService};

use serde::{Serialize, de::DeserializeOwned};
use serde_json::{Map, Value};

use crate::{CallContext, Result};

#[derive(Serialize)]
struct StateValue<'a, T> {
    key: &'a str,
    value: T,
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
        self.host_call(HostService::Caller, ()).await
    }

    pub async fn state_get<T: DeserializeOwned>(&self, key: &str) -> Result<Option<T>> {
        self.host_call(HostService::StateGet, StateKey { key: key.into() })
            .await
    }

    pub async fn state_set(&self, key: &str, value: impl Serialize) -> Result<()> {
        self.host_call(HostService::StateSet, StateValue { key, value })
            .await
    }

    pub async fn state_delete(&self, key: &str) -> Result<()> {
        self.host_call(HostService::StateDelete, StateKey { key: key.into() })
            .await
    }

    pub async fn state_pop<T: DeserializeOwned>(&self, key: &str) -> Result<Option<T>> {
        self.host_call(HostService::StatePop, StateKey { key: key.into() })
            .await
    }

    pub async fn state_keys(&self) -> Result<Vec<String>> {
        self.host_call(HostService::StateKeys, ()).await
    }

    pub async fn state_items<T: DeserializeOwned>(&self) -> Result<Vec<(String, T)>> {
        self.host_call(HostService::StateItems, ()).await
    }

    pub async fn state_update(&self, values: Map<String, Value>) -> Result<()> {
        self.host_call(HostService::StateUpdate, StateUpdate { values })
            .await
    }

    pub async fn state_clear(&self) -> Result<()> {
        self.host_call(HostService::StateClear, ()).await
    }

    pub async fn setting<T: DeserializeOwned>(&self, id: &str) -> Result<Option<T>> {
        self.host_call(HostService::Setting, id).await
    }

    pub async fn setting_or<T: DeserializeOwned + Serialize>(
        &self,
        id: &str,
        default: T,
    ) -> Result<T> {
        self.host_call(HostService::Setting, SettingDefault { id, default })
            .await
    }

    pub async fn setting_root(&self) -> Result<PathBuf> {
        self.host_call(HostService::SettingRoot, ()).await
    }

    pub async fn session_root(&self) -> Result<Option<PathBuf>> {
        self.host_call(HostService::SessionRoot, ()).await
    }

    pub async fn project_root(&self) -> Result<Option<PathBuf>> {
        self.host_call(HostService::ProjectRoot, ()).await
    }

    pub async fn temp_dir(&self) -> Result<PathBuf> {
        self.host_call(HostService::TempDir, ()).await
    }

    pub async fn state_dir(&self) -> Result<PathBuf> {
        self.host_call(HostService::StateDir, ()).await
    }

    /// Calls another bound tool. The host may call this worker again before it replies.
    pub async fn tool_call<T: DeserializeOwned>(
        &self,
        name: &str,
        args: &[Value],
        kwargs: &Map<String, Value>,
    ) -> Result<T> {
        self.host_call(HostService::ToolCall, (name, args, kwargs))
            .await
    }
}
