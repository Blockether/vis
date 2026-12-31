//! Dispatch scoped settings on the native runtime host.

use super::*;
use crate::host::extensions::{
    InstalledContext, package::manifest::SettingSlot, setting_owner::Catalog,
};
use vis_config::SettingSpec;
use vis_contract::open::Object;
use vis_gateway_core::services::{HostSettings, SettingTarget};

/// The extension settings of one root. A scan reads every extension package,
/// so it is kept until the packages or the configuration change.
#[derive(Default)]
pub(super) struct CatalogCache {
    row: Lock<Option<(Key, HostSettings)>>,
}

struct Key {
    root: Option<PathBuf>,
    sources: ConfigSources,
    generation: u64,
    packages: u64,
}

impl Key {
    fn now(root: Option<&str>, sources: ConfigSources) -> Self {
        Self {
            root: root.map(PathBuf::from),
            sources,
            generation: crate::host::prompt_watch::generation(),
            packages: crate::host::prompt_watch::package_generation(),
        }
    }

    fn same(&self, other: &Self) -> bool {
        self.root == other.root
            && self.sources == other.sources
            && self.generation == other.generation
            && self.packages == other.packages
    }
}

impl CatalogCache {
    fn kept(&self, key: &Key) -> Option<HostSettings> {
        self.row
            .lock()
            .as_ref()
            .filter(|(kept, _)| kept.same(key))
            .map(|(_, rows)| rows.clone())
    }

    fn keep(&self, key: Key, rows: HostSettings) {
        *self.row.lock() = Some((key, rows));
    }
}

impl Installed {
    async fn settings_catalog(&self, target: SettingTarget<'_>, resources: &Path) -> Catalog {
        if self.store.has_identity() {
            return Catalog::default();
        }
        Catalog::scan(
            self.home.clone(),
            target.root.map(PathBuf::from),
            target.sources,
            self.packages.clone(),
            resources,
        )
        .await
    }

    fn setting_context(&self) -> InstalledContext {
        InstalledContext {
            store: self.store.clone(),
            session: String::new(),
            attachments: Default::default(),
            gateway: self.gateway.lock().clone(),
        }
    }

    pub(crate) async fn setting_rows(&self, target: SettingTarget<'_>) -> HostSettings {
        let Some(resources) = &self.resources else {
            return HostSettings::default();
        };
        let key = Key::now(target.root, target.sources);
        if let Some(rows) = self.setting_catalogs.kept(&key) {
            return rows;
        }
        // Resolving package interpreters needs the login PATH. Serve the core
        // settings now and leave the cache empty for the first complete scan.
        if vis_contract::env::login::is_pending() {
            return HostSettings::default();
        }
        let rows = self
            .settings_catalog(target, resources)
            .await
            .read(resources, &self.setting_context(), target)
            .await;
        self.setting_catalogs.keep(key, rows.clone());
        rows
    }

    pub(crate) async fn setting_call(
        &self,
        target: SettingTarget<'_>,
        spec: &SettingSpec,
        slot: SettingSlot,
        args: Object,
    ) -> Result<(), ApiError> {
        if vis_contract::env::login::is_pending() {
            return Err(crate::host::extensions::setting_owner::unavailable());
        }
        let resources = self
            .resources
            .as_deref()
            .ok_or_else(crate::host::extensions::setting_owner::unavailable)?;
        self.settings_catalog(target, resources)
            .await
            .dispatch(resources, &self.setting_context(), target, spec, slot, args)
            .await
    }
}
