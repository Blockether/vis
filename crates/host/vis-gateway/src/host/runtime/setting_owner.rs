//! Dispatch scoped settings on the native runtime host.

use super::*;
use crate::host::extensions::{InstalledContext, setting_owner::Catalog};
use vis_config::SettingSpec;
use vis_core::services::{HostSettings, SettingTarget};
use vis_guest::runtime::Object;

impl Installed {
    async fn settings_catalog(&self, target: SettingTarget<'_>, resources: &Path) -> Catalog {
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
            gateway: self.gateway.borrow().clone(),
        }
    }

    pub(crate) async fn setting_rows(&self, target: SettingTarget<'_>) -> HostSettings {
        let Some(resources) = &self.resources else {
            return HostSettings::default();
        };
        self.settings_catalog(target, resources)
            .await
            .read(resources, &self.setting_context(), target)
            .await
    }

    pub(crate) async fn setting_call(
        &self,
        target: SettingTarget<'_>,
        spec: &SettingSpec,
        slot: &str,
        args: Object,
    ) -> Result<(), ApiError> {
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
