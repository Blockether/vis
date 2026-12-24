//! Settings. `vis-gen` writes the types from `contract/schema/gateway.json`.

include!("settings_gen.rs");

impl From<SettingScope> for SettingSource {
    fn from(scope: SettingScope) -> Self {
        match scope {
            SettingScope::Global => Self::Global,
            SettingScope::Project => Self::Project,
            SettingScope::Group => Self::Group,
            SettingScope::Session => Self::Session,
        }
    }
}
