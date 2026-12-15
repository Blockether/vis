use crate::prelude::*;

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum SettingScope {
    Session,
    Group,
}

pub type Settings = BTreeMap<String, Value>;
