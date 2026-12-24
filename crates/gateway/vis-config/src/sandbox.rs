//! The sandbox of the config layers, read once as types.

use crate::{Config, ConfigError, Problem, Tier, files::deep_merge, validate};
use serde_json::{Map, Value};
use vis_contract::config::Sandbox;

const KEYS: [&str; 2] = ["jail", "filesystem"];
const GLOBAL: [Tier; 2] = [Tier::GlobalYaml, Tier::State];
const ALL: [Tier; 4] = [
    Tier::GlobalYaml,
    Tier::State,
    Tier::ProjectYaml,
    Tier::Overlay,
];

/// The sandbox of the host, which no project can relax, and the sandbox of a session.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Sandboxes {
    pub host: Sandbox,
    pub session: Sandbox,
}

impl Config {
    /// The sandbox of the global layers.
    ///
    /// # Errors
    /// A layer has a value that could widen it. The error names the file and the key.
    pub fn host_sandbox(&self) -> Result<Sandbox, ConfigError> {
        let merged = self.sandbox_keys(&GLOBAL);
        Sandbox::read(&merged).map_err(|error| self.sandbox_error(&GLOBAL, error))
    }

    /// The sandboxes of the global layers and of all layers.
    ///
    /// # Errors
    /// A layer has a value that could widen one. The error names the file and the key.
    pub fn sandboxes(&self) -> Result<Sandboxes, ConfigError> {
        let host = self.host_sandbox()?;
        let session = Sandbox::read(&self.sandbox_keys(&ALL));
        let session = session.map_err(|error| self.sandbox_error(&ALL, error))?;
        Ok(Sandboxes { host, session })
    }

    fn sandbox_keys(&self, tiers: &[Tier]) -> Value {
        let mut keys = Map::new();
        for key in KEYS {
            let mut merged = Value::Null;
            for layer in tiers.iter().filter_map(|tier| self.layer(*tier).get(key)) {
                deep_merge(&mut merged, layer, 2);
            }
            if !merged.is_null() {
                keys.insert(key.into(), merged);
            }
        }
        Value::Object(keys)
    }

    /// The problems of the closest layer that does not read. `message` says why the merged keys
    /// did not.
    fn sandbox_error(&self, tiers: &[Tier], message: String) -> ConfigError {
        let mut layers = tiers.iter().rev();
        let tier = layers.find(|tier| Sandbox::read(&self.sandbox_keys(&[**tier])).is_err());
        let problems = tier.and_then(|tier| validate(&self.sandbox_keys(&[*tier])).err());
        ConfigError::Invalid {
            path: tier
                .and_then(|tier| self.source_file(*tier))
                .unwrap_or_default(),
            problems: problems.unwrap_or_else(|| {
                let path = KEYS[0].into();
                vec![Problem { path, message }]
            }),
        }
    }
}
