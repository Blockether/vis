//! The durable worker loads this codec only for authored YAML.

#![cfg(target_arch = "wasm32")]

use wasm_bindgen::prelude::*;

#[wasm_bindgen]
pub fn parse_yaml(text: &str) -> Option<String> {
    vis_config::yaml::read(text).map(|config| config.to_string())
}
