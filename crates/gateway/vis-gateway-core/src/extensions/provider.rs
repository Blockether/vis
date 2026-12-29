use serde::Deserialize;
use serde_json::{Map, Value};
use std::fmt;
use vis_contract::{
    config::NetworkTimeouts,
    foreign::{self, fields, filled, flag, object, trimmed, words},
};

/// What an extension declares of a provider: the row of `ProviderBindings::provider`.
/// A field of another type counts as absent. A header can hold a key, so there is no `Serialize`,
/// and `Debug` shows only the id.
#[derive(Default, Deserialize)]
#[serde(default)]
pub struct ProviderDeclaration {
    #[serde(deserialize_with = "trimmed")]
    pub id: Option<String>,
    #[serde(deserialize_with = "filled")]
    pub label: Option<String>,
    #[serde(deserialize_with = "flag")]
    pub is_managed: Option<bool>,
    #[serde(deserialize_with = "fields")]
    callbacks: Option<Map<String, Value>>,
    #[serde(deserialize_with = "object")]
    pub preset: DeclaredPreset,
}

/// How to call the models of a declared provider. An unknown key is an error, so that its author
/// gets to know that it does nothing.
#[derive(Clone, Default, PartialEq, Deserialize)]
#[serde(default, deny_unknown_fields)]
pub struct DeclaredPreset {
    #[serde(deserialize_with = "words")]
    pub default_models: Vec<String>,
    #[serde(deserialize_with = "trimmed")]
    pub base_url: Option<String>,
    #[serde(deserialize_with = "trimmed")]
    pub api_style: Option<String>,
    #[serde(deserialize_with = "trimmed")]
    pub responses_path: Option<String>,
    #[serde(deserialize_with = "fields")]
    pub llm_headers: Option<Map<String, Value>>,
    #[serde(deserialize_with = "fields")]
    pub extra_body: Option<Map<String, Value>>,
    #[serde(deserialize_with = "object")]
    pub network: NetworkTimeouts,
    /// The lists of a session leave the provider out until the configuration names it.
    #[serde(deserialize_with = "flag")]
    pub is_hidden: Option<bool>,
}

impl ProviderDeclaration {
    #[must_use]
    pub fn read(row: &Value) -> Self {
        foreign::view(row)
    }

    /// Whether the extension has a handler in `slot`, such as `auth_fn`.
    #[must_use]
    pub fn has(&self, slot: &str) -> bool {
        let callbacks = self.callbacks.as_ref();
        callbacks.is_some_and(|callbacks| callbacks.contains_key(slot))
    }
}

impl fmt::Debug for ProviderDeclaration {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("ProviderDeclaration")
            .field("id", &self.id)
            .finish_non_exhaustive()
    }
}

impl fmt::Debug for DeclaredPreset {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("DeclaredPreset").finish_non_exhaustive()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn a_declared_provider_ignores_a_wrong_field_and_hides_its_headers() {
        let row = json!({"id":" fixture ", "label":7, "is_managed":true,
            "callbacks":{"auth_fn":"signIn"},
            "preset":{"default_models":["m"], "base_url":"https://models.example/v1",
                "llm_headers":{"x-key":"secret-header"}, "extra_body":[]}});
        let declared = ProviderDeclaration::read(&row);
        assert_eq!(declared.id.as_deref(), Some("fixture"));
        assert_eq!(
            (declared.label.as_deref(), declared.is_managed),
            (None, Some(true))
        );
        assert!(declared.has("auth_fn") && !declared.has("status_fn"));
        assert_eq!(declared.preset.default_models, ["m"]);
        assert!(declared.preset.extra_body.is_none());
        let shown = format!("{declared:?} {:?}", declared.preset);
        assert!(
            shown.contains("fixture") && !shown.contains("secret"),
            "{shown}"
        );
    }
}
