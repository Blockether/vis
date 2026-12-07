//! Where a session app shows. An app declares its surfaces; the settings of the
//! person decide.

use serde_json::{Value, json};
use vis_config::SettingSpec;

/// `maxLength` of view.json `live_view.settings_key`.
const KEY_LIMIT: usize = 64;
/// Default of view.json `app_surfaces.inline`.
const DEFAULT_INLINE: bool = true;
/// Default of view.json `app_surfaces.session`.
const DEFAULT_SESSION: &str = "sidebar";
/// Values of view.json `app_surfaces.session`.
pub(crate) const SESSION_SURFACES: [&str; 3] = ["sidebar", "chat", "off"];

fn trimmed(value: Option<&Value>) -> Option<&str> {
    value
        .and_then(Value::as_str)
        .map(str::trim)
        .filter(|s| !s.is_empty())
}

fn slug(text: &str) -> String {
    text.to_lowercase()
        .split(|c: char| !(c.is_ascii_lowercase() || c.is_ascii_digit()))
        .filter(|part| !part.is_empty())
        .collect::<Vec<_>>()
        .join("_")
}

/// The settings hash of a string: Murmur3 `hashInt` of the 31-based UTF-16 string hash.
/// Stored settings keys use it, so it must not change.
fn settings_hash(text: &str) -> u32 {
    let string_hash = text.encode_utf16().fold(0u32, |h, unit| {
        h.wrapping_mul(31).wrapping_add(u32::from(unit))
    });
    if string_hash == 0 {
        return 0;
    }
    let k1 = string_hash
        .wrapping_mul(0xcc9e_2d51)
        .rotate_left(15)
        .wrapping_mul(0x1b87_3593);
    let mut h1 = k1.rotate_left(13).wrapping_mul(5).wrapping_add(0xe654_6b64);
    h1 ^= 4;
    h1 ^= h1 >> 16;
    h1 = h1.wrapping_mul(0x85eb_ca6b);
    h1 ^= h1 >> 13;
    h1 = h1.wrapping_mul(0xc2b2_ae35);
    h1 ^ (h1 >> 16)
}

/// The id prefix of the settings of app `view`, or `None` for an app without a key.
pub(crate) fn settings_key(view: &Value) -> Option<String> {
    let key = trimmed(view.get("key"))?;
    let name = trimmed(view.get("settings_name")).unwrap_or(key);
    let owner = view
        .get("extension")
        .and_then(Value::as_str)
        .unwrap_or("sandbox");
    let base = format!("app_{}", slug(&format!("{owner}_{name}")));
    if base.len() <= KEY_LIMIT {
        return Some(base);
    }
    // The slug holds only ASCII, so a byte cut is a character cut.
    let head = base
        .get(..KEY_LIMIT.saturating_sub(9))
        .unwrap_or_default()
        .trim_end_matches('_');
    Some(format!("{head}_{:08x}", settings_hash(&base)))
}

/// The surfaces that app `view` declares, with the contract defaults.
fn declared(view: &Value) -> (bool, String) {
    let surfaces = view.get("surfaces");
    let inline = surfaces
        .and_then(|s| s.get("inline"))
        .and_then(Value::as_bool)
        .unwrap_or(DEFAULT_INLINE);
    let session = surfaces
        .and_then(|s| s.get("session"))
        .and_then(Value::as_str)
        .unwrap_or(DEFAULT_SESSION)
        .to_owned();
    (inline, session)
}

/// The two settings of the app with prefix `key`. Their defaults are what the app
/// declares, so a stored choice wins and a new declaration moves only the default.
pub(crate) fn specs(key: &str, view: &Value) -> [SettingSpec; 2] {
    let title = view
        .get("title")
        .and_then(Value::as_str)
        .unwrap_or_default();
    let (inline, session) = declared(view);
    let spec =
        |suffix: &str, label: &str, description: &str, kind: &str, default: Value| SettingSpec {
            id: format!("{key}{suffix}"),
            label: format!("{title}: {label}"),
            description: Some(description.into()),
            kind: kind.into(),
            default,
            scopes: vec!["global".into()],
            owner: "vis".into(),
            inheritance: "overridable".into(),
            group: Some("apps".into()),
            parent: None,
            choices: (kind == "enum")
                .then(|| SESSION_SURFACES.iter().map(|s| (*s).to_owned()).collect()),
            channels: None,
            editor: None,
            editor_options: None,
            is_experimental: false,
            is_secret: false,
            is_external: false,
            is_settings: true,
        };
    [
        spec(
            "_session",
            "session apps",
            "Where the session apps button opens this app.",
            "enum",
            json!(session),
        ),
        spec(
            "_inline",
            "in the chat",
            "Show this app in the chat turn that opened it.",
            "boolean",
            json!(inline),
        ),
    ]
}

/// True when a reader gets `view` with effective surfaces: a session app.
pub(crate) fn applies(view: &Value) -> bool {
    view.get("placement").and_then(Value::as_str) == Some("attachment")
        && view.get("scope").and_then(Value::as_str) != Some("global")
}

/// The surfaces that a reader of app `view` gets. `setting` answers the value of a
/// setting id, or `None`. The own settings of the app win over its declaration.
pub(crate) fn effective(view: &Value, setting: impl Fn(&str) -> Option<Value>) -> Value {
    let (inline, session) = declared(view);
    let own = settings_key(view);
    let value = |suffix: &str| {
        own.as_ref()
            .and_then(|key| setting(&format!("{key}{suffix}")))
            .filter(|v| !v.is_null())
    };
    let inline = value("_inline").map_or(inline, |v| v == true);
    let session = value("_session")
        .and_then(|v| v.as_str().map(str::to_owned))
        .unwrap_or(session);
    let session = if SESSION_SURFACES.contains(&session.as_str()) {
        session
    } else {
        DEFAULT_SESSION.to_owned()
    };
    json!({"inline":inline,"session":session})
}

/// Give app `view` its effective `surfaces` and, when it has a key, its `settings_key`.
pub(crate) fn decorate(view: &mut Value, values: &std::collections::BTreeMap<String, Value>) {
    let surfaces = effective(view, |id| values.get(id).cloned());
    let key = settings_key(view);
    let Some(fields) = view.as_object_mut() else {
        return;
    };
    fields.insert("surfaces".into(), surfaces);
    if let Some(key) = key {
        fields.insert("settings_key".into(), json!(key));
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn schema() -> Value {
        serde_json::from_str(include_str!("../../../../../contract/schema/view.json")).unwrap()
    }

    #[test]
    fn constants_follow_the_contract() {
        let defs = &schema()["$defs"];
        let surfaces = &defs["app_surfaces"]["properties"];
        assert_eq!(surfaces["inline"]["default"], DEFAULT_INLINE);
        assert_eq!(surfaces["session"]["default"], DEFAULT_SESSION);
        assert_eq!(surfaces["session"]["enum"], json!(SESSION_SURFACES));
        let key = &defs["live_view"]["properties"]["settings_key"];
        assert_eq!(key["maxLength"], KEY_LIMIT);
    }

    #[test]
    fn hash_matches_the_stored_keys() {
        // Values of the stored settings keys.
        for (text, hash) in [
            ("", 0),
            ("a", 0x56c1_cbd1),
            ("app_sandbox_x", 0x0ed3_e8ad),
            ("żółw", 0x411c_cade),
            (
                "app_sample_extension_with_a_very_long_settings_name_that_goes_beyond_the_limit_x",
                0xb8c3_f03f,
            ),
        ] {
            assert_eq!(settings_hash(text), hash, "{text}");
        }
    }

    #[test]
    fn settings_key_matches_the_stored_keys() {
        // Settings keys that the stores hold.
        let a = "a".repeat(48);
        let long_a = "a".repeat(49);
        for (view, key) in [
            (
                json!({"key":"cover","extension":"sdk/sample-cover"}),
                Some("app_sdk_sample_cover_cover".to_owned()),
            ),
            (
                json!({"key":" Review Board "}),
                Some("app_sandbox_review_board".into()),
            ),
            (
                json!({"key":"a","settings_name":"Shared Name","extension":"Ext.One"}),
                Some("app_ext_one_shared_name".into()),
            ),
            (
                json!({"key":"x","extension":"my-extension","settings_name":"a very long settings name that goes beyond the limit of sixty four"}),
                Some("app_my_extension_a_very_long_settings_name_that_goes_be_cafacd64".into()),
            ),
            (
                json!({"key":"x","extension":"e","settings_name":format!("{long_a} b cccccccccccc")}),
                Some(format!("app_e_{long_a}_e69d7c4f")),
            ),
            (
                json!({"key":"x","extension":"e","settings_name":format!("{a} bbbbbbbbbbbbbbb")}),
                Some(format!("app_e_{a}_84e4c7c8")),
            ),
            (json!({"key":"   "}), None),
            (json!({"title":"No key"}), None),
        ] {
            assert_eq!(settings_key(&view), key, "{view}");
        }
    }

    #[test]
    fn settings_win_over_the_declaration() {
        let view = json!({"key":"k","surfaces":{"inline":true,"session":"chat"}});
        assert_eq!(
            effective(&view, |_| None),
            json!({"inline":true,"session":"chat"})
        );
        let stored = |id: &str| match id {
            "app_sandbox_k_inline" => Some(json!(false)),
            "app_sandbox_k_session" => Some(json!("off")),
            _ => None,
        };
        assert_eq!(
            effective(&view, stored),
            json!({"inline":false,"session":"off"})
        );
        assert_eq!(
            effective(&json!({}), stored),
            json!({"inline":true,"session":"sidebar"})
        );
    }
}
