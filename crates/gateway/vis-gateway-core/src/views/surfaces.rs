//! Where a session app shows. An app declares its surfaces; the settings of the
//! person decide.

use super::nonblank;
use serde_json::{Value, json};
use vis_config::SettingSpec;
use vis_contract::{
    settings::{SettingInheritance, SettingScope, SettingType},
    view::{AppScope, AppSurfaces, LiveView, SessionSurface},
};

/// `maxLength` of view.json `live_view.settings_key`.
const KEY_LIMIT: usize = 64;
/// Default of view.json `app_surfaces.inline`.
const DEFAULT_INLINE: bool = true;
/// Default of view.json `app_surfaces.session`.
const DEFAULT_SESSION: SessionSurface = SessionSurface::Sidebar;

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
pub(crate) fn settings_key(view: &LiveView) -> Option<String> {
    let key = view.key.as_deref().and_then(nonblank)?;
    let name = view.settings_name.as_deref().and_then(nonblank);
    let name = name.unwrap_or(key);
    let owner = view.extension.as_deref().unwrap_or("sandbox");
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
fn declared(view: &LiveView) -> (bool, SessionSurface) {
    let surfaces = view.surfaces.as_ref();
    let inline = surfaces.and_then(|surfaces| surfaces.inline);
    let session = surfaces.and_then(|surfaces| surfaces.session);
    (
        inline.unwrap_or(DEFAULT_INLINE),
        session.unwrap_or(DEFAULT_SESSION),
    )
}

/// The two settings of the app with prefix `key`. Their defaults are what the app
/// declares, so a stored choice wins and a new declaration moves only the default.
pub(crate) fn specs(key: &str, view: &LiveView) -> [SettingSpec; 2] {
    let title = &view.title;
    let (inline, session) = declared(view);
    let surfaces = SessionSurface::ALL.iter();
    let surfaces: Vec<_> = surfaces.map(|surface| surface.wire().to_owned()).collect();
    let spec = |suffix: &str, label: &str, description: &str, kind: SettingType, default: Value| {
        SettingSpec {
            id: format!("{key}{suffix}"),
            label: format!("{title}: {label}"),
            description: Some(description.into()),
            kind,
            default,
            scopes: vec![SettingScope::Global],
            owner: "vis".into(),
            inheritance: SettingInheritance::Override,
            group: Some(vis_config::SettingGroup::Apps),
            parent: None,
            choices: (kind == SettingType::Enum).then(|| surfaces.clone()),
            channels: None,
            editor: None,
            editor_options: None,
            is_experimental: false,
            is_secret: false,
            is_external: false,
            is_settings: true,
        }
    };
    [
        spec(
            "_session",
            "session apps",
            "Where the session apps button opens this app.",
            SettingType::Enum,
            json!(session),
        ),
        spec(
            "_inline",
            "in the chat",
            "Show this app in the chat turn that opened it.",
            SettingType::Boolean,
            json!(inline),
        ),
    ]
}

/// True when a reader gets `view` with effective surfaces: a session app.
pub(crate) fn applies(view: &LiveView) -> bool {
    view.is_app() && view.scope != Some(AppScope::Global)
}

/// The surfaces that a reader of app `view` gets. `setting` answers the value of a
/// setting id, or `None`. The own settings of the app win over its declaration.
fn effective(view: &LiveView, setting: impl Fn(&str) -> Option<Value>) -> AppSurfaces {
    let (inline, session) = declared(view);
    let own = settings_key(view);
    let value = |suffix: &str| {
        own.as_ref()
            .and_then(|key| setting(&format!("{key}{suffix}")))
            .filter(|v| !v.is_null())
    };
    let inline = value("_inline").map_or(inline, |v| v == true);
    let chosen = value("_session");
    let session = chosen
        .as_ref()
        .and_then(Value::as_str)
        .map_or(session, |word| {
            SessionSurface::from_wire(word).unwrap_or(DEFAULT_SESSION)
        });
    AppSurfaces {
        inline: Some(inline),
        session: Some(session),
    }
}

/// Give app `view` its effective `surfaces` and, when it has a key, its `settings_key`.
pub(crate) fn decorate(view: &mut LiveView, values: &std::collections::BTreeMap<String, Value>) {
    view.surfaces = Some(effective(view, |id| values.get(id).cloned()));
    if let Some(key) = settings_key(view) {
        view.settings_key = Some(key);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A view with only `fields` of its own.
    fn view(fields: Value) -> LiveView {
        let mut row = json!({"id":"a","title":"","channel_ids":[],"nodes":[],"timeout_ms":0,"seq":0,"created_at":1});
        for (key, value) in fields.as_object().unwrap() {
            row[key] = value.clone();
        }
        serde_json::from_value(row).unwrap()
    }

    fn schema() -> Value {
        serde_json::from_str(include_str!("../../../../../contract/schema/view.json")).unwrap()
    }

    #[test]
    fn constants_follow_the_contract() {
        let defs = &schema()["$defs"];
        let surfaces = &defs["app_surfaces"]["properties"];
        assert_eq!(surfaces["inline"]["default"], DEFAULT_INLINE);
        assert_eq!(surfaces["session"]["default"], DEFAULT_SESSION.wire());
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
        for (fields, key) in [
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
            assert_eq!(settings_key(&view(fields.clone())), key, "{fields}");
        }
    }

    #[test]
    fn settings_win_over_the_declaration() {
        let app = view(json!({"key":"k","surfaces":{"inline":true,"session":"chat"}}));
        assert_eq!(
            json!(effective(&app, |_| None)),
            json!({"inline":true,"session":"chat"})
        );
        let stored = |id: &str| match id {
            "app_sandbox_k_inline" => Some(json!(false)),
            "app_sandbox_k_session" => Some(json!("off")),
            _ => None,
        };
        assert_eq!(
            json!(effective(&app, stored)),
            json!({"inline":false,"session":"off"})
        );
        assert_eq!(
            json!(effective(&view(json!({})), stored)),
            json!({"inline":true,"session":"sidebar"})
        );
    }
}
