use serde_json::{Map, Value};

fn map_slot<'a>(map: &'a mut Map<String, Value>, key: &str) -> Option<&'a mut Map<String, Value>> {
    map.entry(key)
        .or_insert_with(|| Value::Object(Map::new()))
        .as_object_mut()
}

/// The old place of the extra filesystem roots.
pub(crate) const OLD_ROOTS: &str = "/workspace/filesystem";

/// New keys take precedence over the same legacy keys.
pub(crate) fn migrate(config: &mut Value) {
    migrate_filesystem_roots(config);
    migrate_models(config);
    let spec = crate::schema::legacy_runtime_settings();
    let Some(group) = spec["group"].as_str() else {
        return;
    };
    if let Some(owner) = config.as_object_mut()
        && let Some(mut old) = owner.shift_remove(group)
        && let Some(settings) = map_slot(owner, "runtime_settings")
    {
        if let Some(new) = settings.get(group) {
            if let (Some(a), Some(b)) = (old.as_object_mut(), new.as_object()) {
                a.extend(b.clone());
            } else {
                return migrate_roots(config, spec, group);
            }
        }
        settings.insert(group.into(), old);
    }
    migrate_roots(config, spec, group);
}

fn migrate_roots(config: &mut Value, spec: &Value, group: &str) {
    let Some(old_key) = spec["root_alias_key"].as_str() else {
        return;
    };
    let Some(roots) = config
        .pointer_mut("/filesystem/roots")
        .and_then(Value::as_array_mut)
    else {
        return;
    };
    for root in roots.iter_mut().filter_map(Value::as_object_mut) {
        if let Some(old) = root.shift_remove(old_key)
            && let Some(settings) = map_slot(root, "runtime_settings")
            && let Some(runtime) = map_slot(settings, group)
        {
            runtime.entry("root_alias").or_insert(old);
        }
    }
}

/// Move `workspace.filesystem` to `filesystem.roots`. A `filesystem.roots`
/// value in the same file wins.
fn migrate_filesystem_roots(config: &mut Value) {
    let Some(owner) = config.as_object_mut() else {
        return;
    };
    let Some(mut old) = owner.shift_remove("workspace") else {
        return;
    };
    let roots = old
        .as_object_mut()
        .and_then(|section| section.shift_remove("filesystem"));
    if old.as_object().is_some_and(|section| !section.is_empty()) {
        owner.insert("workspace".into(), old);
    }
    let Some(roots) = roots else {
        return;
    };
    if let Some(filesystem) = map_slot(owner, "filesystem") {
        filesystem.entry("roots").or_insert(roots);
    }
}

/// Older model and provider keys and the key that replaces each one.
const MODEL_KEYS: [(&str, &str); 9] = [
    ("tool_call", "is_tools_supported"),
    ("is_tool_call", "is_tools_supported"),
    ("is_tool_calls_supported", "is_tools_supported"),
    ("reasoning", "is_reasoning_supported"),
    ("is_reasoning", "is_reasoning_supported"),
    ("vision", "is_vision_supported"),
    ("is_image_input", "is_vision_supported"),
    ("parallel_tools", "is_parallel_tool_calls_supported"),
    ("is_parallel_tool_calls", "is_parallel_tool_calls_supported"),
];

/// The key that replaces an older model key.
pub fn model_key(old: &str) -> Option<&'static str> {
    MODEL_KEYS
        .iter()
        .find(|(from, _)| *from == old)
        .map(|(_, to)| *to)
}

/// A renamed key: the dotted path of the older key, the new key, and whether
/// the map also had the new key, which then wins.
pub(crate) struct Renamed {
    pub path: String,
    pub key: &'static str,
    pub conflict: bool,
}

impl Renamed {
    pub(crate) fn message(&self) -> String {
        if self.conflict {
            format!(
                "Older key. The map also sets {}, so Vis ignores this key. Remove it.",
                self.key
            )
        } else {
            format!("Older key. Vis reads it as {}. Rename it.", self.key)
        }
    }
}

/// Rename the older keys of each provider and model, per file and before the
/// merge. The new key wins when a map has both.
pub(crate) fn migrate_models(config: &mut Value) -> Vec<Renamed> {
    let mut out = Vec::new();
    let Some(providers) = config.get_mut("providers").and_then(Value::as_array_mut) else {
        return out;
    };
    for (i, provider) in providers.iter_mut().enumerate() {
        let Some(provider) = provider.as_object_mut() else {
            continue;
        };
        let at = format!("providers[{i}]");
        rename(provider, &at, "is_image_input", &mut out);
        let Some(models) = provider.get_mut("models").and_then(Value::as_array_mut) else {
            continue;
        };
        for (j, model) in models.iter_mut().enumerate() {
            rename_all(model, &format!("{at}.models[{j}]"), &mut out);
        }
    }
    out
}

fn rename_all(model: &mut Value, at: &str, out: &mut Vec<Renamed>) {
    let Some(model) = model.as_object_mut() else {
        return;
    };
    for (old, _) in MODEL_KEYS {
        rename(model, at, old, out);
    }
}

fn rename(map: &mut Map<String, Value>, at: &str, old: &str, out: &mut Vec<Renamed>) {
    let (Some(key), Some(value)) = (model_key(old), map.shift_remove(old)) else {
        return;
    };
    let conflict = map.contains_key(key);
    map.entry(key).or_insert(value);
    out.push(Renamed {
        path: format!("{at}.{old}"),
        key,
        conflict,
    });
}
