use serde_json::{Map, Value};

fn map_slot<'a>(map: &'a mut Map<String, Value>, key: &str) -> Option<&'a mut Map<String, Value>> {
    map.entry(key)
        .or_insert_with(|| Value::Object(Map::new()))
        .as_object_mut()
}

/// New runtime settings take precedence over the same legacy keys.
pub(crate) fn migrate(config: &mut Value) {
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
        .pointer_mut("/workspace/filesystem")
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
