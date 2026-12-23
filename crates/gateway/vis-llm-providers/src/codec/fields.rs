//! Keep one encoded system field and one tool list per model driver.
//! The caller still sends every field the provider needs.
use serde_json::{Map, Value};

#[derive(Default)]
pub struct FieldCache {
    system: Option<(Value, Vec<u8>)>,
    tools: Option<(Value, Vec<u8>)>,
}

impl std::fmt::Debug for FieldCache {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.debug_struct("FieldCache").finish_non_exhaustive()
    }
}

// Map equality alone can ignore order when preserve_order is enabled.
fn identical(a: &Value, b: &Value) -> bool {
    match (a, b) {
        (Value::Object(a), Value::Object(b)) => {
            a.len() == b.len()
                && a.iter()
                    .zip(b)
                    .all(|((k, v), (x, y))| k == x && identical(v, y))
        }
        (Value::Array(a), Value::Array(b)) => {
            a.len() == b.len() && a.iter().zip(b).all(|(v, y)| identical(v, y))
        }
        _ => a == b,
    }
}

impl FieldCache {
    pub(super) fn encode(&mut self, fields: &Map<String, Value>) -> serde_json::Result<Vec<u8>> {
        let mut out = Vec::new();
        out.push(b'{');
        for (i, (key, value)) in fields.iter().enumerate() {
            if i != 0 {
                out.push(b',');
            }
            serde_json::to_writer(&mut out, key)?;
            out.push(b':');
            let entry = match key.as_str() {
                "tools" => &mut self.tools,
                "system" | "instructions" => &mut self.system,
                _ => {
                    serde_json::to_writer(&mut out, value)?;
                    continue;
                }
            };
            if let Some((old, bytes)) = entry
                && identical(old, value)
            {
                out.extend_from_slice(bytes);
            } else {
                let start = out.len();
                serde_json::to_writer(&mut out, value)?;
                let encoded = out.get(start..).unwrap_or_default();
                *entry = (encoded.len() <= 256 * 1024).then(|| (value.clone(), encoded.to_vec()));
            }
        }
        out.push(b'}');
        Ok(out)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    #[test]
    fn exact_json_survives_hits_and_changed_and_removed_fields() {
        let mut cache = FieldCache::default();
        for field in ["system", "system", "instructions"] {
            for s in ["hello\n🦀", "hello\n🦀", "other"] {
                for name in ["a", "a", "b"] {
                    let v =
                        json!({(field):[{"text":s}],"tools":[{"name":name}],"input":["quoted \""]});
                    let fields = v.as_object().unwrap();
                    assert_eq!(
                        cache.encode(fields).unwrap(),
                        serde_json::to_vec(&v).unwrap()
                    );
                }
            }
        }
        assert_eq!(cache.encode(&Map::new()).unwrap(), b"{}");
    }
}
