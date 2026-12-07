//! YAML codec for native configuration hosts.

use serde_json::{Map, Value};
use std::collections::HashMap;
use yaml_rust2::{
    Yaml,
    parser::{Event, MarkedEventReceiver, Parser, Tag},
    scanner::{Marker, TScalarStyle},
    yaml::Hash,
};

pub fn read(text: &str) -> Option<Value> {
    let mut loader = Loader::default();
    Parser::new_from_str(text).load(&mut loader, true).ok()?;
    let mut docs = loader.docs?;
    if docs.len() != 1 {
        return None;
    }
    let raw = convert(docs.pop()?, 0)?;
    raw.is_object().then_some(raw)
}

/// The document loader of `yaml-rust` 0.4.5, the first YAML codec of this crate. It keeps
/// its results: a repeated key keeps the last value at the end of the map (`yaml-rust2`
/// refuses the document), and plain scalars resolve as before (`True` stays text).
#[derive(Default)]
struct Loader {
    /// `None` after a structure error.
    docs: Option<Vec<Yaml>>,
    nodes: Vec<(Yaml, usize)>,
    keys: Vec<Yaml>,
    anchors: HashMap<usize, Yaml>,
    failed: bool,
}

impl MarkedEventReceiver for Loader {
    fn on_event(&mut self, event: Event, _mark: Marker) {
        if self.failed {
            return;
        }
        if self.docs.is_none() {
            self.docs = Some(Vec::new());
        }
        let ok = match event {
            Event::DocumentEnd => match self.nodes.len() {
                0 => self
                    .docs
                    .as_mut()
                    .map(|docs| docs.push(Yaml::BadValue))
                    .is_some(),
                1 => self
                    .nodes
                    .pop()
                    .zip(self.docs.as_mut())
                    .map(|((node, _), docs)| docs.push(node))
                    .is_some(),
                _ => false,
            },
            Event::SequenceStart(anchor, _) => {
                self.nodes.push((Yaml::Array(Vec::new()), anchor));
                true
            }
            Event::MappingStart(anchor, _) => {
                self.nodes.push((Yaml::Hash(Hash::new()), anchor));
                self.keys.push(Yaml::BadValue);
                true
            }
            Event::SequenceEnd => self.nodes.pop().is_some_and(|node| self.insert(node)),
            Event::MappingEnd => {
                self.keys.pop().is_some() && self.nodes.pop().is_some_and(|node| self.insert(node))
            }
            Event::Scalar(value, style, anchor, tag) => {
                // `yaml-rust` 0.4.5 spelled an empty node `~`, but an empty node with an
                // anchor or a tag as text. A plain scalar is not empty otherwise.
                let node = if style == TScalarStyle::Plain
                    && value.is_empty()
                    && anchor == 0
                    && tag.is_none()
                {
                    Yaml::Null
                } else if style == TScalarStyle::Plain {
                    scalar(value, tag.as_ref())
                } else {
                    Yaml::String(value)
                };
                self.insert((node, anchor))
            }
            Event::Alias(id) => {
                let node = self.anchors.get(&id).cloned().unwrap_or(Yaml::BadValue);
                self.insert((node, 0))
            }
            _ => true,
        };
        if !ok {
            self.failed = true;
            self.docs = None;
        }
    }
}

impl Loader {
    fn insert(&mut self, (node, anchor): (Yaml, usize)) -> bool {
        if anchor > 0 {
            self.anchors.insert(anchor, node.clone());
        }
        match self.nodes.last_mut() {
            None => self.nodes.push((node, anchor)),
            Some((Yaml::Array(items), _)) => items.push(node),
            Some((Yaml::Hash(map), _)) => {
                let Some(key) = self.keys.last_mut() else {
                    return false;
                };
                if key.is_badvalue() {
                    *key = node;
                } else {
                    let key = std::mem::replace(key, Yaml::BadValue);
                    // `yaml-rust` moved a repeated key to the end.
                    map.remove(&key);
                    map.insert(key, node);
                }
            }
            Some(_) => return false,
        }
        true
    }
}

fn scalar(value: String, tag: Option<&Tag>) -> Yaml {
    let Some(tag) = tag else {
        return plain(value);
    };
    if tag.handle != "!!" && tag.handle != "tag:yaml.org,2002:" {
        return Yaml::String(value);
    }
    match tag.suffix.as_str() {
        "bool" => value.parse().map_or(Yaml::BadValue, Yaml::Boolean),
        "int" => value.parse().map_or(Yaml::BadValue, Yaml::Integer),
        "float" if parse_f64(&value).is_some() => Yaml::Real(value),
        "float" => Yaml::BadValue,
        "null" if value == "~" || value == "null" => Yaml::Null,
        "null" => Yaml::BadValue,
        _ => Yaml::String(value),
    }
}

/// Plain scalar types as `yaml-rust` 0.4.5 resolved them.
fn plain(value: String) -> Yaml {
    for (prefix, radix) in [("0x", 16), ("0o", 8)] {
        if let Some(n) = value
            .strip_prefix(prefix)
            .and_then(|digits| i64::from_str_radix(digits, radix).ok())
        {
            return Yaml::Integer(n);
        }
    }
    if let Some(n) = value.strip_prefix('+').and_then(|n| n.parse().ok()) {
        return Yaml::Integer(n);
    }
    match value.as_str() {
        "~" | "null" => Yaml::Null,
        "true" => Yaml::Boolean(true),
        "false" => Yaml::Boolean(false),
        _ => match value.parse() {
            Ok(n) => Yaml::Integer(n),
            Err(_) if parse_f64(&value).is_some() => Yaml::Real(value),
            Err(_) => Yaml::String(value),
        },
    }
}

fn parse_f64(value: &str) -> Option<f64> {
    match value {
        ".inf" | ".Inf" | ".INF" | "+.inf" | "+.Inf" | "+.INF" => Some(f64::INFINITY),
        "-.inf" | "-.Inf" | "-.INF" => Some(f64::NEG_INFINITY),
        ".nan" | "NaN" | ".NAN" => Some(f64::NAN),
        _ => value.parse().ok(),
    }
}

fn convert(v: Yaml, level: usize) -> Option<Value> {
    if level >= 128 {
        return None;
    }
    let child = |v| convert(v, level + 1);
    Some(match v {
        Yaml::Real(v) => Value::from(v.parse::<f64>().ok()?),
        Yaml::Integer(v) => v.into(),
        Yaml::String(v) => v.into(),
        Yaml::Boolean(v) => v.into(),
        Yaml::Null => Value::Null,
        Yaml::Array(v) => Value::Array(v.into_iter().map(child).collect::<Option<_>>()?),
        Yaml::Hash(v) => {
            let mut fields = Map::new();
            // Explicit fields take precedence over a YAML merge key.
            if let Some(merged) = v.get(&Yaml::String("<<".into())) {
                let merged = child(merged.clone())?;
                if let Some(map) = merged.as_object() {
                    fields.extend(map.clone());
                } else {
                    for item in merged.as_array()?.iter().rev() {
                        fields.extend(item.as_object()?.clone());
                    }
                }
            }
            for (key, value) in v {
                let key = match key {
                    Yaml::String(key) => key,
                    Yaml::Integer(key) => key.to_string(),
                    Yaml::Boolean(key) => key.to_string(),
                    Yaml::Real(key) => key,
                    Yaml::Null => "null".into(),
                    _ => return None,
                };
                if key != "<<" {
                    fields.insert(key, child(value)?);
                }
            }
            Value::Object(fields)
        }
        Yaml::BadValue | Yaml::Alias(_) => return None,
    })
}

pub fn write(value: &Value) -> String {
    fn to_yaml(v: &Value) -> Yaml {
        match v {
            Value::Null => Yaml::Null,
            Value::Bool(v) => Yaml::Boolean(*v),
            Value::Number(v) => v
                .as_i64()
                .map_or_else(|| Yaml::Real(v.to_string()), Yaml::Integer),
            Value::String(v) => Yaml::String(v.clone()),
            Value::Array(v) => Yaml::Array(v.iter().map(to_yaml).collect()),
            Value::Object(v) => Yaml::Hash(
                v.iter()
                    .map(|(k, v)| (Yaml::String(k.clone()), to_yaml(v)))
                    .collect::<Hash>(),
            ),
        }
    }
    let mut out = String::new();
    // The only emit error is a failed write, and a String write cannot fail.
    let _ = yaml_rust2::YamlEmitter::new(&mut out).dump(&to_yaml(value));
    out.push('\n');
    out
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn keeps_the_results_of_the_first_yaml_codec() {
        // A repeated key keeps the last value at the end of the map.
        let text = "a: 1\nb: 2\na: 3\nc: True\nd:\ne: &x\nf: inf\n";
        let value = read(text).unwrap();
        assert_eq!(
            value,
            json!({"b": 2, "a": 3, "c": "True", "d": null, "e": "", "f": null})
        );
        assert_eq!(
            value.as_object().unwrap().keys().collect::<Vec<_>>(),
            ["b", "a", "c", "d", "e", "f"]
        );
        assert_eq!(read("- 1\n"), None);
        assert_eq!(read("a: *missing\n"), None);
    }
}
