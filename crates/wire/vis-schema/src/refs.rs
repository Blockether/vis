use crate::regex::Regex;
use crate::{Problem, regex, uri};
use serde_json::Value;
use std::{collections::BTreeMap, sync::OnceLock};

pub(crate) const META: &str = "https://json-schema.org/draft/2020-12/schema";
pub(crate) const DEPTH: usize = 192;

#[expect(
    clippy::expect_used,
    reason = "vis-gen checks the embedded meta-schema against its source"
)]
pub(crate) fn bundled() -> &'static [Value] {
    static DOCS: OnceLock<Vec<Value>> = OnceLock::new();
    DOCS.get_or_init(|| {
        serde_json::from_slice(&vis_codec::compression::embedded(include_bytes!(
            "meta.gen.json.zst"
        )))
        .expect("bundled meta-schema JSON")
    })
}

#[derive(Clone)]
pub(crate) struct Entry<'a> {
    pub schema: &'a Value,
    pub base: String,
}

/// What schemas can name in some documents. A name that they do not have is in the documents
/// `below`, which many schemas share.
#[derive(Default)]
pub(crate) struct Documents<'a> {
    below: Option<&'a Documents<'a>>,
    resources: BTreeMap<String, Entry<'a>>,
    dynamic: BTreeMap<String, BTreeMap<&'a str, Entry<'a>>>,
    patterns: BTreeMap<&'a str, Regex>,
    annotate: bool,
}

/// The bundled meta-schemas. A walk over them takes longer than most checks, so it runs once.
#[expect(
    clippy::expect_used,
    reason = "vis-gen checks the embedded meta-schema against its source"
)]
pub(crate) fn meta() -> &'static Documents<'static> {
    static META: OnceLock<Documents<'static>> = OnceLock::new();
    META.get_or_init(|| {
        let mut meta = Documents::default();
        for doc in bundled() {
            meta.walk(doc, "", &mut String::new(), 0)
                .expect("bundled meta-schema");
        }
        meta
    })
}

/// One schema and the documents that it can name.
pub(crate) struct Index<'a> {
    pub root: Entry<'a>,
    documents: Documents<'a>,
}

impl<'a> Index<'a> {
    pub fn build(root: &'a Value, below: &'a Documents<'a>) -> Result<Self, Problem> {
        let mut documents = Documents::above(below);
        documents.walk(root, "", &mut String::new(), 0)?;
        let root = Entry {
            schema: root,
            base: base_of("", root),
        };
        for name in [String::new(), root.base.clone()] {
            documents.resources.insert(name, root.clone());
        }
        Ok(Self { root, documents })
    }
}

impl<'a> std::ops::Deref for Index<'a> {
    type Target = Documents<'a>;

    fn deref(&self) -> &Documents<'a> {
        &self.documents
    }
}

impl<'a> Documents<'a> {
    fn above(below: &'a Self) -> Self {
        Self {
            below: Some(below),
            annotate: below.annotate,
            ..Self::default()
        }
    }

    /// The documents of a registry, each with the URI that names it.
    pub(crate) fn registry(documents: &[(&str, &'a Value)]) -> Result<Self, Problem> {
        let mut this = Self::above(meta());
        for &(uri, doc) in documents {
            let entry = Entry {
                schema: doc,
                base: uri.to_owned(),
            };
            this.resources.insert(uri.to_owned(), entry);
            this.walk(doc, uri, &mut String::new(), 0)?;
        }
        Ok(this)
    }

    /// True when a schema reads what the keywords beside it covered.
    pub(crate) const fn annotate(&self) -> bool {
        self.annotate
    }

    /// These documents, then those below them.
    fn layers(&self) -> impl Iterator<Item = &Self> {
        std::iter::successors(Some(self), |documents| documents.below)
    }

    fn resource(&self, name: &str) -> Option<&Entry<'a>> {
        self.layers().find_map(|layer| layer.resources.get(name))
    }

    fn pattern(&mut self, text: &'a str, path: &str) -> Result<(), Problem> {
        if !self.patterns.contains_key(text) {
            let pattern = regex::compile(text).map_err(|why| {
                problem(
                    path,
                    "pattern",
                    format!("invalid regular expression at {path}: {why}"),
                )
            })?;
            self.patterns.insert(text, pattern);
        }
        Ok(())
    }

    pub fn matches(&self, pattern: &str, text: &str) -> bool {
        let known = self.layers().find_map(|layer| layer.patterns.get(pattern));
        known.is_some_and(|p| p.is_match(text))
    }

    fn walk(
        &mut self,
        schema: &'a Value,
        parent: &str,
        path: &mut String,
        depth: usize,
    ) -> Result<(), Problem> {
        if depth > DEPTH {
            return Err(problem(path, "", "schema recursion did not terminate"));
        }
        let Some(map) = schema.as_object() else {
            return Ok(());
        };
        if let Some(pattern) = schema.get("pattern").and_then(Value::as_str) {
            let len = path.len();
            uri::push(path, "pattern");
            self.pattern(pattern, path)?;
            path.truncate(len);
        }
        let base = base_of(parent, schema);
        let mut empty = String::new();
        let path = if schema.get("$id").is_some_and(Value::is_string) {
            self.resources.insert(
                base.clone(),
                Entry {
                    schema,
                    base: base.clone(),
                },
            );
            &mut empty
        } else {
            path
        };
        for key in ["$anchor", "$dynamicAnchor"] {
            if let Some(a) = schema.get(key).and_then(Value::as_str) {
                let entry = Entry {
                    schema,
                    base: base.clone(),
                };
                self.resources
                    .insert([&base, "#", a].concat(), entry.clone());
                if key == "$dynamicAnchor" {
                    self.dynamic
                        .entry(base.clone())
                        .or_default()
                        .insert(a, entry);
                }
            }
        }
        for (key, value) in map {
            let len = path.len();
            uri::push(path, key);
            match key.as_str() {
                "additionalProperties"
                | "contains"
                | "contentSchema"
                | "else"
                | "if"
                | "not"
                | "propertyNames"
                | "then"
                | "unevaluatedItems"
                | "unevaluatedProperties"
                | "additionalItems" => {
                    self.annotate |= key.starts_with("unevaluated");
                    self.walk(value, &base, path, depth + 1)?;
                }
                "allOf" | "anyOf" | "oneOf" | "prefixItems" | "items" if value.is_array() => {
                    for (i, child) in value.as_array().into_iter().flatten().enumerate() {
                        let parent = path.len();
                        uri::push(path, &i.to_string());
                        self.walk(child, &base, path, depth + 1)?;
                        path.truncate(parent);
                    }
                }
                "items" => self.walk(value, &base, path, depth + 1)?,
                "$defs" | "definitions" | "dependencies" | "dependentSchemas"
                | "patternProperties" | "properties" => {
                    for (name, child) in value.as_object().into_iter().flatten() {
                        let parent = path.len();
                        uri::push(path, name);
                        if key == "patternProperties" {
                            self.pattern(name, path)?;
                        }
                        self.walk(child, &base, path, depth + 1)?;
                        path.truncate(parent);
                    }
                }
                _ => (),
            }
            path.truncate(len);
        }
        Ok(())
    }

    pub fn lookup(&self, u: &str) -> Option<Entry<'a>> {
        let (base, fragment) = uri::fragment(u);
        if let Some(entry) = self.resource(u) {
            return Some(entry.clone());
        }
        let mut entry = self.resource(base)?.clone();
        if fragment.is_empty() {
            return Some(entry);
        }
        for token in fragment.strip_prefix('/')?.split('/') {
            let key = uri::token(token);
            entry.schema = if let Some(a) = entry.schema.as_array() {
                a.get(if let Some(k) = key.strip_prefix('+') {
                    k.parse().ok()?
                } else {
                    key.parse::<usize>().ok()?
                })?
            } else {
                entry.schema.get(key.as_ref())?
            };
            if entry.schema.get("$id").is_some_and(Value::is_string) {
                entry.base = base_of(&entry.base, entry.schema);
            }
        }
        Some(entry)
    }

    pub fn target(&self, u: &str, dynamic: bool, scope: &[String]) -> Option<Entry<'a>> {
        let entry = self.lookup(u);
        let (_, fragment) = uri::fragment(u);
        if dynamic
            && !fragment.is_empty()
            && !fragment.starts_with('/')
            && entry.as_ref().is_none_or(|e| {
                e.schema.get("$dynamicAnchor").and_then(Value::as_str) == Some(fragment)
            })
        {
            for base in scope {
                let anchor = |layer: &Self| layer.dynamic.get(base)?.get(fragment).cloned();
                if let Some(anchor) = self.layers().find_map(anchor) {
                    return Some(anchor);
                }
            }
        }
        entry
    }

    pub fn check_refs(&self, root: &Value) -> Result<(), Vec<Problem>> {
        let mut errors = Vec::new();
        self.walk_refs(root, "", &mut String::new(), 0, &mut errors);
        if errors.is_empty() {
            Ok(())
        } else {
            Err(errors)
        }
    }

    fn walk_refs(
        &self,
        node: &Value,
        base: &str,
        path: &mut String,
        depth: usize,
        errors: &mut Vec<Problem>,
    ) {
        if depth > DEPTH {
            errors.push(problem(path, "", "schema recursion did not terminate"));
            return;
        }
        let len = path.len();
        if let Some(object) = node.as_object() {
            let base = base_of(base, node);
            if let Some(r) = node.get("$ref").and_then(Value::as_str)
                && self.lookup(&uri::resolve(&base, r)).is_none()
            {
                let message = format!(
                    "cannot resolve $ref {} (only references inside the schema resolve)",
                    crate::eval::quoted(r)
                );
                if !errors.iter().any(|e| e.message == message) {
                    uri::push(path, "$ref");
                    errors.push(problem(path, "$ref", message));
                    path.truncate(len);
                }
            }
            for (key, child) in object {
                if matches!(key.as_str(), "const" | "default" | "enum" | "examples") {
                    continue;
                }
                uri::push(path, key);
                self.walk_refs(child, &base, path, depth + 1, errors);
                path.truncate(len);
            }
        } else if let Some(array) = node.as_array() {
            for (i, child) in array.iter().enumerate() {
                uri::push(path, &i.to_string());
                self.walk_refs(child, base, path, depth + 1, errors);
                path.truncate(len);
            }
        }
    }
}

pub(crate) fn problem(path: &str, keyword: &str, message: impl Into<String>) -> Problem {
    Problem {
        instance_path: String::new(),
        schema_path: path.to_owned(),
        keyword: keyword.to_owned(),
        message: message.into(),
        params: Box::default(),
    }
}

pub(crate) fn base_of(base: &str, schema: &Value) -> String {
    if let Some(id) = schema.get("$id").and_then(Value::as_str) {
        uri::fragment(&uri::resolve(base, id)).0.to_owned()
    } else {
        base.to_owned()
    }
}
