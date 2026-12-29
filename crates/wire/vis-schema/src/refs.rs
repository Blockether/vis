use crate::regex::Regex;
use crate::{Problem, regex, uri};
use serde_json::Value;
use std::{
    collections::{BTreeMap, HashMap},
    sync::{Arc, OnceLock},
};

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
    pub base: Arc<str>,
}

/// A pattern of shared documents. Most checks need few of them, so each compiles on its first use.
#[derive(Default)]
struct Pattern(OnceLock<Option<Regex>>);

impl Pattern {
    fn get(&self, text: &str) -> Option<&Regex> {
        self.0.get_or_init(|| regex::compile(text).ok()).as_ref()
    }
}

/// What schemas can name in some documents. A name that they do not have is in the documents
/// `below`, which many schemas share.
#[derive(Default)]
pub(crate) struct Documents<'a> {
    below: Option<&'a Documents<'a>>,
    resources: BTreeMap<Arc<str>, Entry<'a>>,
    dynamic: BTreeMap<Arc<str>, BTreeMap<&'a str, Entry<'a>>>,
    patterns: BTreeMap<&'a str, Pattern>,
    annotate: bool,
    /// Each `$ref` of shared documents with the base of its place, until `link` reads them.
    refs: Option<Vec<(&'a str, Arc<str>)>>,
    /// Where these references lead, by the address of their text.
    targets: HashMap<usize, Entry<'a>>,
}

/// The bundled meta-schemas. A walk over them takes longer than most checks, so it runs once.
#[expect(
    clippy::expect_used,
    reason = "vis-gen checks the embedded meta-schema against its source"
)]
pub(crate) fn meta() -> &'static Documents<'static> {
    static META: OnceLock<Documents<'static>> = OnceLock::new();
    META.get_or_init(|| {
        let mut meta = Documents {
            refs: Some(Vec::new()),
            ..Documents::default()
        };
        for doc in bundled() {
            meta.walk(doc, &"".into(), &mut String::new(), 0)
                .expect("bundled meta-schema");
        }
        meta.link();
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
        let empty: Arc<str> = "".into();
        documents.walk(root, &empty, &mut String::new(), 0)?;
        let root = Entry {
            schema: root,
            base: base_of(&empty, root),
        };
        for name in [empty, root.base.clone()] {
            documents.resources.insert(name, root.clone());
        }
        Ok(Self { root, documents })
    }

    /// The schema that `uri` names in `below`.
    pub(crate) fn named(uri: &str, below: &'a Documents<'a>) -> Option<Self> {
        Some(Self {
            root: below.lookup(uri)?,
            documents: Documents::above(below),
        })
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
        let mut this = Self {
            refs: Some(Vec::new()),
            ..Self::above(meta())
        };
        for &(uri, doc) in documents {
            let base: Arc<str> = uri.into();
            let entry = Entry {
                schema: doc,
                base: base.clone(),
            };
            this.resources.insert(base.clone(), entry);
            this.walk(doc, &base, &mut String::new(), 0)?;
        }
        this.link();
        Ok(this)
    }

    /// Find where each `$ref` leads once. A check follows the same few of them many times.
    fn link(&mut self) {
        let refs = self.refs.take().unwrap_or_default();
        let found = refs.into_iter().filter_map(|(text, base)| {
            let target = self.lookup(&uri::resolve(&base, text))?;
            Some((text.as_ptr().addr(), target))
        });
        self.targets = found.collect();
    }

    /// Compile every pattern.
    pub(crate) fn compile(&self) -> Result<(), Problem> {
        for text in self.patterns.keys() {
            regex::compile(text).map_err(|why| bad_pattern("", &why))?;
        }
        Ok(())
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
        if self.patterns.contains_key(text) {
            return Ok(());
        }
        let pattern = if self.refs.is_some() {
            Pattern::default()
        } else {
            let compiled = regex::compile(text).map_err(|why| bad_pattern(path, &why))?;
            Pattern(Some(compiled).into())
        };
        self.patterns.insert(text, pattern);
        Ok(())
    }

    pub fn matches(&self, pattern: &str, text: &str) -> bool {
        let known = self.layers().find_map(|layer| layer.patterns.get(pattern));
        known
            .and_then(|known| known.get(pattern))
            .is_some_and(|known| known.is_match(text))
    }

    fn walk(
        &mut self,
        schema: &'a Value,
        parent: &Arc<str>,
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
        if let Some(refs) = &mut self.refs
            && let Some(text) = schema.get("$ref").and_then(Value::as_str)
            // Empty texts have one address.
            && !text.is_empty()
        {
            refs.push((text, base.clone()));
        }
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
                let name = [&*base, "#", a].concat();
                self.resources.insert(name.into(), entry.clone());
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

    /// Where a `$ref` of shared documents leads.
    pub(crate) fn linked(&self, text: &str) -> Option<&Entry<'a>> {
        let place = Some(text).filter(|text| !text.is_empty())?.as_ptr().addr();
        self.layers().find_map(|layer| layer.targets.get(&place))
    }

    pub fn target(&self, u: &str, dynamic: bool, scope: &[Arc<str>]) -> Option<Entry<'a>> {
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
        self.walk_refs(root, &"".into(), &mut String::new(), 0, &mut errors);
        if errors.is_empty() {
            Ok(())
        } else {
            Err(errors)
        }
    }

    fn walk_refs(
        &self,
        node: &Value,
        base: &Arc<str>,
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
        params: crate::Params::None,
    }
}

fn bad_pattern(path: &str, why: &impl std::fmt::Display) -> Problem {
    let text = format!("invalid regular expression at {path}: {why}");
    problem(path, "pattern", text)
}

pub(crate) fn base_of(base: &Arc<str>, schema: &Value) -> Arc<str> {
    if let Some(id) = schema.get("$id").and_then(Value::as_str) {
        uri::fragment(&uri::resolve(base, id)).0.into()
    } else {
        base.clone()
    }
}
