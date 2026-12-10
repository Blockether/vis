//! Project the owner tree into the client tree. Local inputs never patch the owner tree.

use std::collections::{HashMap, HashSet};
use std::sync::Arc;

use serde_json::{Map, Value};

use super::expr::{self, Action, Env, Expr, Path, Root, Scope};
use super::model::{items, text, walk};
use super::schema;

#[derive(Clone, Debug)]
pub(super) struct Logic {
    pub source: Value,
    pub state: Value,
    definitions: HashMap<String, Definition>,
    cached: HashMap<String, Cached>,
    tab_choices: HashMap<String, Tabs>,
    local_tabs: HashMap<String, (String, String)>,
}

#[derive(Clone, Debug, Default)]
struct Definition {
    signature: Vec<Option<Value>>,
    has_item: bool,
    when: Option<Expr>,
    bindings: Vec<(String, &'static Value, Expr)>,
    list: Option<(Expr, Path)>,
    tab_path: Option<Path>,
    actions: Vec<Action>,
    reads: Vec<Path>,
}

#[derive(Clone, Debug, Default, PartialEq)]
struct Item {
    value: Option<Arc<Value>>,
    index: usize,
}

#[derive(Clone, Debug)]
struct Cached {
    raw_id: String,
    item: Item,
    result: Arc<Computed>,
}

#[derive(Debug)]
struct Computed {
    shown: bool,
    fields: Map<String, Value>,
    list: Value,
}

#[derive(Clone, Debug)]
pub(super) struct Tab {
    pub id: String,
    pub label: String,
}

#[derive(Clone, Debug, Default)]
pub(super) struct Tabs {
    pub choices: Vec<Tab>,
    pub open: String,
    path: Option<Path>,
}

impl Definition {
    fn compile(node: &Value, scope: Scope, signature: Vec<Option<Value>>) -> Self {
        let kind = text(&node["type"]);
        let compile = |key| expr::compile(node.get(key)?, scope, "").ok();
        let mut def = Self {
            signature,
            has_item: scope.has_item,
            when: compile("when"),
            bindings: bindings(node, kind, scope),
            list: (kind == "each" && !scope.has_item)
                .then(|| Some((compile("items")?, path(node, "key", Root::Item)?)))
                .flatten(),
            tab_path: (kind == "tabs")
                .then(|| path(node, "state", Root::State))
                .flatten(),
            actions: expr::compile_actions(&node["on"], scope, "").unwrap_or_default(),
            reads: Vec::new(),
        };
        for expr in def
            .when
            .iter()
            .chain(def.bindings.iter().map(|(_, _, e)| e))
        {
            expr.reads(&mut def.reads);
        }
        if let Some((list, _)) = &def.list {
            list.reads(&mut def.reads);
        }
        def.reads.retain(|p| p.root == Root::State);
        def
    }

    fn compute(&self, env: &Env<'_>) -> Computed {
        let shown = self
            .when
            .as_ref()
            .is_none_or(|e| expr::truthy(&e.eval(env)));
        let mut fields = Map::new();
        if shown {
            for (key, field, expr) in &self.bindings {
                let value = expr.eval(env);
                if fits(field, &value) {
                    fields.insert(key.clone(), value);
                }
            }
        }
        let list = self
            .list
            .as_ref()
            .filter(|_| shown)
            .map_or(Value::Null, |(e, _)| e.eval(env));
        Computed {
            shown,
            fields,
            list,
        }
    }
}

fn path(node: &Value, field: &str, root: Root) -> Option<Path> {
    Path::parse(root, node[field].as_str()?, "").ok()
}

fn bindings(node: &Value, kind: &str, scope: Scope) -> Vec<(String, &'static Value, Expr)> {
    let properties = &schema::component(kind)["properties"];
    node["bind"]
        .as_object()
        .into_iter()
        .flatten()
        .filter_map(|(key, value)| {
            let field = properties.get(key)?;
            let e = expr::compile(value, scope, "").ok()?;
            Some((key.clone(), field, e))
        })
        .collect()
}

fn fits(field: &Value, value: &Value) -> bool {
    if let Some(reference) = field["$ref"].as_str() {
        if let Some(name) = reference.strip_prefix("#/$defs/") {
            return fits(schema::definition(name), value);
        }
        return reference.ends_with("/non_blank_string") && value.is_string();
    }
    if let Some(enumerated) = field["enum"].as_array() {
        return enumerated.contains(value);
    }
    if let Some(expected) = field.get("const") {
        return expected == value;
    }
    if let Some(alts) = field["oneOf"].as_array() {
        return alts.iter().any(|alt| fits(alt, value));
    }
    match text(&field["type"]) {
        "string" => value.is_string(),
        "integer" => value.as_f64().is_some_and(|n| n.fract() == 0.0),
        "number" => value.is_number(),
        "boolean" => value.is_boolean(),
        "null" => value.is_null(),
        _ => false,
    }
}

fn has_logic(node: &Value) -> bool {
    matches!(text(&node["type"]), "each" | "tabs" | "dialog")
        || ["when", "bind", "on"]
            .iter()
            .any(|key| node.get(key).is_some())
}

fn compile_nodes(
    nodes: &Value,
    scope: Scope,
    old: &mut HashMap<String, Definition>,
    out: &mut HashMap<String, Definition>,
    changed: &mut HashSet<String>,
) {
    for node in items(nodes) {
        if has_logic(node) {
            let id = text(&node["id"]);
            let signature = ["type", "when", "bind", "on", "items", "key", "state"]
                .iter()
                .map(|key| node.get(key).cloned())
                .collect::<Vec<_>>();
            let def = old
                .remove(id)
                .filter(|def| def.has_item == scope.has_item && def.signature == signature)
                .unwrap_or_else(|| {
                    changed.insert(id.into());
                    Definition::compile(node, scope, signature)
                });
            out.insert(id.into(), def);
        }
        compile_nodes(
            &node["children"],
            Scope {
                has_item: scope.has_item || node["type"] == "each",
            },
            old,
            out,
            changed,
        );
    }
}

impl Logic {
    pub fn needed(view: &Value) -> bool {
        view["state"].is_object() || walk(&view["nodes"]).any(has_logic)
    }

    pub fn new(source: Value) -> Self {
        let state = source["state"]
            .as_object()
            .cloned()
            .unwrap_or_default()
            .into();
        let mut logic = Self {
            source,
            state,
            definitions: HashMap::new(),
            cached: HashMap::new(),
            tab_choices: HashMap::new(),
            local_tabs: HashMap::new(),
        };
        logic.compile();
        logic
    }

    pub fn compile(&mut self) {
        let mut old = std::mem::take(&mut self.definitions);
        let mut changed = HashSet::new();
        compile_nodes(
            &self.source["nodes"],
            Scope { has_item: false },
            &mut old,
            &mut self.definitions,
            &mut changed,
        );
        let unchanged = |id: &str| self.definitions.contains_key(id) && !changed.contains(id);
        self.cached.retain(|_, entry| unchanged(&entry.raw_id));
        self.local_tabs.retain(|_, (raw_id, _)| unchanged(raw_id));
    }

    pub fn project(&mut self, before: Option<&Value>) -> Value {
        let mut build = Project {
            logic: self,
            before,
            cached: HashMap::new(),
            tabs: HashMap::new(),
            remaining: expr::limits::EXPANDED_NODES,
        };
        let mut view = shallow(&build.logic.source, &["nodes"]);
        let nodes = build.nodes(items(&build.logic.source["nodes"]), "", &Item::default());
        view["nodes"] = nodes.into();
        let Project { cached, tabs, .. } = build;
        self.cached = cached;
        self.tab_choices = tabs;
        view
    }

    pub fn tabs(&self, id: &str) -> Option<&Tabs> {
        self.tab_choices.get(id)
    }

    pub fn choose(&mut self, id: &str, child: &str) -> Option<Value> {
        let tabs = self.tabs(id)?;
        if !tabs.choices.iter().any(|t| t.id == child) || tabs.open == child {
            return None;
        }
        let before = self.state.clone();
        if let Some(path) = tabs.path.clone() {
            Action::Set(path, Expr::Lit(child.into())).apply(&mut self.state, &Value::Null, 0);
        } else {
            let raw_id = self.cached.get(id)?.raw_id.clone();
            self.local_tabs.insert(id.into(), (raw_id, child.into()));
        }
        Some(self.project(Some(&before)))
    }

    pub fn press(&mut self, id: &str) -> Option<Value> {
        let cached = self.cached.get(id)?;
        let definition = self.definitions.get(&cached.raw_id)?;
        if definition.actions.is_empty() {
            return None;
        }
        let item = &cached.item;
        let before = self.state.clone();
        for action in &definition.actions {
            action.apply(
                &mut self.state,
                item.value.as_deref().unwrap_or(&Value::Null),
                item.index,
            );
        }
        (before != self.state).then(|| self.project(Some(&before)))
    }

    pub fn each_is_empty(&self, id: &str) -> bool {
        self.cached
            .get(id)
            .is_some_and(|c| items(&c.result.list).is_empty())
    }

    #[cfg(test)]
    pub fn bound(&self, id: &str, field: &str) -> Option<&Value> {
        self.cached.get(id)?.result.fields.get(field)
    }
}

fn shallow(node: &Value, omit: &[&str]) -> Value {
    Value::Object(
        node.as_object()
            .into_iter()
            .flatten()
            .filter(|(k, _)| !omit.contains(&k.as_str()))
            .map(|(k, v)| (k.clone(), v.clone()))
            .collect(),
    )
}

struct Project<'a> {
    logic: &'a Logic,
    before: Option<&'a Value>,
    cached: HashMap<String, Cached>,
    tabs: HashMap<String, Tabs>,
    remaining: usize,
}

impl Project<'_> {
    fn compute(&mut self, id: &str, raw_id: &str, def: &Definition, item: &Item) -> Arc<Computed> {
        let cached = self
            .logic
            .cached
            .get(id)
            .filter(|old| {
                old.raw_id == raw_id
                    && old.item == *item
                    && self.before.is_none_or(|before| {
                        def.reads
                            .iter()
                            .all(|p| p.read(before) == p.read(&self.logic.state))
                    })
            })
            .cloned()
            .unwrap_or_else(|| Cached {
                raw_id: raw_id.into(),
                item: item.clone(),
                result: Arc::new(def.compute(&Env {
                    state: &self.logic.state,
                    item: item.value.as_deref().unwrap_or(&Value::Null),
                    index: item.index,
                })),
            });
        let result = cached.result.clone();
        self.cached.insert(id.into(), cached);
        result
    }

    fn bound(&mut self, node: &Value, prefix: &str, item: &Item) -> Option<Value> {
        if !prefix.is_empty() {
            self.remaining = self.remaining.checked_sub(1)?;
        }
        let raw_id = text(&node["id"]);
        let id = format!("{prefix}{raw_id}");
        let computed = self
            .logic
            .definitions
            .get(raw_id)
            .map(|def| self.compute(&id, raw_id, def, item));
        if computed.as_ref().is_some_and(|v| !v.shown) {
            return None;
        }
        let omit: &[&str] = if node["type"] == "each" {
            &["children", "when", "bind", "on", "items"]
        } else {
            &["children", "when", "bind", "on"]
        };
        let mut out = shallow(node, omit);
        if !prefix.is_empty() {
            out["id"] = Value::String(id);
        }
        if let Some(computed) = computed {
            out.as_object_mut()?.extend(computed.fields.clone());
        }
        if out["type"] == "dialog" && out["is_open"] != true {
            return None;
        }
        Some(out)
    }

    fn nodes(&mut self, nodes: &[Value], prefix: &str, item: &Item) -> Vec<Value> {
        nodes
            .iter()
            .filter_map(|node| {
                let out = self.bound(node, prefix, item)?;
                Some(self.children(node, out, prefix, item))
            })
            .collect()
    }

    fn children(&mut self, node: &Value, mut out: Value, prefix: &str, item: &Item) -> Value {
        let id = text(&out["id"]);
        if let Some(children) = node["children"].as_array() {
            out["children"] = match text(&node["type"]) {
                "tabs" => self.tabs(node, id, children, prefix, item),
                "each" => self.each(node, id, children),
                _ => self.nodes(children, prefix, item),
            }
            .into();
        }
        out
    }

    fn tabs(
        &mut self,
        node: &Value,
        id: &str,
        children: &[Value],
        prefix: &str,
        item: &Item,
    ) -> Vec<Value> {
        let available: Vec<_> = children
            .iter()
            .filter_map(|child| Some((child, self.bound(child, prefix, item)?)))
            .collect();
        let path = self
            .logic
            .definitions
            .get(text(&node["id"]))
            .and_then(|d| d.tab_path.clone());
        let selected = path
            .as_ref()
            .and_then(|p| p.read(&self.logic.state).as_str())
            .or_else(|| {
                self.logic
                    .local_tabs
                    .get(id)
                    .map(|(_, choice)| choice.as_str())
            });
        let pick = |candidate: &str| available.iter().find(|(child, _)| child["id"] == candidate);
        let open = selected
            .and_then(pick)
            .or_else(|| node["default"].as_str().and_then(pick))
            .or_else(|| available.first());
        let choices = available
            .iter()
            .map(|(child, out)| {
                let id = text(&child["id"]);
                Tab {
                    id: id.into(),
                    label: out["label"].as_str().unwrap_or(id).into(),
                }
            })
            .collect();
        self.tabs.insert(
            id.into(),
            Tabs {
                choices,
                open: open.map_or("", |(child, _)| text(&child["id"])).into(),
                path,
            },
        );
        open.map(|(child, out)| self.children(child, out.clone(), prefix, item))
            .into_iter()
            .collect()
    }

    fn each(&mut self, node: &Value, id: &str, children: &[Value]) -> Vec<Value> {
        let Some((_, key)) = self
            .logic
            .definitions
            .get(text(&node["id"]))
            .and_then(|d| d.list.as_ref())
        else {
            return Vec::new();
        };
        let Some(result) = self.cached.get(id).map(|c| c.result.clone()) else {
            return Vec::new();
        };
        let mut seen = HashSet::new();
        let mut expanded = Vec::new();
        for (index, item) in items(&result.list)
            .iter()
            .take(expr::limits::EACH_ITEMS)
            .enumerate()
        {
            if self.remaining == 0 {
                break;
            }
            let key = expr::text(key.read(item));
            if key.is_empty() || !seen.insert(key.clone()) {
                continue;
            }
            let item = Item {
                value: Some(Arc::new(item.clone())),
                index,
            };
            expanded.extend(self.nodes(children, &format!("{id}/{key}/"), &item));
        }
        expanded
    }
}
