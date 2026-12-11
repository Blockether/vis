//! Project the owner tree into the client tree. Local inputs never patch the owner tree.

use std::collections::{HashMap, HashSet};
use std::sync::Arc;

use serde_json::{Map, Value};

use super::model::{SortKey, items, text, walk};
use super::schema;
use vis_expr::{self as expr, Action, Env, Expr, Path, Root, Scope};

#[derive(Clone, Debug)]
pub(super) struct Logic {
    pub source: Value,
    pub state: Value,
    definitions: HashMap<String, Definition>,
    branches: HashMap<String, Branch>,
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
    copy: Option<Arc<EachCopy>>,
    value: Option<Arc<Value>>,
    index: usize,
}

#[derive(Clone, Debug, PartialEq)]
struct EachCopy {
    each_id: String,
    key: String,
}

#[derive(Clone, Debug)]
struct CopyTarget {
    template: String,
    copy: Arc<EachCopy>,
}

#[derive(Clone, Debug)]
struct Cached {
    raw_id: String,
    item: Item,
    result: Arc<Computed>,
}

#[derive(Clone, Debug, Default)]
struct Branch {
    reads: Vec<Path>,
    cached: HashMap<String, Cached>,
    tabs: HashMap<String, Tabs>,
    copies: HashMap<String, CopyTarget>,
    each_ids: HashMap<String, Vec<String>>,
    shown: bool,
    spent: usize,
    exhausted: bool,
}

impl Branch {
    fn reusable(&self, remaining: usize) -> bool {
        if self.exhausted {
            remaining == self.spent
        } else {
            remaining >= self.spent
        }
    }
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
                if (key != "value" || !value.is_null()) && fits(field, &value) {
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
    Path::parse(root, node.get(field)?.as_str()?, "").ok()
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
            branches: HashMap::new(),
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
        let mut old_branches = std::mem::take(&mut self.branches);
        for node in items(&self.source["nodes"]) {
            let id = text(&node["id"]);
            let mut branch = old_branches.remove(id).unwrap_or_default();
            branch.cached.retain(|_, entry| unchanged(&entry.raw_id));
            branch.reads = tree_reads(node, &self.definitions);
            self.branches.insert(id.into(), branch);
        }
        self.local_tabs.retain(|_, (raw_id, _)| unchanged(raw_id));
    }

    pub fn project(&mut self) -> Value {
        let mut view = shallow(&self.source, &["nodes"]);
        self.update(&mut view, None);
        view
    }

    fn update(&mut self, view: &mut Value, change: Option<Change<'_>>) -> bool {
        if change.as_ref().is_some_and(|change| {
            !self
                .branches
                .values()
                .any(|branch| change.affects(branch, &self.state))
        }) {
            return false;
        }
        // Visible roots are stored in source order; move the quiet branches, not their children.
        let mut old_nodes = view["nodes"].take();
        let mut previous = old_nodes.as_array_mut().into_iter().flatten();
        let mut remaining = expr::limits::EXPANDED_NODES;
        let mut changed = false;
        let nodes: Vec<_> = items(&self.source["nodes"])
            .iter()
            .filter_map(|node| {
                let branch = self.branches.get_mut(text(&node["id"]))?;
                let old = if change.is_some() && branch.shown {
                    previous.next().map(Value::take)
                } else {
                    None
                };
                if change
                    .as_ref()
                    .is_some_and(|change| !change.affects(branch, &self.state))
                    && branch.reusable(remaining)
                {
                    remaining -= branch.spent;
                    return old;
                }
                changed = true;
                let (next, out) = Project::build(
                    branch,
                    &self.definitions,
                    &self.state,
                    &self.local_tabs,
                    node,
                    change.as_ref(),
                    remaining,
                );
                remaining -= next.spent;
                *branch = next;
                out
            })
            .collect();
        view["nodes"] = nodes.into();
        changed
    }

    fn cached(&self, id: &str) -> Option<&Cached> {
        self.branches
            .values()
            .find_map(|branch| branch.cached.get(id))
    }

    pub fn tabs(&self, id: &str) -> Option<&Tabs> {
        self.branches
            .values()
            .find_map(|branch| branch.tabs.get(id))
    }

    pub fn choose(&mut self, view: &mut Value, id: &str, child: &str) -> Option<()> {
        let tabs = self.tabs(id)?;
        if !tabs.choices.iter().any(|t| t.id == child) || tabs.open == child {
            return None;
        }
        if let Some(path) = tabs.path.clone() {
            let action = Action::Set(path, Expr::Lit(child.into()));
            let next = expr::run(std::slice::from_ref(&action), &self.state, &Value::Null, 0)?;
            let before = std::mem::replace(&mut self.state, next);
            self.update(
                view,
                Some(Change::State {
                    before: &before,
                    writes: std::slice::from_ref(action.target()),
                }),
            );
        } else {
            let raw_id = self.cached(id)?.raw_id.clone();
            self.local_tabs.insert(id.into(), (raw_id, child.into()));
            self.update(view, Some(Change::Tab(id)));
        }
        Some(())
    }

    pub fn press(&mut self, view: &mut Value, id: &str) -> Option<()> {
        let cached = self.cached(id)?;
        let definition = self.definitions.get(&cached.raw_id)?;
        if definition.actions.is_empty() {
            return None;
        }
        let item = &cached.item;
        let next = expr::run(
            &definition.actions,
            &self.state,
            item.value.as_deref().unwrap_or(&Value::Null),
            item.index,
        )?;
        if next == self.state {
            return None;
        }
        let writes: Vec<_> = definition
            .actions
            .iter()
            .map(|action| action.target().clone())
            .collect();
        let before = std::mem::replace(&mut self.state, next);
        self.update(
            view,
            Some(Change::State {
                before: &before,
                writes: &writes,
            }),
        )
        .then_some(())
    }

    pub fn activation(&self, id: &str) -> Option<Value> {
        let target = self
            .branches
            .values()
            .find_map(|branch| branch.copies.get(id))?;
        Some(
            serde_json::json!({"action":"activate", "node_id":target.template,
            "copy":{"each_id":target.copy.each_id, "key":target.copy.key}}),
        )
    }

    pub fn each_ids(&self, id: &str) -> &[String] {
        self.branches
            .values()
            .find_map(|branch| branch.each_ids.get(id))
            .map_or(&[], Vec::as_slice)
    }

    pub fn each_is_empty(&self, id: &str) -> bool {
        self.cached(id)
            .is_some_and(|c| items(&c.result.list).is_empty())
    }

    #[cfg(test)]
    pub fn bound(&self, id: &str, field: &str) -> Option<&Value> {
        self.cached(id)?.result.fields.get(field)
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

fn tree_reads(node: &Value, definitions: &HashMap<String, Definition>) -> Vec<Path> {
    let mut reads = Vec::new();
    for node in std::iter::once(node).chain(walk(&node["children"])) {
        if let Some(def) = definitions.get(text(&node["id"])) {
            for path in def.reads.iter().chain(&def.tab_path) {
                if !reads.contains(path) {
                    reads.push(path.clone());
                }
            }
        }
        if let Some(path) = path(&node["sort"], "state", Root::State)
            && !reads.contains(&path)
        {
            reads.push(path);
        }
    }
    reads
}

enum Change<'a> {
    State {
        before: &'a Value,
        writes: &'a [Path],
    },
    Tab(&'a str),
}

impl Change<'_> {
    fn affects(&self, branch: &Branch, state: &Value) -> bool {
        match self {
            Self::Tab(id) => branch.tabs.contains_key(*id),
            Self::State { .. } => self.changes_reads(&branch.reads, state),
        }
    }

    fn changes_reads(&self, reads: &[Path], state: &Value) -> bool {
        let Self::State { before, writes } = self else {
            return false;
        };
        reads.iter().any(|read| {
            writes.iter().any(|write| read.overlaps(write)) && read.read(before) != read.read(state)
        })
    }
}

struct Project<'a> {
    definitions: &'a HashMap<String, Definition>,
    state: &'a Value,
    local_tabs: &'a HashMap<String, (String, String)>,
    old: &'a Branch,
    next: Branch,
    change: Option<&'a Change<'a>>,
    remaining: usize,
}

impl Project<'_> {
    fn build(
        old: &mut Branch,
        definitions: &HashMap<String, Definition>,
        state: &Value,
        local_tabs: &HashMap<String, (String, String)>,
        node: &Value,
        change: Option<&Change<'_>>,
        remaining: usize,
    ) -> (Branch, Option<Value>) {
        let reads = std::mem::take(&mut old.reads);
        let mut project = Project {
            definitions,
            state,
            local_tabs,
            old,
            next: Branch {
                reads,
                ..Branch::default()
            },
            change,
            remaining,
        };
        let item = Item::default();
        let out = project
            .bound(node, "", &item)
            .map(|out| project.children(node, out, "", &item));
        project.next.shown = out.is_some();
        project.next.spent = remaining - project.remaining;
        project.next.exhausted = project.remaining == 0;
        (project.next, out)
    }

    fn compute(&mut self, id: &str, raw_id: &str, def: &Definition, item: &Item) -> Arc<Computed> {
        let cached = self
            .old
            .cached
            .get(id)
            .filter(|old| {
                old.raw_id == raw_id
                    && old.item == *item
                    && self
                        .change
                        .is_none_or(|change| !change.changes_reads(&def.reads, self.state))
            })
            .cloned()
            .unwrap_or_else(|| Cached {
                raw_id: raw_id.into(),
                item: item.clone(),
                result: Arc::new(def.compute(&Env {
                    state: self.state,
                    item: item.value.as_deref().unwrap_or(&Value::Null),
                    index: item.index,
                })),
            });
        let result = cached.result.clone();
        self.next.cached.insert(id.into(), cached);
        result
    }

    fn bound(&mut self, node: &Value, prefix: &str, item: &Item) -> Option<Value> {
        let raw_id = text(&node["id"]);
        let id = format!("{prefix}{raw_id}");
        let computed = self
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
                self.count_copy(item)?;
                let out = self.bound(node, prefix, item)?;
                Some(self.children(node, out, prefix, item))
            })
            .collect()
    }

    fn count_copy(&mut self, item: &Item) -> Option<()> {
        if item.copy.is_some() {
            self.remaining = self.remaining.checked_sub(1)?;
        }
        Some(())
    }

    fn children(&mut self, node: &Value, mut out: Value, prefix: &str, item: &Item) -> Value {
        let id = text(&out["id"]);
        if let Some(copy) = &item.copy
            && matches!(text(&node["type"]), "button" | "card")
        {
            self.next.copies.insert(
                id.into(),
                CopyTarget {
                    template: text(&node["id"]).into(),
                    copy: Arc::clone(copy),
                },
            );
        }
        if let Some(children) = node["children"].as_array() {
            out["children"] = match text(&node["type"]) {
                "tabs" => self.tabs(node, &out, children, prefix, item),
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
        out: &Value,
        children: &[Value],
        prefix: &str,
        item: &Item,
    ) -> Vec<Value> {
        let id = text(&out["id"]);
        let available: Vec<_> = children
            .iter()
            .filter_map(|child| Some((child, self.bound(child, prefix, item)?)))
            .collect();
        let path = self
            .definitions
            .get(text(&node["id"]))
            .and_then(|d| d.tab_path.clone());
        let selected = path
            .as_ref()
            .and_then(|p| p.read(self.state).as_str())
            .or_else(|| self.local_tabs.get(id).map(|(_, choice)| choice.as_str()));
        let pick = |candidate: &str| available.iter().find(|(child, _)| child["id"] == candidate);
        let open = selected
            .and_then(pick)
            .or_else(|| out["default"].as_str().and_then(pick))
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
        self.next.tabs.insert(
            id.into(),
            Tabs {
                choices,
                open: open.map_or("", |(child, _)| text(&child["id"])).into(),
                path,
            },
        );
        open.filter(|_| self.count_copy(item).is_some())
            .map(|(child, out)| self.children(child, out.clone(), prefix, item))
            .into_iter()
            .collect()
    }

    fn each(&mut self, node: &Value, id: &str, children: &[Value]) -> Vec<Value> {
        let Some((_, key)) = self
            .definitions
            .get(text(&node["id"]))
            .and_then(|d| d.list.as_ref())
        else {
            return Vec::new();
        };
        let Some(result) = self.next.cached.get(id).map(|c| c.result.clone()) else {
            return Vec::new();
        };
        let mut seen = HashSet::new();
        let mut expanded = Vec::new();
        let mut ids = Vec::new();
        let reorderable = node.get("is_reorderable").and_then(Value::as_bool) == Some(true)
            && node
                .get("items")
                .and_then(|v| v.get("$lit"))
                .is_some_and(Value::is_array);
        for (index, item) in ordered_items(node, &result.list, self.state) {
            if self.remaining == 0 {
                break;
            }
            let key = expr::text(key.read(item));
            if key.is_empty() || !seen.insert(key.clone()) {
                continue;
            }
            let prefix = format!("{id}/{key}/");
            if reorderable {
                ids.push(key.clone());
            }
            let item = Item {
                copy: Some(Arc::new(EachCopy {
                    each_id: id.into(),
                    key,
                })),
                value: Some(Arc::new(item.clone())),
                index,
            };
            expanded.extend(self.nodes(children, &prefix, &item));
        }
        if reorderable {
            self.next.each_ids.insert(id.into(), ids);
        }
        expanded
    }
}

fn ordered_items<'a>(node: &Value, list: &'a Value, state: &Value) -> Vec<(usize, &'a Value)> {
    let rows = items(list)
        .iter()
        .take(expr::limits::EACH_ITEMS)
        .enumerate();
    let Some((key, numeric, descending)) = each_sort(node, state) else {
        return rows.collect();
    };
    let mut keyed: Vec<_> = rows
        .map(|row| (row, SortKey::typed(key.read(row.1), numeric)))
        .collect();
    keyed.sort_by(|(_, a), (_, b)| SortKey::compare(*a, *b, descending));
    keyed.into_iter().map(|(row, _)| row).collect()
}

fn each_sort(node: &Value, state: &Value) -> Option<(Path, bool, bool)> {
    let spec = node.get("sort")?;
    let slot = path(spec, "state", Root::State)?.read(state);
    let key = spec.get("keys")?.get(slot.get("by")?.as_str()?)?;
    let descending = match slot.get("dir")?.as_str()? {
        "asc" => false,
        "desc" => true,
        _ => return None,
    };
    let numeric = key.get("kind").and_then(Value::as_str) == Some("number");
    Some((path(key, "path", Root::Item)?, numeric, descending))
}
