//! What the nodes of a view share, and how an operation changes one.
use std::collections::BTreeMap;

use super::{Printer, WIDTH, ident};
use crate::shapes::{
    model::title,
    types::{Field, Form, Item, Kind, Variant, plain},
};

/// The keys that `set` changes, for each type of node.
pub(crate) type Targets = BTreeMap<String, Vec<String>>;

const NODE: &str = "/$defs/component";
const OPERATION: &str = "/$defs/live_op";
/// The fields that Vis reads without a look at the type of the node.
const SHARED: &[&str] = &[
    "id",
    "name",
    "label",
    "children",
    "threads",
    "is_required",
    "is_disabled",
    "is_selectable",
    "is_reorderable",
    "is_secret",
    "clicks",
    "when",
    "bind",
    "on",
];
/// The lists that Vis changes without a look at the type of the node.
const CHANGED: &[&str] = &["children"];
/// The operations whose given fields the type of the node limits.
const GIVEN: &[&str] = &["set", "append"];

fn variants<'a>(items: &[&'a Item], pointer: &str) -> &'a [Variant] {
    let mut items = items.iter();
    let item = items.find(|item| item.place.file == "view" && item.place.pointer == pointer);
    match item.map(|item| &item.form) {
        Some(Form::Tagged { variants, .. }) => variants,
        _ => &[],
    }
}

fn field<'a>(variant: &'a Variant, name: &str) -> Option<&'a Field> {
    variant.fields.iter().find(|field| field.name == name)
}

impl Printer {
    /// The functions of the nodes, for the module that has them.
    pub(super) fn nodes(&mut self, items: &[&Item], targets: &Targets) -> String {
        let nodes = variants(items, NODE);
        let operations = variants(items, OPERATION);
        if nodes.is_empty() {
            return String::new();
        }
        self.line("\nimpl Component {");
        for (index, name) in SHARED.iter().enumerate() {
            if index > 0 {
                self.out.push('\n');
            }
            self.reader(nodes, name);
        }
        for name in CHANGED {
            self.out.push('\n');
            self.changer(nodes, name);
        }
        self.line("}");
        for operation in operations {
            if GIVEN.contains(&operation.wire.as_str()) {
                self.given(operation);
            }
            if operation.wire == "set" {
                self.setters(nodes, operation, targets);
            }
        }
        std::mem::take(&mut self.out)
    }

    /// A function that gives the field `name` of any node.
    fn reader(&mut self, nodes: &[Variant], name: &str) {
        let Some(first) = nodes.iter().find_map(|node| field(node, name)) else {
            return;
        };
        let is_everywhere = nodes
            .iter()
            .all(|node| field(node, name).is_some_and(|field| field.is_required()));
        let known = match &first.kind {
            Kind::Text if is_everywhere => Some(("&str".to_owned(), "")),
            Kind::Text => Some(("Option<&str>".to_owned(), "None")),
            Kind::Bool => Some(("bool".to_owned(), "false")),
            Kind::Unsigned => Some(("Option<u64>".to_owned(), "None")),
            Kind::List { item, .. } => Some((format!("&[{}]", self.kind("view", item)), "&[]")),
            Kind::Signed
            | Kind::Unsigned32
            | Kind::True
            | Kind::Float
            | Kind::Number
            | Kind::Id(_)
            | Kind::Any
            | Kind::Object
            | Kind::Map { .. }
            | Kind::Named(_) => None,
        };
        let (kind, none) = known.unwrap_or_else(|| {
            let kind = self.kind("view", &first.kind);
            (format!("Option<&{kind}>"), "None")
        });
        self.line("    #[must_use]");
        self.line(&format!("    pub fn {name}(&self) -> {kind} {{"));
        self.arms(nodes, name, none, |field| read(field, is_everywhere));
        self.line("    }");
    }

    /// A function that gives the list `name` of any node, to change it.
    fn changer(&mut self, nodes: &[Variant], name: &str) {
        let Some(first) = nodes.iter().find_map(|node| field(node, name)) else {
            return;
        };
        let kind = self.kind("view", &first.kind);
        self.line(&format!(
            "    pub fn {name}_mut(&mut self) -> Option<&mut {kind}> {{"
        ));
        self.arms(nodes, name, "None", |field| {
            let name = ident(field);
            if field.is_required() {
                format!("Some(&mut node.{name})")
            } else {
                format!("node.{name}.as_mut()")
            }
        });
        self.line("    }");
    }

    /// One arm for each node with the field `name`, and one for all others.
    fn arms(&mut self, nodes: &[Variant], name: &str, none: &str, read: impl Fn(&Field) -> String) {
        self.line("        match self {");
        let mut others = Vec::new();
        for node in nodes {
            let word = title(&plain(&node.wire));
            match field(node, name) {
                Some(field) => {
                    self.line(&format!(
                        "            Self::{word}(node) => {},",
                        read(field)
                    ));
                }
                None => others.push(word),
            }
        }
        self.others(&others, none);
        self.line("        }");
    }

    /// The arm of the nodes that have nothing to do.
    fn others(&mut self, words: &[String], none: &str) {
        if words.is_empty() {
            return;
        }
        let words: Vec<String> = words
            .iter()
            .map(|word| format!("Self::{word}(_)"))
            .collect();
        let line = format!("            {} => {none},", words.join(" | "));
        if line.len() <= WIDTH {
            self.line(&line);
        } else {
            let words = words.join("\n            | ");
            self.line(&format!("            {words} => {none},"));
        }
    }

    /// The names of the fields that an operation gives.
    fn given(&mut self, operation: &Variant) {
        let word = title(&plain(&operation.wire));
        self.line(&format!("\nimpl LiveOp{word} {{"));
        self.line("    /// The names of the given fields.");
        self.line("    pub fn given(&self) -> impl Iterator<Item = &'static str> + use<> {");
        self.line("        let fields = [");
        for field in operation.fields.iter().filter(|field| !field.is_required()) {
            let name = ident(field);
            let test = if field.is_nullable {
                format!("!self.{name}.is_absent()")
            } else {
                format!("self.{name}.is_some()")
            };
            self.line(&format!("            ({:?}, {test}),", field.name));
        }
        self.line("        ];");
        self.line("        let given = fields.into_iter().filter(|(_, is_given)| *is_given);");
        self.line("        given.map(|(name, _)| name)\n    }\n}");
    }

    /// One function for each type of node takes the fields of a `set`.
    fn setters(&mut self, nodes: &[Variant], set: &Variant, targets: &Targets) {
        let mut takers = Vec::new();
        for node in nodes {
            let keys = targets.get(&node.wire).map_or(&[][..], Vec::as_slice);
            let lines = keys
                .iter()
                .filter_map(|key| setter(field(node, key)?, field(set, key)?));
            takers.push((title(&plain(&node.wire)), lines.collect::<Vec<_>>()));
        }
        self.line("\nimpl Component {");
        self.line("    /// Give the node the fields of `op` that its type takes.");
        self.line("    pub fn set(&mut self, op: &LiveOpSet) {");
        self.line("        match self {");
        let is_idle = |lines: &[String]| lines.is_empty();
        for (word, _) in takers.iter().filter(|(_, lines)| !is_idle(lines)) {
            self.line(&format!("            Self::{word}(node) => node.set(op),"));
        }
        let idle = takers.iter().filter(|(_, lines)| is_idle(lines));
        let idle: Vec<String> = idle.map(|(word, _)| word.clone()).collect();
        self.others(&idle, "{}");
        // An arm with an empty block has no comma.
        if !idle.is_empty() {
            self.out.truncate(self.out.len().saturating_sub(2));
            self.out.push('\n');
        }
        self.line("        }\n    }\n}");
        for (word, lines) in takers.iter().filter(|(_, lines)| !is_idle(lines)) {
            self.line(&format!("\nimpl Component{word} {{"));
            self.line("    fn set(&mut self, op: &LiveOpSet) {");
            for line in lines {
                self.line(&format!("        {line}"));
            }
            self.line("    }\n}");
        }
    }
}

/// The code that reads `field` from a node.
fn read(field: &Field, is_everywhere: bool) -> String {
    let name = ident(field);
    match (&field.kind, field.is_required()) {
        (Kind::Text, true) if is_everywhere => format!("&node.{name}"),
        (Kind::Bool | Kind::Unsigned, true) if field.kind == Kind::Bool => format!("node.{name}"),
        (Kind::Bool, false) => format!("node.{name} == Some(true)"),
        (Kind::Unsigned, true) => format!("Some(node.{name})"),
        (Kind::Unsigned, false) => format!("node.{name}"),
        (Kind::List { .. }, true) => format!("&node.{name}"),
        (Kind::List { .. }, false) => format!("node.{name}.as_deref().unwrap_or_default()"),
        (Kind::Text, false) => format!("node.{name}.as_deref()"),
        _ if field.is_nullable => format!("node.{name}.value()"),
        (_, true) => format!("Some(&node.{name})"),
        (_, false) => format!("node.{name}.as_ref()"),
    }
}

/// The code that gives a field of a node the one of an operation. `None` when no value fits both.
fn setter(own: &Field, given: &Field) -> Option<String> {
    let name = ident(own);
    let from = ident(given);
    if own.kind == Kind::Any && given.kind != Kind::Any {
        return Some(format!(
            "crate::open::put_json(&mut self.{name}, op.{from}.as_ref());"
        ));
    }
    if own.kind != given.kind {
        return None;
    }
    Some(match (own.is_required(), own.is_nullable) {
        (_, true) => format!("crate::open::put_nullable(&mut self.{name}, &op.{from});"),
        (true, false) => format!("crate::open::put(&mut self.{name}, op.{from}.as_ref());"),
        (false, false) => format!("crate::open::put_some(&mut self.{name}, op.{from}.as_ref());"),
    })
}
