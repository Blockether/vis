//! The keys of a view node that Vis reads. The node itself stays JSON, so a client gets each key
//! as its owner sent it.

use serde_json::{Map, Value};

/// The node types that Vis handles in their own way.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(super) enum Kind {
    Button,
    Canvas,
    Card,
    Checkbox,
    Collapsible,
    Datetime,
    Dialog,
    Diff,
    Each,
    Flex,
    Grid,
    Log,
    Menu,
    Multiline,
    Otp,
    Password,
    Plaintext,
    Progress,
    Range,
    Section,
    Select,
    Table,
    Tabs,
    Thread,
    Toggle,
    Other,
}

impl Kind {
    fn read(word: &str) -> Self {
        match word {
            "button" => Self::Button,
            "canvas" => Self::Canvas,
            "card" => Self::Card,
            "checkbox" => Self::Checkbox,
            "collapsible" => Self::Collapsible,
            "datetime" => Self::Datetime,
            "dialog" => Self::Dialog,
            "diff" => Self::Diff,
            "each" => Self::Each,
            "flex" => Self::Flex,
            "grid" => Self::Grid,
            "log" => Self::Log,
            "menu" => Self::Menu,
            "multiline" => Self::Multiline,
            "otp" => Self::Otp,
            "password" => Self::Password,
            "plaintext" => Self::Plaintext,
            "progress" => Self::Progress,
            "range" => Self::Range,
            "section" => Self::Section,
            "select" => Self::Select,
            "table" => Self::Table,
            "tabs" => Self::Tabs,
            "thread" => Self::Thread,
            "toggle" => Self::Toggle,
            _ => Self::Other,
        }
    }

    /// An input that has a name, a label and a value.
    pub(super) const fn is_input(self) -> bool {
        matches!(
            self,
            Self::Checkbox
                | Self::Datetime
                | Self::Multiline
                | Self::Otp
                | Self::Password
                | Self::Plaintext
                | Self::Range
                | Self::Select
        )
    }

    /// A node whose value a person gives.
    pub(super) const fn is_field(self) -> bool {
        self.is_input() || matches!(self, Self::Toggle)
    }

    pub(super) const fn is_secret(self) -> bool {
        matches!(self, Self::Password | Self::Otp)
    }

    /// A node that people and its owner comment on.
    pub(super) const fn has_threads(self) -> bool {
        matches!(self, Self::Canvas | Self::Diff | Self::Thread)
    }

    /// A submit button sends the fields of the nearest one around it.
    const fn is_group(self) -> bool {
        matches!(
            self,
            Self::Flex | Self::Grid | Self::Section | Self::Collapsible | Self::Dialog
        )
    }
}

/// One node of a view.
#[derive(Clone, Copy, Debug)]
pub(super) struct Node<'a>(&'a Value);

impl<'a> Node<'a> {
    pub(super) const fn new(node: &'a Value) -> Self {
        Self(node)
    }

    pub(super) const fn json(self) -> &'a Value {
        self.0
    }

    fn text(self, key: &str) -> Option<&'a str> {
        self.0.get(key)?.as_str()
    }

    fn is(self, key: &str) -> bool {
        self.0.get(key).and_then(Value::as_bool) == Some(true)
    }

    fn rows(self, key: &str) -> &'a [Value] {
        rows(self.0.get(key))
    }

    pub(super) fn id(self) -> Option<&'a str> {
        self.text("id")
    }

    /// The key of a field in the validators of its owner.
    pub(super) fn name(self) -> Option<&'a str> {
        self.text("name").or_else(|| self.id())
    }

    pub(super) fn type_name(self) -> &'a str {
        self.text("type").unwrap_or_default()
    }

    pub(super) fn kind(self) -> Kind {
        Kind::read(self.type_name())
    }

    pub(super) fn children(self) -> &'a [Value] {
        self.rows("children")
    }

    pub(super) fn value(self) -> Option<&'a Value> {
        self.0.get("value")
    }

    pub(super) fn default(self) -> Option<&'a Value> {
        self.0.get("default")
    }

    pub(super) fn is_secret(self) -> bool {
        self.kind().is_secret() || self.is("is_secret")
    }

    pub(super) fn is_required(self) -> bool {
        self.is("is_required")
    }

    pub(super) fn is_disabled(self) -> bool {
        self.is("is_disabled")
    }

    pub(super) fn is_selectable(self) -> bool {
        self.is("is_selectable")
    }

    pub(super) fn is_reorderable(self) -> bool {
        self.is("is_reorderable")
    }

    pub(super) fn is_submit_button(self) -> bool {
        self.kind() == Kind::Button && self.text("action") == Some("submit")
    }

    /// True when a press reaches the owner.
    pub(super) fn sends_press(self) -> bool {
        matches!(self.kind(), Kind::Button | Kind::Card | Kind::Menu) && !self.is("is_local")
    }

    pub(super) fn clicks(self) -> Option<u64> {
        self.0.get("clicks")?.as_u64()
    }

    pub(super) fn label(self) -> Option<&'a str> {
        self.text("label")
    }

    pub(super) fn title(self) -> Option<&'a str> {
        self.text("title")
    }

    /// The version that a diff shows.
    pub(super) fn revision(self) -> Option<&'a str> {
        self.text("new_revision")
    }

    pub(super) fn when(self) -> Option<&'a Value> {
        self.0.get("when")
    }

    /// The fields that an expression gives.
    pub(super) fn bind(self) -> Option<&'a Map<String, Value>> {
        self.0.get("bind")?.as_object()
    }

    pub(super) fn on(self) -> Option<&'a Value> {
        self.0.get("on")
    }

    /// The place in the view state that `tabs` store into.
    pub(super) fn slot(self) -> Option<&'a str> {
        self.text("state")
    }

    /// The expression that gives the items of an `each`.
    pub(super) fn items(self) -> Option<&'a Value> {
        self.0.get("items")
    }

    /// The path of the key of each item.
    pub(super) fn item_key(self) -> Option<&'a str> {
        self.text("key")
    }

    /// The items that an `each` has in its declaration.
    pub(super) fn literal_items(self) -> Option<&'a [Value]> {
        self.items()?.get("$lit")?.as_array().map(Vec::as_slice)
    }

    pub(super) fn sort(self) -> Option<Sort<'a>> {
        let sort = self.0.get("sort").filter(|sort| !sort.is_null());
        sort.map(Sort)
    }

    /// The rows of a table, or `None` for a node without a row list.
    pub(super) fn table_rows(self) -> Option<&'a [Value]> {
        self.0.get("rows")?.as_array().map(Vec::as_slice)
    }

    /// The lines of a log and their tones.
    pub(super) fn log(self) -> (&'a [Value], &'a [Value]) {
        (self.rows("lines"), self.rows("line_tones"))
    }

    pub(super) fn cards(self) -> &'a [Value] {
        self.rows("cards")
    }

    /// Where each arrow to a card starts.
    pub(super) fn edge_sources(self) -> impl Iterator<Item = Option<&'a str>> {
        self.rows("edges")
            .iter()
            .map(|edge| Self(edge).text("from"))
    }

    /// The ids of the selected cards.
    pub(super) fn selected(self) -> &'a [Value] {
        self.rows("selected_ids")
    }

    pub(super) fn threads(self) -> &'a [Value] {
        self.rows("threads")
    }
}

/// The `sort` of an `each`.
#[derive(Clone, Copy)]
pub(super) struct Sort<'a>(&'a Value);

impl<'a> Sort<'a> {
    /// The place in the view state that holds the chosen key.
    pub(super) fn slot(self) -> Option<&'a str> {
        Node(self.0).slot()
    }

    /// The name of each key and its path in an item.
    pub(super) fn paths(self) -> impl Iterator<Item = (&'a String, &'a str)> {
        let keys = self.0.get("keys").and_then(Value::as_object);
        let path = |key: &'a Value| Node(key).text("path").unwrap_or_default();
        keys.into_iter()
            .flatten()
            .map(move |(name, key)| (name, path(key)))
    }
}

fn rows(list: Option<&Value>) -> &[Value] {
    list.and_then(Value::as_array).map_or(&[], Vec::as_slice)
}

pub(super) fn children_mut(node: &mut Value) -> Option<&mut Vec<Value>> {
    node.get_mut("children")?.as_array_mut()
}

/// The node `id` in the trees `nodes`.
pub(super) fn find<'a>(nodes: &'a [Value], id: &str) -> Option<Node<'a>> {
    nodes.iter().map(Node::new).find_map(|node| {
        if node.id() == Some(id) {
            Some(node)
        } else {
            find(node.children(), id)
        }
    })
}

/// The list that holds the node `id`, and its place there.
pub(super) fn locate<'a>(
    nodes: &'a mut Vec<Value>,
    id: &str,
) -> Option<(&'a mut Vec<Value>, usize)> {
    if let Some(at) = nodes
        .iter()
        .position(|node| Node::new(node).id() == Some(id))
    {
        return Some((nodes, at));
    }
    nodes
        .iter_mut()
        .filter_map(children_mut)
        .find_map(|children| locate(children, id))
}

/// Each node of the trees `nodes` in reading order.
pub(super) fn flatten(nodes: &[Value]) -> Vec<Node<'_>> {
    fn walk<'a>(nodes: &'a [Value], found: &mut Vec<Node<'a>>) {
        for node in nodes.iter().map(Node::new) {
            found.push(node);
            walk(node.children(), found);
        }
    }
    let mut found = Vec::new();
    walk(nodes, &mut found);
    found
}

/// The nodes that the submit button `id` sends: those of the group around it.
pub(super) fn submit_scope<'a>(nodes: &'a [Value], id: &str) -> Option<&'a [Value]> {
    fn walk<'a>(nodes: &'a [Value], group: &'a [Value], id: &str) -> Option<&'a [Value]> {
        nodes.iter().map(Node::new).find_map(|node| {
            if node.id() == Some(id) {
                return Some(group);
            }
            let children = node.children();
            let group = if node.kind().is_group() {
                children
            } else {
                group
            };
            walk(children, group, id)
        })
    }
    walk(nodes, nodes, id)
}
