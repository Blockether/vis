//! What Vis asks a node of a view, whatever its type is.

use super::{
    Component, ComponentButtonAction, ComponentThread, ComponentWord, DraftEntry, InputValue,
    SceneObject, SceneObjectChange, TableGroup, Thread, ThreadChange,
};
use crate::{
    nullable::Nullable,
    open::{Any, put, put_some},
};
use serde::Deserialize as _;
use std::borrow::Cow;

/// The saved drafts of the people in `nodes`, in reading order.
pub(super) fn collect_drafts(nodes: &[Component], found: &mut Vec<DraftEntry>) {
    for node in nodes {
        let threads = node.all_threads();
        found.extend(threads.iter().filter_map(|thread| thread.entry(node.id())));
        collect_drafts(node.children(), found);
    }
}

impl Thread {
    /// The saved draft. The messages of the thread are what it answers.
    fn entry(&self, node_id: &str) -> Option<DraftEntry> {
        let draft = self.draft.clone()?;
        let messages: Vec<_> = self.messages.iter().map(|row| row.body.as_str()).collect();
        Some(DraftEntry {
            anchor: self.anchor.clone(),
            item_id: self.item_id.clone(),
            quote: (!messages.is_empty()).then(|| messages.join("\n\n")),
            ..DraftEntry::new(node_id.to_owned(), self.id.clone(), draft)
        })
    }
}

/// A thread node is its own thread.
impl From<&ComponentThread> for Thread {
    fn from(node: &ComponentThread) -> Self {
        Self {
            anchor: node.anchor.clone(),
            draft: node.draft.clone(),
            is_resolved: node.is_resolved,
            ..Self::new(node.id.clone(), node.messages.clone())
        }
    }
}

/// The whole thread, as a client gets it.
impl From<Thread> for ThreadChange {
    fn from(thread: Thread) -> Self {
        Self {
            id: thread.id,
            anchor: thread.anchor,
            item_id: thread.item_id,
            messages: Some(thread.messages),
            draft: thread.draft,
            is_resolved: thread.is_resolved,
        }
    }
}

impl TableGroup {
    /// Take the fields that `change` has. The others stay.
    pub fn merge(&mut self, change: &Self) {
        put_some(&mut self.label, change.label.as_ref());
        put_some(&mut self.tone, change.tone.as_ref());
        put_some(&mut self.order, change.order.as_ref());
        put_some(&mut self.is_open, change.is_open.as_ref());
    }
}

impl SceneObject {
    /// Take the fields that `change` has. The others stay.
    pub fn merge(&mut self, change: &SceneObjectChange) {
        put(&mut self.mesh, change.mesh.as_ref());
        put(&mut self.x, change.x.as_ref());
        put(&mut self.y, change.y.as_ref());
        put(&mut self.z, change.z.as_ref());
        put(&mut self.rx, change.rx.as_ref());
        put(&mut self.ry, change.ry.as_ref());
        put(&mut self.rz, change.rz.as_ref());
        put(&mut self.scale, change.scale.as_ref());
        put(&mut self.color, change.color.as_ref());
        put(&mut self.is_emissive, change.is_emissive.as_ref());
    }
}

impl SceneObjectChange {
    /// The new object. `None` when a field is absent.
    #[must_use]
    pub fn whole(&self) -> Option<SceneObject> {
        Some(SceneObject {
            id: self.id.clone(),
            mesh: self.mesh.clone()?,
            x: self.x?,
            y: self.y?,
            z: self.z?,
            rx: self.rx?,
            ry: self.ry?,
            rz: self.rz?,
            scale: self.scale?,
            color: self.color.clone()?,
            is_emissive: self.is_emissive?,
        })
    }
}

impl ComponentWord {
    /// An input that has a name, a label and a value.
    #[must_use]
    pub const fn is_input(self) -> bool {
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
    #[must_use]
    pub const fn is_field(self) -> bool {
        self.is_input() || matches!(self, Self::Toggle)
    }

    /// An input whose value only its owner reads.
    #[must_use]
    pub const fn is_secret(self) -> bool {
        matches!(self, Self::Password | Self::Otp)
    }

    /// A node that people and its owner comment on.
    #[must_use]
    pub const fn has_threads(self) -> bool {
        matches!(self, Self::Canvas | Self::Diff | Self::Thread)
    }

    /// A submit button sends the fields of the nearest one around it.
    #[must_use]
    pub const fn is_group(self) -> bool {
        matches!(
            self,
            Self::Flex | Self::Grid | Self::Section | Self::Collapsible | Self::Dialog
        )
    }
}

impl InputValue {
    #[must_use]
    pub fn as_text(&self) -> Option<&str> {
        if let Self::Text(text) = self {
            Some(text)
        } else {
            None
        }
    }

    #[must_use]
    pub fn as_list(&self) -> Option<&[String]> {
        if let Self::List(values) = self {
            Some(values)
        } else {
            None
        }
    }
}

/// The default of a field. The contract leaves it open, but only a value of an input can be one.
trait FieldDefault {
    fn is_set(&self) -> bool;
    fn read(&self) -> Nullable<InputValue>;
}

impl FieldDefault for Nullable<Any> {
    fn is_set(&self) -> bool {
        self.value().is_some()
    }

    fn read(&self) -> Nullable<InputValue> {
        match self {
            Self::Absent => Nullable::Absent,
            Self::Null => Nullable::Null,
            Self::Value(value) => {
                let value = InputValue::deserialize(value).ok();
                value.map_or(Nullable::Absent, Nullable::Value)
            }
        }
    }
}

impl FieldDefault for Option<String> {
    fn is_set(&self) -> bool {
        self.is_some()
    }

    fn read(&self) -> Nullable<InputValue> {
        let text = self.clone().map(InputValue::Text);
        text.map_or(Nullable::Absent, Nullable::Value)
    }
}

/// Use the struct of a field, whatever its type is.
macro_rules! of_field {
    ($node:expr, $field:ident => $value:expr, else $other:expr) => {
        match $node {
            Component::Toggle($field) => $value,
            Component::Checkbox($field) => $value,
            Component::Datetime($field) => $value,
            Component::Multiline($field) => $value,
            Component::Otp($field) => $value,
            Component::Password($field) => $value,
            Component::Plaintext($field) => $value,
            Component::Range($field) => $value,
            Component::Select($field) => $value,
            Component::Status(_)
            | Component::Progress(_)
            | Component::Steps(_)
            | Component::Timeline(_)
            | Component::Badge(_)
            | Component::List(_)
            | Component::Chart(_)
            | Component::Log(_)
            | Component::Table(_)
            | Component::Link(_)
            | Component::Card(_)
            | Component::Flex(_)
            | Component::Grid(_)
            | Component::Section(_)
            | Component::Collapsible(_)
            | Component::Dialog(_)
            | Component::Menu(_)
            | Component::Paragraph(_)
            | Component::Heading(_)
            | Component::Code(_)
            | Component::Tally(_)
            | Component::Compare(_)
            | Component::Spinner(_)
            | Component::Button(_)
            | Component::Divider(_)
            | Component::Diff(_)
            | Component::Image(_)
            | Component::Media(_)
            | Component::Scene(_)
            | Component::Canvas(_)
            | Component::Thread(_)
            | Component::Each(_)
            | Component::Tabs(_)
            | Component::Avatar(_)
            | Component::Skeleton(_) => $other,
        }
    };
}

impl Component {
    /// The threads of the node: those of a diff or a canvas, or the thread node itself.
    #[must_use]
    pub fn all_threads(&self) -> Cow<'_, [Thread]> {
        if let Self::Thread(node) = self {
            Cow::Owned(vec![node.as_ref().into()])
        } else {
            Cow::Borrowed(self.threads())
        }
    }

    /// The key of a field in the validators of its owner.
    #[must_use]
    pub fn field_name(&self) -> &str {
        self.name().unwrap_or_else(|| self.id())
    }

    /// True for a field whose value only its owner reads.
    #[must_use]
    pub fn is_private(&self) -> bool {
        self.word().is_secret() || self.is_secret()
    }

    #[must_use]
    pub fn is_submit_button(&self) -> bool {
        matches!(self, Self::Button(button) if button.action == ComponentButtonAction::Submit)
    }

    /// True when a press reaches the owner.
    #[must_use]
    pub fn sends_press(&self) -> bool {
        if let Self::Button(button) = self {
            return button.is_local != Some(true);
        }
        matches!(self, Self::Card(_) | Self::Menu(_))
    }

    /// The own value of a field, else its default.
    #[must_use]
    pub fn shown_value(&self) -> Nullable<InputValue> {
        let own = of_field!(self, field => &field.value, else return Nullable::Absent);
        if own.is_absent() {
            self.default_value()
        } else {
            own.clone()
        }
    }

    /// The default of a field.
    #[must_use]
    pub fn default_value(&self) -> Nullable<InputValue> {
        of_field!(self, field => field.default.read(), else Nullable::Absent)
    }

    /// True when a field has a value or a default, whatever that is.
    #[must_use]
    pub fn is_filled(&self) -> bool {
        of_field!(
            self,
            field => field.value.value().is_some() || field.default.is_set(),
            else false
        )
    }

    /// Give a field another value. Without one, the field shows its default again.
    pub fn set_value(&mut self, value: Option<InputValue>) {
        let value = value.map_or(Nullable::Absent, Nullable::Value);
        of_field!(self, field => field.value = value, else {});
    }

    /// Drop what a client must not see: which field is secret, and its value.
    pub fn mask(&mut self) {
        let is_private = self.is_private();
        of_field!(self, field => {
            field.is_secret = None;
            if is_private {
                field.default = Default::default();
                field.value = Nullable::Absent;
            }
        }, else {});
        for child in self.children_mut().into_iter().flatten() {
            child.mask();
        }
    }
}
