use serde_json::Value;
use std::collections::{BTreeMap, BTreeSet};

pub const HISTORY_LIMIT: usize = 20;

#[derive(Clone, Debug, Default, PartialEq)]
pub struct Draft {
    /// Visible input, including any compact paste labels.
    pub text: String,
    pub cursor: Option<usize>,
    pub pastes: BTreeMap<String, String>,
    pub paste_counter: u64,
    pub attachments: Vec<Value>,
    pub image_counter: u64,
    pub queue_edit_position: Option<usize>,
}

impl Draft {
    pub fn is_dirty(&self) -> bool {
        !self.text.trim().is_empty() || !self.attachments.is_empty()
    }

    pub fn append(&mut self, other: Self) {
        self.append_with_separator(other, "\n");
    }

    pub fn append_queued(&mut self, mut other: Self) {
        if self.text.trim().is_empty() {
            self.text.clear();
        }
        if other.text.trim().is_empty() {
            other.text.clear();
        }
        self.append_with_separator(other, "\n\n");
        self.cursor = Some(self.text.len());
    }

    fn append_with_separator(&mut self, other: Self, separator: &str) {
        if !other.text.is_empty() {
            if !self.text.is_empty() {
                self.text.push_str(separator);
            }
            self.text.push_str(&other.text);
            self.cursor = None;
        }
        self.pastes.extend(other.pastes);
        self.paste_counter = self.paste_counter.max(other.paste_counter);
        self.image_counter = self.image_counter.max(other.image_counter);
        if self.queue_edit_position.is_none() {
            self.queue_edit_position = other.queue_edit_position;
        }
        for attachment in other.attachments {
            let id = attachment["id"]
                .as_str()
                .or_else(|| attachment["path"].as_str());
            if !self.attachments.iter().any(|old| {
                old == &attachment
                    || id.is_some_and(|id| {
                        old["id"].as_str().or_else(|| old["path"].as_str()) == Some(id)
                    })
            }) {
                self.attachments.push(attachment);
            }
        }
    }
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct History {
    entries: Vec<String>,
    index: Option<usize>,
    saved: Option<Draft>,
    pub saveable: BTreeSet<String>,
}

impl History {
    pub fn entries(&self) -> &[String] {
        &self.entries
    }
    pub fn index(&self) -> Option<usize> {
        self.index
    }

    fn accepts(&self, text: &str) -> bool {
        let token = text.split_whitespace().next().unwrap_or_default();
        !token
            .strip_prefix('/')
            .is_some_and(|root| !root.is_empty() && !root.contains('/'))
            || self.saveable.contains(token)
    }

    pub fn clear(&mut self) {
        self.entries.clear();
        self.finish_recall();
    }

    pub fn finish_recall(&mut self) {
        self.index = None;
        self.saved = None;
    }

    pub fn remember(&mut self, text: &str) {
        self.finish_recall();
        if self.accepts(text) && self.entries.last().is_none_or(|last| last != text) {
            if self.entries.len() == HISTORY_LIMIT {
                self.entries.remove(0);
            }
            self.entries.push(text.into());
        }
    }

    pub fn hydrate<'a>(&mut self, texts: impl IntoIterator<Item = &'a str>) {
        self.entries.clear();
        self.finish_recall();
        self.prepend(texts);
    }

    pub fn prepend<'a>(&mut self, texts: impl IntoIterator<Item = &'a str>) {
        let space = HISTORY_LIMIT.saturating_sub(self.entries.len());
        if space == 0 {
            return;
        }
        let mut older: Vec<_> = texts
            .into_iter()
            .filter(|text| self.accepts(text))
            .map(str::to_owned)
            .collect();
        let trim = older.len().saturating_sub(space);
        older.drain(..trim);
        let added = older.len();
        self.entries.splice(..0, older);
        self.index = self.index.map(|index| index + added);
    }

    pub fn previous(&mut self, draft: &mut Draft) {
        if self.entries.is_empty() {
            return;
        }
        let next = match self.index {
            Some(0) => return,
            Some(index) => index - 1,
            None => {
                self.saved = Some(draft.clone());
                self.entries.len() - 1
            }
        };
        self.index = Some(next);
        draft.text.clone_from(&self.entries[next]);
        draft.cursor = None;
    }

    pub fn next(&mut self, draft: &mut Draft) {
        let Some(index) = self.index else {
            return;
        };
        if let Some(text) = self.entries.get(index + 1) {
            self.index = Some(index + 1);
            draft.text.clone_from(text);
            draft.cursor = None;
        } else {
            self.index = None;
            if let Some(saved) = self.saved.take() {
                // Recall changes the words, not attachments added while browsing.
                draft.text = saved.text;
                draft.cursor = saved.cursor;
            }
        }
    }
}
