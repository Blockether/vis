//! Prompt editing, staging and queue controls. I/O belongs to the effect runner.

#[path = "composer/attachments.rs"]
pub mod attachments;
#[path = "composer/clipboard.rs"]
pub mod clipboard;
#[path = "composer/editor.rs"]
pub mod editor;
#[path = "composer/keymap.rs"]
pub mod keymap;
#[path = "composer/paint.rs"]
mod paint;
#[path = "composer/paste.rs"]
pub mod paste;
#[path = "composer/queue.rs"]
pub mod queue;
#[path = "composer/suggest.rs"]
pub mod suggest;

pub use paint::{
    AttachmentAction, AttachmentHit, attachment_height, attachment_label, cursor_position, height,
    render, render_attachments, render_suggestions,
};

use std::collections::{BTreeMap, BTreeSet};

use crossterm::event::{KeyCode, KeyEvent, KeyEventKind, KeyModifiers};
use serde_json::Value;

use attachments::Attachment;
use editor::{Edit, Editor};
use keymap::{Action, Group, Keymap};

#[derive(Clone, Debug, Default)]
pub struct ComposerState {
    pub editor: Editor,
    pub attachments: Vec<Attachment>,
    pub pastes: BTreeMap<u64, String>,
    pub paste_counter: u64,
    pub image_counter: u64,
    pub attachment_focus: Option<usize>,
    pub attachment_index: usize,
    pub turn_running: bool,
    pub prediction: Option<String>,
    prefix: Option<Option<Group>>,
    pub selected_suggestion: usize,
    pub commands: Vec<Value>,
    files: Option<(String, Vec<Value>)>,
    pub keymap: Option<Keymap>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Submission {
    pub visible: String,
    pub text: String,
    pub attachments: Vec<Attachment>,
    pub pastes: BTreeMap<u64, String>,
    pub paste_counter: u64,
    pub image_counter: u64,
}

#[derive(Clone, Debug)]
pub enum ComposerMsg {
    Key(KeyEvent),
    BracketedPaste(String),
    PasteText(String),
    Restore(Submission),
    RestoreQueued(Vec<Submission>),
    ReplaceText(String),
    AcceptAttachments(Vec<Attachment>),
    RemoveAttachment(String),
    FocusAttachments,
    AcceptSuggestion(usize),
    MoveSuggestion(isize),
    FileResults { query: String, rows: Vec<Value> },
    Reset,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ComposerEffect {
    Submit(Submission),
    Action(Action),
    Cancel,
    Quit,
    Clear,
    HistoryPrevious,
    HistoryNext,
    QueueRow(usize),
    AgentRow(usize),
    ResolvePaste(String),
    QueryFiles { query: String, limit: usize },
    InspectAttachment(String),
}

impl ComposerState {
    pub fn hint(&self) -> Option<&str> {
        self.prediction.as_deref().filter(|_| {
            !self.turn_running
                && self.editor.is_empty()
                && self.attachments.is_empty()
                && self.prefix.is_none()
        })
    }

    pub fn keymap(&self) -> &Keymap {
        self.keymap.as_ref().unwrap_or(&keymap::BUILTIN)
    }

    pub fn prefix_group(&self) -> Option<Option<&Group>> {
        self.prefix.as_ref().map(Option::as_ref)
    }

    pub fn suggestions(&self) -> Vec<suggest::Suggestion> {
        if let Some((query, _)) = self.mention() {
            return self
                .files
                .as_ref()
                .filter(|(result, _)| result == query)
                .map_or_else(Vec::new, |(_, rows)| {
                    suggest::files(rows, self.selected_suggestion)
                });
        }
        suggest::slash(
            self.editor.text(),
            &self.commands,
            self.selected_suggestion,
            usize::MAX,
        )
    }

    fn suggestion_active(&self) -> bool {
        self.mention().is_some()
            || self
                .editor
                .text()
                .trim_start()
                .strip_prefix('/')
                .is_some_and(|tail| !tail.starts_with('/') && !tail.contains(char::is_whitespace))
    }

    fn mention(&self) -> Option<(&str, std::ops::Range<usize>)> {
        suggest::mention_at(&self.editor.text()[..self.editor.caret()])
    }

    fn apply_suggestion(&mut self, idx: usize) {
        let rows = self.suggestions();
        let Some(row) = rows.get(idx) else {
            return;
        };
        if let Some(path) = &row.path {
            if let Some((_, range)) = self.mention() {
                self.editor
                    .replace(range, &format!("{} ", suggest::file_mention(path)));
            }
        } else {
            self.editor = Editor::from_text(format!("/{} ", row.name));
        }
        self.selected_suggestion = 0;
    }

    fn reset(&mut self) {
        self.editor = Editor::default();
        self.attachments.clear();
        self.pastes.clear();
        self.paste_counter = 0;
        self.image_counter = 0;
        self.attachment_focus = None;
        self.attachment_index = 0;
        self.prefix = None;
        self.selected_suggestion = 0;
        self.files = None;
    }

    fn submit(&self) -> Submission {
        let visible = self.editor.text().to_owned();
        let text = paste::expand(&visible, &self.pastes);
        Submission {
            visible,
            text,
            attachments: self.attachments.clone(),
            pastes: self.pastes.clone(),
            paste_counter: self.paste_counter,
            image_counter: self.image_counter,
        }
    }

    fn add_attachments(&mut self, items: Vec<Attachment>) {
        let reserved = paste::tokens(self.editor.text())
            .filter_map(|t| paste::image_number(t.text))
            .max()
            .unwrap_or(0);
        self.image_counter = self.image_counter.max(reserved);
        let mut labels = Vec::new();
        for mut item in items {
            if self.attachments.iter().any(|a| a.id == item.id) {
                continue;
            }
            if item.media_type.starts_with("image/") && item.image_number.is_none() {
                let Some(number) = self.image_counter.checked_add(1) else {
                    continue;
                };
                self.image_counter = number;
                item.image_number = Some(number);
                labels.push(paste::image_reference(number));
            }
            self.attachments.push(item);
        }
        if !labels.is_empty() {
            self.insert(&labels.join(" "));
        }
    }

    /// Typing keeps a pill whole: the caret parks on a bound and half a marker is removed.
    fn insert(&mut self, text: &str) {
        let caret = self.editor.caret();
        let at = snap(self.editor.text(), caret, true);
        if at != caret {
            let extend = self.editor.selection().is_some();
            self.editor.set_caret(at, extend);
        }
        if let Some(range) = self.editor.selection() {
            let whole = widen(self.editor.text(), range.clone());
            if whole != range {
                self.editor.replace(whole, "");
            }
        }
        self.editor.insert(text);
    }

    fn remove_attachment(&mut self, id: &str) {
        let num = self
            .attachments
            .iter()
            .find(|a| a.id == id)
            .and_then(|a| a.image_number);
        self.attachments.retain(|a| a.id != id);
        if let Some(n) = num {
            self.editor.remove_token(&paste::image_reference(n));
        }
        self.normalize_rail();
    }

    /// Rebase colliding owned image references; an authored literal is not an attachment.
    fn restore_queued(&mut self, entries: Vec<Submission>) {
        let mut reserved: BTreeSet<_> = paste::tokens(self.editor.text())
            .filter_map(|t| paste::image_number(t.text))
            .collect();
        for entry in &entries {
            for token in paste::tokens(&entry.visible) {
                if let Some(n) = paste::image_number(token.text)
                    && !entry.attachments.iter().any(|a| a.image_number == Some(n))
                {
                    reserved.insert(n);
                }
            }
        }
        self.image_counter = self
            .image_counter
            .max(reserved.last().copied().unwrap_or(0));
        let mut combined = self.editor.text().to_owned();
        for entry in entries {
            let mut renames = BTreeMap::new();
            for mut a in entry.attachments {
                let existing = self.attachments.iter().find(|x| x.id == a.id);
                if let Some(old) = a.image_number {
                    let n = existing.and_then(|x| x.image_number).unwrap_or_else(|| {
                        if reserved.contains(&old)
                            || self.attachments.iter().any(|x| x.image_number == Some(old))
                        {
                            self.image_counter.saturating_add(1)
                        } else {
                            old
                        }
                    });
                    self.image_counter = self.image_counter.max(n);
                    a.image_number = Some(n);
                    renames.insert(old, n);
                }
                if existing.is_none() {
                    self.attachments.push(a);
                }
            }
            let text = paste::replace(&entry.visible, |t| {
                let old = paste::image_number(t.text)?;
                renames.get(&old).map(|&n| paste::image_reference(n))
            });
            if !text.trim().is_empty() {
                if !combined.trim().is_empty() {
                    combined.push_str("\n\n");
                } else {
                    combined.clear();
                }
                combined.push_str(&text);
            }
            self.pastes.extend(entry.pastes);
            self.paste_counter = self.paste_counter.max(entry.paste_counter);
            self.image_counter = self.image_counter.max(entry.image_counter);
        }
        self.editor = Editor::from_text(combined);
    }

    fn normalize_rail(&mut self) {
        self.attachment_index = self
            .attachment_index
            .min(self.attachments.len().saturating_sub(1));
        self.attachment_focus = self.attachment_focus.and_then(|i| {
            self.attachments
                .len()
                .checked_sub(1)
                .map(|last| i.min(last))
        });
        if !self.attachments.iter().any(|a| a.image_number.is_some()) {
            self.image_counter = 0;
        }
    }

    fn drop_unreferenced_images(&mut self, before: &BTreeSet<u64>) {
        let after: BTreeSet<_> = paste::tokens(self.editor.text())
            .filter_map(|t| paste::image_number(t.text))
            .collect();
        self.attachments.retain(|a| {
            a.image_number
                .is_none_or(|n| !before.contains(&n) || after.contains(&n))
        });
        self.normalize_rail();
    }
}

pub fn update(state: &mut ComposerState, msg: ComposerMsg) -> Vec<ComposerEffect> {
    let before_mention = state.mention().map(|(q, _)| q.to_owned());
    let before_images = || {
        paste::tokens(state.editor.text())
            .filter_map(|t| paste::image_number(t.text))
            .collect()
    };
    let before_images = if state.image_counter > 0
        && !matches!(msg, ComposerMsg::Restore(_) | ComposerMsg::RestoreQueued(_))
    {
        before_images()
    } else {
        BTreeSet::new()
    };
    let mut effects = Vec::new();
    match msg {
        ComposerMsg::Key(key) if key.kind != KeyEventKind::Release => {
            key_event(state, key, &mut effects)
        }
        ComposerMsg::Key(_) => (),
        ComposerMsg::BracketedPaste(text) => effects.push(ComposerEffect::ResolvePaste(text)),
        ComposerMsg::PasteText(text) => {
            let text = text.replace("\r\n", "\n");
            if paste::use_placeholder(&text) {
                state.paste_counter = state.paste_counter.saturating_add(1);
                let id = state.paste_counter;
                state.insert(&paste::label(id, &text));
                state.pastes.insert(id, text);
            } else {
                state.insert(&text);
            }
        }
        ComposerMsg::ReplaceText(text) => {
            state.editor = Editor::from_text(text);
        }
        ComposerMsg::Restore(draft) => {
            state.reset();
            state.editor = Editor::from_text(draft.visible);
            state.attachments = draft.attachments;
            state.pastes = draft.pastes;
            state.paste_counter = draft.paste_counter;
            state.image_counter = draft.image_counter;
        }
        ComposerMsg::RestoreQueued(rows) => state.restore_queued(rows),
        ComposerMsg::Reset => state.reset(),
        ComposerMsg::AcceptAttachments(items) => state.add_attachments(items),
        ComposerMsg::RemoveAttachment(id) => state.remove_attachment(&id),
        ComposerMsg::FocusAttachments => {
            if !state.attachments.is_empty() {
                state.attachment_focus =
                    Some(state.attachment_index.min(state.attachments.len() - 1));
            }
        }
        ComposerMsg::AcceptSuggestion(index) => state.apply_suggestion(index),
        ComposerMsg::MoveSuggestion(delta) => {
            state.selected_suggestion =
                suggest::clamp(state.selected_suggestion, delta, state.suggestions().len());
        }
        ComposerMsg::FileResults { query, rows } => {
            if before_mention.as_ref() == Some(&query) {
                state.files = Some((query, rows));
            }
        }
    }
    if !before_images.is_empty() {
        state.drop_unreferenced_images(&before_images);
    }
    let after_mention = state.mention().map(|(q, _)| q.to_owned());
    if before_mention != after_mention {
        state.files = None;
        state.selected_suggestion = 0;
        if let Some(query) = after_mention {
            effects.push(ComposerEffect::QueryFiles {
                query,
                limit: suggest::FILE_LIMIT,
            });
        }
    }
    effects
}

fn key_event(state: &mut ComposerState, key: KeyEvent, effects: &mut Vec<ComposerEffect>) {
    use ComposerEffect as E;
    use KeyCode as K;
    let ctrl = key.modifiers.contains(KeyModifiers::CONTROL);
    let alt = key.modifiers.contains(KeyModifiers::ALT);
    let shift = key.modifiers.contains(KeyModifiers::SHIFT);
    let abort = key.code == K::Esc || matches!(key.code,K::Char('g'|'G') if ctrl && !alt);
    if key.code == K::Tab
        && key.modifiers.is_empty()
        && state.hint().is_some()
        && let Some(text) = state.prediction.take()
    {
        state.insert(&text);
        return;
    }
    if let Some(group) = state.prefix.take() {
        if !abort {
            prefix_key(state, group.as_ref(), key.code, effects);
        }
        return;
    }
    if ctrl && !alt && matches!(key.code, K::Char('a' | 'A')) {
        state.attachment_focus = None;
        state.editor.select_all();
        return;
    }
    if let Some(index) = state.attachment_focus {
        match key.code {
            _ if abort => state.attachment_focus = None,
            K::Left | K::Up => {
                state.attachment_index = index
                    .checked_sub(1)
                    .unwrap_or_else(|| state.attachments.len().saturating_sub(1));
                state.attachment_focus = Some(state.attachment_index);
            }
            K::Right | K::Down | K::Tab => {
                state.attachment_index = (index + 1) % state.attachments.len().max(1);
                state.attachment_focus = Some(state.attachment_index);
            }
            K::Enter => {
                if let Some(a) = state.attachments.get(index) {
                    effects.push(E::InspectAttachment(a.id.clone()));
                }
            }
            K::Backspace | K::Delete => {
                if let Some(a) = state.attachments.get(index) {
                    state.remove_attachment(&a.id.clone());
                }
            }
            _ => {}
        }
        return;
    }
    if state.editor.all_selected && matches!(key.code, K::Backspace | K::Delete) {
        state.reset();
        return;
    }
    let quit = matches!(key.code,K::Char('c'|'C') if ctrl);
    if abort || quit {
        if state.editor.is_empty() && state.attachments.is_empty() {
            effects.push(if quit { E::Quit } else { E::Cancel });
        } else if state.turn_running && !state.suggestion_active() {
            effects.push(E::Cancel);
        } else {
            state.reset();
            effects.push(E::Clear);
        }
        return;
    }
    if matches!(
        key.code,
        K::Enter | K::Tab | K::BackTab | K::Up | K::Down | K::PageUp | K::PageDown
    ) && !ctrl
        && !alt
        && (!shift || key.code == K::BackTab)
    {
        let suggestions = state.suggestions();
        if !suggestions.is_empty() {
            let selected = suggest::clamp(state.selected_suggestion, 0, suggestions.len());
            match key.code {
                K::Enter | K::Tab => {
                    state.apply_suggestion(selected);
                    if key.code == K::Enter && suggestions[selected].path.is_none() {
                        effects.push(E::Submit(state.submit()));
                    }
                }
                K::Up | K::BackTab => {
                    state.selected_suggestion = suggest::clamp(selected, -1, suggestions.len())
                }
                K::Down => {
                    state.selected_suggestion = suggest::clamp(selected, 1, suggestions.len())
                }
                K::PageUp | K::PageDown => {
                    let delta = if key.code == K::PageUp { -6 } else { 6 };
                    state.selected_suggestion = suggest::clamp(selected, delta, suggestions.len());
                }
                _ => (),
            }
            return;
        }
    }
    let verb = |name: &str| E::Action(Action::Verb(name.to_owned()));
    let motion = match key.code {
        K::Char(ch) if ctrl && !alt => match ch.to_ascii_lowercase() {
            'e' => Some(Edit::End),
            'b' => Some(Edit::Left),
            'f' => Some(Edit::Right),
            'p' => Some(Edit::PreviousLine),
            'n' => Some(Edit::NextLine),
            'w' => Some(Edit::WordDelete),
            'd' => Some(Edit::ForwardDelete),
            'u' => Some(Edit::KillStart),
            'k' => Some(Edit::KillEnd),
            't' => Some(Edit::Transpose),
            'l' => {
                effects.push(verb("recenter"));
                None
            }
            'v' => {
                effects.push(verb("scroll-down"));
                None
            }
            c if c == keymap::prefix() => {
                state.prefix = Some(None);
                None
            }
            _ => None,
        },
        K::Char(ch) if alt && !ctrl => match ch.to_ascii_lowercase() {
            'b' => Some(Edit::WordLeft),
            'f' => Some(Edit::WordRight),
            '>' => {
                effects.push(verb("recenter"));
                None
            }
            '<' => {
                effects.push(verb("scroll-to-top"));
                None
            }
            'v' => {
                effects.push(verb("scroll-up"));
                None
            }
            c if c == keymap::prefix() => {
                effects.push(verb("show-palette"));
                None
            }
            _ => None,
        },
        K::Char(ch) if !ctrl && !alt && !ch.is_control() => {
            let mut buf = [0; 4];
            state.insert(ch.encode_utf8(&mut buf));
            None
        }
        K::Enter if shift || alt => {
            state.insert("\n");
            None
        }
        K::Enter => {
            effects.push(E::Submit(state.submit()));
            None
        }
        K::Left if ctrl || alt => Some(Edit::WordLeft),
        K::Right if ctrl || alt => Some(Edit::WordRight),
        K::Left => Some(Edit::Left),
        K::Right => Some(Edit::Right),
        K::Home => Some(Edit::Start),
        K::End if ctrl => {
            effects.push(verb("recenter"));
            None
        }
        K::End => Some(Edit::End),
        K::Backspace if ctrl || alt => Some(Edit::WordDelete),
        K::Backspace => Some(Edit::Backspace),
        K::Delete if ctrl || alt => Some(Edit::ForwardWordDelete),
        K::Delete => Some(Edit::ForwardDelete),
        K::Up | K::Down if alt && shift => {
            effects.push(verb("show-sessions"));
            None
        }
        K::Up => {
            effects.push(E::HistoryPrevious);
            None
        }
        K::Down => {
            effects.push(E::HistoryNext);
            None
        }
        K::PageUp => {
            effects.push(verb("scroll-up"));
            None
        }
        K::PageDown => {
            effects.push(verb("scroll-down"));
            None
        }
        _ => None,
    };
    if let Some(edit) = motion {
        let extend = shift && ((!ctrl && !alt) || matches!(edit, Edit::WordLeft | Edit::WordRight));
        if matches!(edit, Edit::Left | Edit::Right) && (shift || state.editor.selection().is_none())
        {
            let caret = state.editor.caret();
            let target = paste::tokens(state.editor.text()).find_map(|token| {
                let range = token.range;
                match edit {
                    Edit::Left if range.start < caret && caret <= range.end => Some(range.start),
                    Edit::Right if range.contains(&caret) => Some(range.end),
                    _ => None,
                }
            });
            if let Some(target) = target {
                state.editor.set_caret(target, extend);
                return;
            }
        }
        let range = state.editor.range(edit);
        let whole = widen(state.editor.text(), range.clone());
        let delete = matches!(
            edit,
            Edit::Backspace
                | Edit::ForwardDelete
                | Edit::WordDelete
                | Edit::ForwardWordDelete
                | Edit::KillEnd
                | Edit::KillStart
        );
        if whole != range && edit == Edit::Transpose {
            return;
        }
        if whole != range && delete {
            state.editor.replace(whole, "");
            return;
        }
        state.editor.edit(edit, extend);
        let forward = matches!(
            edit,
            Edit::Right | Edit::WordRight | Edit::End | Edit::NextLine
        );
        let after = state.editor.caret();
        let snapped = snap(state.editor.text(), after, forward);
        if snapped != after {
            state.editor.set_caret(snapped, extend);
        }
    }
}

/// A pill keeps its marker: the caret never rests inside one. Its bounds stay free.
fn snap(text: &str, at: usize, forward: bool) -> usize {
    paste::tokens(text)
        .find(|t| t.range.start < at && at < t.range.end)
        .map_or(at, |t| if forward { t.range.end } else { t.range.start })
}

/// An edit that touches a pill takes it whole; half a marker is corruption.
fn widen(text: &str, range: std::ops::Range<usize>) -> std::ops::Range<usize> {
    let (from, to) = (range.start, range.end);
    paste::tokens(text)
        .filter(|t| t.range.start < to && from < t.range.end)
        .fold(range, |r, t| {
            r.start.min(t.range.start)..r.end.max(t.range.end)
        })
}

fn prefix_key(
    state: &mut ComposerState,
    group: Option<&Group>,
    key: KeyCode,
    effects: &mut Vec<ComposerEffect>,
) {
    use ComposerEffect as E;
    let c = if let KeyCode::Char(c) = key {
        Some(c)
    } else {
        None
    };
    let builtin = |id: &str| matches!(group,Some(Group::BuiltIn(g)) if g == id);
    if group.is_none() {
        if c.is_some_and(|c| c.to_ascii_lowercase() == keymap::palette_key()) {
            effects.push(E::Action(Action::Verb("show-palette".to_owned())));
            return;
        }
        if let Some(g) = c.and_then(|c| state.keymap().group(c)) {
            state.prefix = Some(Some(g));
            return;
        }
        if matches!(key, KeyCode::Tab | KeyCode::BackTab) {
            effects.push(E::Action(Action::Verb("toggle-all-details".to_owned())));
            return;
        }
    }
    if let Some(binding) = c.and_then(|c| state.keymap().lookup(group, c)) {
        effects.push(E::Action(binding.action.clone()));
    } else if builtin("extensions")
        && let Some(g) = c.and_then(|c| state.keymap().subgroup(c))
    {
        state.prefix = Some(Some(g));
    } else if let Some(n) = c.and_then(|c| c.to_digit(10)).filter(|&n| n > 0) {
        if builtin("queue") {
            effects.push(E::QueueRow((n - 1) as usize));
        }
        if builtin("agents") {
            effects.push(E::AgentRow((n - 1) as usize));
        }
    } else if builtin("session") && matches!(key, KeyCode::Backspace | KeyCode::Delete) {
        effects.push(E::Action(Action::Verb("delete-session".to_owned())));
    }
}
