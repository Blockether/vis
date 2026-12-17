//! Settings surfaces carried by the shared dialog stack.

use super::{SettingsMsg, SettingsState, hints, provider, render};
use crate::dialogs::{
    Dialog, DialogResult, Effect, Item, Key, Layout, Modal, Picker, PickerOptions, PointerKind,
    render_hint_bar,
};
use ratatui::{buffer::Buffer, layout::Position};
use serde_json::json;
use vis_tui_theme::Palette;

pub const SETTINGS_ID: &str = "settings";
const MODEL_PREFIX: &str = "settings/session-model/";

pub fn settings(state: &SettingsState) -> Modal {
    Modal::new(SETTINGS_ID, state.title(), Dialog::Custom)
}

/// Paint the settings body inside the layout the shared host supplied.
pub fn paint(
    layout: Layout,
    buffer: &mut Buffer,
    state: &SettingsState,
    palette: &dyn Palette,
) -> Option<Position> {
    if layout.content.is_empty() {
        return None;
    }
    render(layout.content, buffer, state, palette);
    // Join the settings query rule to the two sides of the common frame.
    if layout.content.height >= 2 {
        let y = layout.content.y + 1;
        for (x, glyph) in [(layout.left(), "├"), (layout.bounds.right() - 1, "┤")] {
            if let Some(cell) = buffer.cell_mut((x, y)) {
                cell.set_symbol(glyph);
            }
        }
    }
    render_hint_bar(layout, buffer, palette, hints(layout.inner()));
    let cursor = state.cursor();
    Some(Position::new(
        layout.content.x.saturating_add(cursor.x),
        layout.content.y,
    ))
}

/// Route a custom key from the host. The shell still owns the global keymap.
pub fn input(layout: Layout, key: Key) -> Option<SettingsMsg> {
    Some(match key {
        Key::Up => SettingsMsg::Up,
        Key::Down => SettingsMsg::Down,
        Key::Left => SettingsMsg::Left,
        Key::Right => SettingsMsg::Right,
        Key::PageUp => SettingsMsg::PageUp,
        Key::PageDown => SettingsMsg::PageDown,
        Key::Home => SettingsMsg::Home,
        Key::End => SettingsMsg::End,
        Key::Enter => SettingsMsg::Enter,
        Key::Escape => SettingsMsg::Escape,
        Key::Backspace => SettingsMsg::Backspace,
        Key::Char {
            ch,
            ctrl: false,
            alt: false,
        } if !ch.is_control() => SettingsMsg::Search(ch),
        Key::Pointer(pointer) => {
            let rel = Position::new(
                pointer
                    .point
                    .x
                    .checked_sub(layout.content.x)
                    .unwrap_or(u16::MAX),
                pointer
                    .point
                    .y
                    .checked_sub(layout.content.y)
                    .unwrap_or(u16::MAX),
            );
            match pointer.kind {
                PointerKind::Down => SettingsMsg::MouseDown(rel),
                PointerKind::Up => SettingsMsg::MouseUp(rel),
                PointerKind::Drag => {
                    SettingsMsg::MouseDrag(i32::from(pointer.point.y) - i32::from(layout.content.y))
                }
                PointerKind::Wheel(n) if n < 0 && layout.content.contains(pointer.point) => {
                    SettingsMsg::Up
                }
                PointerKind::Wheel(n) if n > 0 && layout.content.contains(pointer.point) => {
                    SettingsMsg::Down
                }
                _ => return None,
            }
        }
        _ => return None,
    })
}

pub fn session_model(
    session: &str,
    entries: Vec<provider::ModelEntry>,
    columns: Option<(u16, u16)>,
) -> Modal {
    let items = entries
        .into_iter()
        .map(|entry| {
            let value = entry.choice.map_or_else(
                || {
                    let mut value = json!({"reset":true});
                    if let Some(p) = entry.router_default {
                        value["provider"] = json!(p.provider);
                        value["model"] = json!(p.model);
                    }
                    value
                },
                |p| {
                    let mut value = json!({"provider":p.provider,"model":p.model});
                    if let Some(account) = p.account {
                        value["account"] = json!(account);
                    }
                    value
                },
            );
            Item {
                id: value.clone(),
                value,
                label: entry.label,
                hint: entry.current.then(|| "● current".into()),
                ..Item::default()
            }
        })
        .collect();
    let picker = Picker::new(
        items,
        PickerOptions {
            filter: true,
            placeholder: Some("Type to filter models…".into()),
            enter_label: Some("choose".into()),
            min_width: 76,
            content_height: true,
            ..PickerOptions::default()
        },
    );
    let mut modal = Modal::new(
        format!("{MODEL_PREFIX}{session}"),
        "Session model",
        Dialog::Picker(picker),
    );
    modal.columns = columns;
    modal
}

#[derive(Debug, PartialEq, Eq)]
pub struct ModelSelection<'a> {
    pub session: &'a str,
    /// `None` clears the pin; it is not cancellation.
    pub choice: Option<provider::ModelPick>,
    pub router_default: Option<provider::ModelPick>,
}

pub fn session_model_result(effect: &Effect) -> Option<ModelSelection<'_>> {
    let Effect::Finished {
        id,
        result: DialogResult::Item(item),
    } = effect
    else {
        return None;
    };
    let session = id.strip_prefix(MODEL_PREFIX)?;
    let pick = || {
        Some(provider::ModelPick {
            provider: item.value["provider"].as_str()?.into(),
            model: item.value["model"].as_str()?.into(),
            account: item.value["account"].as_str().map(Into::into),
        })
    };
    let (choice, router_default) = if item.value["reset"] == true {
        (None, pick())
    } else {
        (Some(pick()?), None)
    };
    Some(ModelSelection {
        session,
        choice,
        router_default,
    })
}
