//! Connect the recording picker to the shared modal host.

use super::{RecordingPicker, VoiceMsg};
use crate::dialogs::{
    self, Dialog, DialogResult, DialogsMsg, DialogsState, Effect, Item, Key, Modal, Painted,
    Picker, PickerOptions, Pointer,
};
use crossterm::event::{Event, KeyCode, KeyModifiers};
use serde_json::Value;

pub const RECORDINGS_DIALOG: &str = "voice/recordings";

pub fn recording_modal(recordings: &RecordingPicker) -> Modal {
    let rows = recordings
        .rows()
        .enumerate()
        .map(|(index, (label, description))| Item {
            id: Value::from(index),
            label: label.into(),
            description: Some(description.into()),
            ..Item::default()
        })
        .collect();
    let options = PickerOptions {
        content_height: true,
        enter_label: Some(RecordingPicker::ENTER_LABEL.into()),
        ..PickerOptions::default()
    };
    Modal::new(
        RECORDINGS_DIALOG,
        RecordingPicker::TITLE,
        Dialog::Picker(Picker::new(rows, options)),
    )
}

/// Transfer only the recording dialog result back to its owner.
pub fn recording_selection(effect: &Effect, binding: &str) -> Option<VoiceMsg> {
    let Effect::Finished { id, result } = effect else {
        return None;
    };
    if id != RECORDINGS_DIALOG {
        return None;
    }
    let index = match result {
        DialogResult::Item(item) => item.id.as_u64().and_then(|i| usize::try_from(i).ok()),
        _ => None,
    };
    Some(match index {
        Some(index) => VoiceMsg::PickRecording {
            index,
            binding: binding.into(),
        },
        None => VoiceMsg::ClosePicker,
    })
}

pub fn sync_recording_modal(state: &mut DialogsState, picker: Option<&RecordingPicker>) -> bool {
    match (picker, state.top()) {
        (Some(picker), None) => {
            dialogs::update(state, DialogsMsg::Open(recording_modal(picker)));
            true
        }
        (None, Some(top)) if top.id == RECORDINGS_DIALOG => {
            dialogs::update(state, DialogsMsg::Close(DialogResult::Cancelled));
            true
        }
        _ => false,
    }
}

/// Send terminal events to the shared modal only when it owns the recording picker.
pub fn recording_input(
    state: &mut DialogsState,
    painted: Option<Painted>,
    event: &Event,
    binding: impl FnOnce() -> String,
) -> Option<Vec<VoiceMsg>> {
    state.top().filter(|top| top.id == RECORDINGS_DIALOG)?;
    let input = match event {
        Event::Key(key)
            if key.code == KeyCode::Char('c') && key.modifiers == KeyModifiers::CONTROL =>
        {
            return None;
        }
        Event::Key(key) => Key::from_terminal(*key).map(DialogsMsg::Key),
        Event::Mouse(mouse) => Pointer::from_terminal(*mouse)
            .zip(painted)
            .map(|(pointer, painted)| DialogsMsg::Pointer { pointer, painted }),
        _ => return None,
    };
    let effects = input.map_or_else(Vec::new, |input| dialogs::update(state, input));
    if effects.is_empty() {
        return Some(Vec::new());
    }
    let binding = binding();
    Some(
        effects
            .iter()
            .filter_map(|effect| recording_selection(effect, &binding))
            .collect(),
    )
}
