//! Connect the recording picker to the shared modal host.

use super::{RecordingPicker, VoiceMsg};
use crate::dialogs::{Dialog, DialogResult, Effect, Item, Modal, Picker, PickerOptions};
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
