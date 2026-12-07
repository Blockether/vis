//! Keep a jump key bound to the same fold while the transcript changes.

use crossterm::event::{Event, KeyCode, KeyModifiers};
use ratatui::{buffer::Buffer, layout::Rect};
use vis_tui_theme::Palette;

use super::{
    hit::{Action, Disclosure, HitMap, Region},
    paint::{bold, colors, text},
    runtime::{Input, Runtime},
};
use crate::{
    composer::queue::Control,
    dialogs::{self, Dialog, DialogResult, DialogsMsg, Modal, TextInput},
    state::App,
    transcript::{Hit, Target, TranscriptMsg},
};

pub(super) const SEARCH_ACTIVITY: &str = "activity/search";

type Labels = Vec<(char, Disclosure, Action)>;

pub(super) fn freeze(hits: &HitMap) -> Labels {
    hits.labels()
        .filter_map(|(key, hit)| Some((key, hit.disclosure.clone()?, hit.action.clone())))
        .collect()
}

pub(crate) fn register_transcript_hit(hits: &mut HitMap, session: &str, hit: Hit) {
    let disclosure = match &hit.target {
        Target::Toggle(node) => Some(Disclosure::Details {
            session: session.into(),
            node: node.clone(),
        }),
        Target::ActivityPage { id, after, .. } => Some(Disclosure::ActivityPage {
            session: session.into(),
            history: id.clone(),
            after: Some(after.to_string()),
        }),
        Target::ActivitySearch(id) => Some(Disclosure::ActivitySearch {
            session: session.into(),
            history: id.clone(),
        }),
        Target::ClearActivitySearch(id) => Some(Disclosure::ActivityPage {
            session: session.into(),
            history: id.clone(),
            after: Some("0".into()),
        }),
        Target::LiveArtifact { value, receipt } => (|| {
            Some(Disclosure::LiveArtifact {
                session: session.into(),
                iteration: value["iteration_id"].as_str()?.into(),
                index: usize::try_from(value["index"].as_u64()?).ok()?,
                receipt: *receipt,
            })
        })(),
        Target::Path(url) => Some(Disclosure::File {
            session: session.into(),
            url: url.clone(),
        }),
        _ => None,
    };
    hits.push(Region {
        bounds: hit.bounds,
        disclosure,
        action: Action::Transcript(hit.target),
        enabled: true,
    });
}

pub(crate) fn register_queue(hits: &mut HitMap, bounds: Rect, session: &str, control: Control) {
    let (action, disclosure) = match control {
        Control::Send {
            session_id,
            turn_id,
            ..
        } => (
            Action::QueueSend {
                session: session_id.clone(),
                turn: turn_id.clone(),
            },
            Some(Disclosure::QueueSend {
                session: session_id,
                turn: turn_id,
            }),
        ),
        Control::SendAll { session_id } => (
            Action::QueueSendAll {
                session: session_id.clone(),
            },
            Some(Disclosure::QueueSendAll {
                session: session_id,
            }),
        ),
        Control::Resume { session_id } => (
            Action::QueueResume {
                session: session_id,
            },
            None,
        ),
        Control::Focus { session_id, index } => (
            Action::QueueFocus {
                session: session_id,
                index,
            },
            None,
        ),
        Control::EditRow { session_id, key } => (
            Action::QueueEditRow {
                session: session_id,
                key,
            },
            None,
        ),
        Control::Remove { session_id, key } => (
            Action::QueueRemove {
                session: session_id,
                key,
            },
            None,
        ),
        Control::Edit => (
            Action::QueueEdit {
                session: session.into(),
            },
            None,
        ),
    };
    hits.push(Region {
        bounds,
        action,
        disclosure,
        enabled: true,
    });
}

impl Runtime {
    pub(crate) fn paint_fold_labels(&self, buf: &mut Buffer, hits: &HitMap, palette: &dyn Palette) {
        let Some(labels) = &self.fold_labels else {
            return;
        };
        let style = bold(colors(palette, "terminal-bg", "warning-fg"));
        for (key, target, _) in labels {
            if let Some(hit) = hits
                .staging()
                .iter()
                .find(|hit| hit.disclosure.as_ref() == Some(target))
            {
                if matches!(target, Disclosure::LiveArtifact { .. }) {
                    let border = bold(colors(palette, "warning-fg", "terminal-bg"));
                    for row in hits
                        .staging()
                        .iter()
                        .filter(|row| row.disclosure.as_ref() == Some(target))
                    {
                        text(buf, row.bounds, 0, "┃", border);
                        if row.bounds.width > 1 {
                            text(
                                buf,
                                row.bounds,
                                usize::from(row.bounds.width - 1),
                                "┃",
                                border,
                            );
                        }
                    }
                }
                text(
                    buf,
                    hit.bounds,
                    0,
                    &key.to_ascii_uppercase().to_string(),
                    style,
                );
            }
        }
    }

    pub fn detail_label_input(&mut self, app: &App, event: &Event, now: u64) -> Option<Input> {
        let Event::Key(key) = event else { return None };
        let labels = self.fold_labels.take()?;
        if let KeyCode::Char(ch) = key.code
            && !key
                .modifiers
                .intersects(KeyModifiers::CONTROL | KeyModifiers::ALT)
            && let Some((_, _, action)) = labels
                .into_iter()
                .find(|(key, _, _)| *key == ch.to_ascii_lowercase())
        {
            return Some(self.click(app, action, now));
        }
        Some(Input {
            repaint: true,
            ..Input::default()
        })
    }

    pub(super) fn prompt_activity_search(&mut self, sid: &str, id: String) -> Input {
        let mut field = TextInput::new("Text", "");
        field
            .body
            .push("Searches every retained operation of this Activity.".into());
        self.activity_search = Some((sid.into(), id));
        dialogs::update(
            &mut self.dialogs,
            DialogsMsg::Open(Modal::new(
                SEARCH_ACTIVITY,
                "Search Activity",
                Dialog::Input(field),
            )),
        );
        Input {
            repaint: true,
            ..Input::default()
        }
    }

    pub(super) fn finish_activity_search(&mut self, result: DialogResult) -> Input {
        let intent = self.activity_search.take();
        let (Some((sid, id)), DialogResult::Text(query)) = (intent, result) else {
            return Input::default();
        };
        self.apply_transcript(&sid, TranscriptMsg::SearchActivity { id, query })
    }
}
