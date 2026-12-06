//! Freeze disclosure keys while the screen changes.

use crossterm::event::{KeyCode, KeyEvent, KeyModifiers};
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

pub fn register_transcript(hits: &mut HitMap, sid: &str, hit: Hit) {
    let disclosure = match &hit.target {
        Target::Toggle(node) => Some(Disclosure::Details {
            session: sid.into(),
            node: node.clone(),
        }),
        Target::Path(url) => Some(Disclosure::File {
            session: sid.into(),
            url: url.clone(),
        }),
        Target::ActivityPage { id, after, .. } => Some(Disclosure::ActivityPage {
            session: sid.into(),
            history: id.clone(),
            after: Some(after.to_string()),
        }),
        Target::ActivitySearch(id) => Some(Disclosure::ActivitySearch {
            session: sid.into(),
            history: id.clone(),
        }),
        Target::ClearActivitySearch(id) => Some(Disclosure::ActivityPage {
            session: sid.into(),
            history: id.clone(),
            after: Some("0".into()),
        }),
        _ => None,
    };
    hits.push(Region {
        bounds: hit.bounds,
        action: Action::Transcript(hit.target),
        disclosure,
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

fn find<'a>(hits: &'a HitMap, frozen: &Region) -> Option<&'a Region> {
    hits.current()
        .iter()
        .find(|region| region.disclosure == frozen.disclosure)
}

pub fn paint(buf: &mut Buffer, hits: &HitMap, labels: &[(char, Region)], palette: &dyn Palette) {
    let style = bold(colors(palette, "terminal-bg", "warning-fg"));
    for (letter, frozen) in labels {
        if let Some(region) = find(hits, frozen) {
            text(
                buf,
                region.bounds,
                0,
                &letter.to_ascii_uppercase().to_string(),
                style,
            );
        }
    }
}

impl Runtime {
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

    pub(super) fn info_notice(&mut self, text: &str, ttl: i64) {
        self.notice(text, ttl, self.navigator.active_session.clone());
    }

    pub(super) fn global_info_notice(&mut self, text: &str, ttl: i64) {
        self.notice(text, ttl, None);
    }

    fn notice(&mut self, text: &str, ttl: i64, session_id: Option<String>) {
        use crate::agent_team::notifications::{Level, Notice};
        self.team.notifications.push(
            Notice {
                id: format!("keyboard:{text}"),
                text: text.into(),
                session_id,
                level: Level::Info,
                ttl_ms: Some(ttl),
                ..Notice::default()
            },
            self.navigator.now_ms,
        );
    }

    pub(super) fn toggle_detail_labels(&mut self, hits: &HitMap) {
        if !self.detail_labels.is_empty() {
            self.detail_labels.clear();
            return;
        }
        self.detail_labels = hits.labels().map(|(key, hit)| (key, hit.clone())).collect();
        if self.detail_labels.is_empty() {
            self.global_info_notice("No collapsible elements on screen to label.", 2000);
        } else {
            self.global_info_notice(
                "Jump to fold: press a highlighted letter · Esc / C-g to cancel",
                4000,
            );
        }
    }

    pub fn detail_label_event(
        &mut self,
        app: &App,
        hits: &HitMap,
        event: &crossterm::event::Event,
        now: u64,
    ) -> Option<Input> {
        let crossterm::event::Event::Key(key) = event else {
            return None;
        };
        if self.dialogs.is_active() || self.detail_labels.is_empty() {
            return None;
        }
        Some(self.detail_label_key(app, hits, *key, now))
    }

    fn detail_label_key(&mut self, app: &App, hits: &HitMap, key: KeyEvent, now: u64) -> Input {
        let labels = std::mem::take(&mut self.detail_labels);
        if let KeyCode::Char(key_char) = key.code
            && !key
                .modifiers
                .intersects(KeyModifiers::CONTROL | KeyModifiers::ALT | KeyModifiers::SUPER)
            && let Some((_, frozen)) = labels
                .iter()
                .find(|(letter, _)| *letter == key_char.to_ascii_lowercase())
        {
            return self.click(
                app,
                find(hits, frozen).unwrap_or(frozen).action.clone(),
                now,
            );
        }
        Input {
            repaint: true,
            ..Input::default()
        }
    }
}
