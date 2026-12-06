//! Keep a jump key bound to the same fold while the transcript changes.

use crossterm::event::{Event, KeyCode, KeyModifiers};
use ratatui::buffer::Buffer;
use vis_tui_theme::Palette;

use super::{
    hit::{Action, Disclosure, HitMap, Region},
    paint::{bold, colors, text},
    runtime::{Input, Runtime},
};
use crate::{
    state::App,
    transcript::{Hit, Target},
};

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
}
