//! Transcript gutters and its one-cell scroll thumb.

use ratatui::{buffer::Buffer, layout::Rect};
use vis_tui_theme::Palette;

use super::{
    header::button,
    hit::Action,
    paint::{Chrome, fill, ink},
};
use crate::transcript::{Target, TranscriptState};

pub(crate) fn content(area: Rect) -> Rect {
    Rect::new(area.x, area.y, area.width, area.height.saturating_sub(1))
}

pub(crate) struct Bar {
    track: Rect,
    thumb: u16,
    bottom: usize,
}

impl Bar {
    pub(crate) fn new(area: Rect, state: &TranscriptState) -> Option<Self> {
        let bottom = state.bottom();
        if bottom == 0 || area.width < 5 || area.height < 3 {
            return None;
        }
        let track = Rect::new(area.right() - 2, area.y, 1, area.height);
        let offset = state.scroll.displayed(bottom).min(bottom);
        let thumb = track.y + ((track.height - 1) as f64 * (offset as f64 / bottom as f64)) as u16;
        Some(Self {
            track,
            thumb,
            bottom,
        })
    }

    pub(crate) fn paint(&self, buf: &mut Buffer, palette: &dyn Palette) {
        fill(
            buf,
            Rect::new(self.track.x, self.thumb, 1, 1),
            "█",
            ink(palette, "dialog-hint-key"),
        );
    }

    pub(crate) fn owns(&self, col: u16, row: u16) -> bool {
        (self.track.x.saturating_sub(2)..=self.track.x).contains(&col)
            && (self.track.y..self.track.bottom()).contains(&row)
    }

    pub(crate) fn is_thumb(&self, row: u16) -> bool {
        row == self.thumb
    }

    pub(crate) fn grip(&self, row: u16) -> u16 {
        // The thumb is one cell, so the center and any point on it are zero.
        if self.is_thumb(row) {
            row - self.thumb
        } else {
            0
        }
    }

    pub(crate) fn position(&self, row: u16, grip: u16) -> usize {
        let last = self.track.height - 1;
        let offset = row
            .saturating_sub(self.track.y)
            .saturating_sub(grip)
            .min(last);
        (f64::from(offset) / f64::from(last) * self.bottom as f64).round() as usize
    }
}

pub(crate) fn jump(area: Rect, buf: &mut Buffer, count: usize, ctx: &mut Chrome<'_>) {
    if area.height == 0 {
        return;
    }
    let unit = if count == 1 { "message" } else { "messages" };
    let chord = ctx
        .keymap
        .chord("recenter")
        .unwrap_or_else(|| "Command Palette".into());
    let label = format!(" ↓ {count} {unit} ({chord}) ");
    let col = usize::from(area.width).saturating_sub(vis_tui_width::width(&label)) / 2;
    let row = Rect::new(area.x, area.bottom() - 1, area.width.saturating_sub(2), 1);
    button(
        buf,
        row,
        col,
        &label,
        Action::Transcript(Target::Latest),
        ctx,
    );
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::transcript::{self, Bubble, TranscriptMsg};

    #[test]
    fn user_messages_start_at_column_zero_after_one_blank_line() {
        let frame = super::super::layout::frame(
            Rect::new(0, 0, 80, 30),
            super::super::layout::Heights {
                header: 3,
                ..Default::default()
            },
        );
        let panel = frame.area(super::super::layout::Slot::Transcript);
        let body = content(panel);
        let mut state = TranscriptState::default();
        transcript::update(
            &mut state,
            TranscriptMsg::Resize {
                columns: body.width.into(),
                rows: body.height.into(),
                answer_band: false,
            },
        );
        transcript::update(
            &mut state,
            TranscriptMsg::Replace {
                bubbles: vec![
                    Bubble::user("u1", "First request"),
                    Bubble::assistant("a1", "First answer"),
                    Bubble::user("u2", "Second request"),
                    Bubble::assistant("a2", "Second answer"),
                ],
                has_older: false,
            },
        );
        let mut buffer = Buffer::empty(Rect::new(0, 0, 80, 30));
        let theme = vis_tui_theme::Theme::all().next().unwrap();
        transcript::render_body(body, &mut buffer, &state, theme);
        let lines = crate::render_check::rows(&buffer);
        let lines: Vec<_> = lines.iter().map(|line| line.trim_end()).collect();
        let second = lines
            .iter()
            .position(|line| *line == "Second request")
            .unwrap();
        let gap = frame.area(super::super::layout::Slot::HeaderGap);
        assert_eq!(gap.height, 1);
        let start = usize::from(gap.y);
        assert_eq!(&lines[start..start + 3], ["", "You", "First request"]);
        assert_eq!(
            &lines[second - 3..=second],
            ["First answer", "", "You", "Second request"]
        );

        let short = Rect::new(0, 0, 80, 5);
        transcript::update(
            &mut state,
            TranscriptMsg::Resize {
                columns: 80,
                rows: content(short).height.into(),
                answer_band: false,
            },
        );
        let mut buffer = Buffer::empty(short);
        let bar = Bar::new(short, &state).unwrap();
        bar.paint(&mut buffer, theme);
        assert!(
            crate::render_check::rows(&buffer)
                .iter()
                .all(|line| !line.contains('│'))
        );
    }

    #[test]
    fn the_track_uses_the_same_visible_rows_as_transcript_selection() {
        let panel = Rect::new(4, 8, 24, 6);
        let body = content(panel);
        assert_eq!(body, Rect::new(4, 8, 24, 5));
        let mut state = TranscriptState::default();
        transcript::update(
            &mut state,
            TranscriptMsg::Resize {
                columns: body.width.into(),
                rows: body.height.into(),
                answer_band: false,
            },
        );
        assert!(Bar::new(panel, &state).is_none());
        transcript::update(
            &mut state,
            TranscriptMsg::Replace {
                bubbles: (0..5)
                    .map(|id| Bubble::user(id.to_string(), "Message"))
                    .collect(),
                has_older: false,
            },
        );
        let bar = Bar::new(panel, &state).unwrap();
        assert!(bar.is_thumb(panel.bottom() - 1));
        assert!(bar.owns(panel.right() - 4, panel.y));
        assert!(!bar.owns(panel.right() - 5, panel.y));
        assert_eq!(bar.position(0, 0), 0);
        assert_eq!(bar.position(panel.bottom(), 0), state.bottom());
        transcript::update(&mut state, TranscriptMsg::ScrollTo(0));
        assert!(Bar::new(panel, &state).unwrap().is_thumb(panel.y));
    }
}
