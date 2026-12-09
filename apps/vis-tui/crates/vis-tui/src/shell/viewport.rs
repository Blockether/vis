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
    crate::transcript::content_area(Rect::new(
        area.x,
        area.y,
        area.width,
        area.height.saturating_sub(1),
    ))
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
        fill(buf, self.track, "│", ink(palette, "dialog-hint-key"));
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
    fn user_messages_keep_a_left_gutter_after_one_blank_line() {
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
            .position(|line| *line == "  Second request")
            .unwrap();
        let gap = frame.area(super::super::layout::Slot::HeaderGap);
        assert_eq!(gap.height, 1);
        let start = usize::from(gap.y);
        assert_eq!(
            &lines[start..start + 4],
            ["", "  You", "", "  First request"]
        );
        assert_eq!(
            &lines[second - 4..=second],
            ["  First answer", "", "  You", "", "  Second request"]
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
        for row in short.y..short.bottom() {
            let symbol = if bar.is_thumb(row) { "█" } else { "│" };
            assert_eq!(buffer[(short.right() - 2, row)].symbol(), symbol);
        }
    }

    #[test]
    fn the_track_uses_the_same_visible_rows_as_transcript_selection() {
        let panel = Rect::new(4, 8, 24, 6);
        let body = content(panel);
        assert_eq!(body, Rect::new(6, 8, 22, 5));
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

    #[test]
    fn left_gutter_keeps_text_links_selection_and_excerpts_aligned() {
        use ratatui::layout::Position;

        let theme = vis_tui_theme::Theme::all().next().unwrap();
        for panel in [Rect::new(0, 0, 40, 12), Rect::new(7, 3, 80, 12)] {
            let body = content(panel);
            let bubble = Bubble::assistant("a", "[Page](https://example.com)");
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
                    bubbles: vec![bubble.clone()],
                    has_older: false,
                },
            );
            let mut buffer = Buffer::empty(panel);
            transcript::render_body(body, &mut buffer, &state, theme);
            let link = transcript::body_hits(body, &state)
                .into_iter()
                .find(|hit| matches!(hit.target, Target::Link { .. }))
                .unwrap();
            assert_eq!(link.bounds.x, panel.x + 2);
            assert_eq!(buffer[(link.bounds.x, link.bounds.y)].symbol(), "P");
            let point = state.document_point(body, Position::new(link.bounds.x, link.bounds.y));
            assert_eq!(point.col, 0);
            assert!(state.copy_bubble(point).unwrap().contains("[Page]"));
            assert!(
                crate::render_check::rows(&buffer)
                    .iter()
                    .all(|line| line.starts_with("  "))
            );

            let mut excerpt = Buffer::empty(panel);
            transcript::render_excerpt(panel, &mut excerpt, &bubble, &Default::default(), theme);
            let page = crate::render_check::rows(&excerpt)
                .into_iter()
                .find(|line| line.contains("Page"))
                .unwrap();
            assert!(page.starts_with("  Page"));
        }
        for width in 0..=2 {
            let panel = Rect::new(7, 3, width, 5);
            let body = content(panel);
            assert_eq!(body.width, 0);
            assert!(body.x <= panel.right());
        }
    }
}
