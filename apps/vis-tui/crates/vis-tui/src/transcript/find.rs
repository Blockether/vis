use ratatui::{
    buffer::Buffer,
    layout::{Position, Rect},
};
use vis_tui_text::{Style, ellipsize, pad_right, width};
use vis_tui_theme::Palette;

use super::{
    FindAction, Hit, Point, Target,
    paint::{BUTTON, Painter},
};

#[derive(Clone, Debug, Default)]
pub struct Find {
    pub active: bool,
    pub query: String,
    pub case_sensitive: bool,
    pub matches: Vec<Match>,
    pub index: usize,
    pub total: usize,
}

/// A match is stable as estimates above its bubble become exact.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct Match {
    pub(super) bubble: usize,
    pub(super) local: Point,
    pub(super) width: usize,
}

impl Find {
    pub(super) fn recompute<'a>(&mut self, rows: impl Iterator<Item = (usize, usize, &'a str)>) {
        self.matches.clear();
        self.total = 0;
        if self.query.trim().is_empty() {
            self.index = 0;
            return;
        }
        let needle = if self.case_sensitive {
            self.query.clone()
        } else {
            self.query.to_lowercase()
        };
        let mut folded = String::new();
        for (bubble, row, original) in rows {
            // Lowercase mappings can expand a scalar. Convert matching byte offsets
            // back to the original string before counting terminal columns.
            let ascii = original.is_ascii();
            let haystack = if self.case_sensitive {
                original
            } else {
                folded.clear();
                if ascii {
                    folded.push_str(original);
                    folded.make_ascii_lowercase();
                } else {
                    folded.extend(original.chars().flat_map(char::to_lowercase));
                }
                folded.as_str()
            };
            let mut offsets = None;
            for (at, m) in haystack.match_indices(&needle) {
                self.total = self.total.saturating_add(1);
                if self.matches.len() >= 512 {
                    continue;
                }
                let (lo, hi) = if self.case_sensitive || ascii {
                    (at, at + m.len())
                } else {
                    let offsets = offsets.get_or_insert_with(|| folded_offsets(original));
                    let lo = offsets
                        .partition_point(|(folded, _)| *folded <= at)
                        .saturating_sub(1);
                    let hi = offsets.partition_point(|(folded, _)| *folded < at + m.len());
                    (offsets[lo].1, offsets[hi].1)
                };
                self.matches.push(Match {
                    bubble,
                    local: Point {
                        row,
                        col: width(&original[..lo]),
                    },
                    width: width(&original[lo..hi]),
                });
            }
        }
        self.index = self.index.min(self.matches.len().saturating_sub(1));
    }
}

fn folded_offsets(text: &str) -> Vec<(usize, usize)> {
    let mut folded = 0;
    let mut offsets = Vec::new();
    for (i, c) in text.char_indices() {
        offsets.push((folded, i));
        folded += c.to_lowercase().map(char::len_utf8).sum::<usize>();
    }
    offsets.push((folded, text.len()));
    offsets
}

const FIELD: usize = 22;

fn find_geometry(state: &Find, area: Rect) -> (usize, usize, String, String) {
    let qshow = if state.query.trim().is_empty() {
        "type to search…"
    } else {
        &state.query
    };
    let field = format!(" {} ", pad_right(&ellipsize(qshow, FIELD), FIELD));
    let count = if state.query.trim().is_empty() {
        String::new()
    } else if state.matches.is_empty() {
        "0/0".into()
    } else {
        let n = state.matches.len();
        format!(
            "{}/{}{}",
            state.index + 1,
            n,
            if state.total > n {
                format!(" ({})", state.total)
            } else {
                String::new()
            }
        )
    };
    let count = format!("   {count:<9} ");
    let box_w = width(&field) + width(&count) + 1 + 5 + 9 + 3 + 1 + 2;
    let left = usize::from(area.x) + usize::from(area.width).saturating_sub(box_w + 2);
    (left, box_w, field, count)
}

pub fn cursor(area: Rect, state: &Find) -> Option<Position> {
    if !state.active || area.height < 2 || area.width == 0 {
        return None;
    }
    let (left, _, _, _) = find_geometry(state, area);
    let dx = if state.query.trim().is_empty() {
        0
    } else {
        width(&ellipsize(&state.query, FIELD))
    };
    Some(Position::new(
        ((left + 3 + dx) as u16).min(area.right() - 1),
        area.y + 1,
    ))
}

pub fn render_bar(
    area: Rect,
    buffer: &mut Buffer,
    state: &Find,
    palette: &dyn Palette,
) -> Vec<Hit> {
    if !state.active || area.height < 3 {
        return Vec::new();
    }
    let (left, w, field, count) = find_geometry(state, area);
    let y = usize::from(area.y);
    let mut p = Painter::new(area, buffer, palette);
    let border = Style::new("dialog-border", "dialog-bg");
    let body = Style::new("dialog-fg", "dialog-bg");
    p.put(left, y, &format!("┌{}┐", "─".repeat(w - 2)), border);
    p.put(left, y + 2, &format!("└{}┘", "─".repeat(w - 2)), border);
    p.put(left, y + 1, "│", border);
    p.put(left + 1, y + 1, " ", body);
    p.put(
        left + 2,
        y + 1,
        &field,
        Style::new("box-fg", "input-field-bg"),
    );
    let mut at = left + 2 + width(&field);
    p.put(at, y + 1, &count, body);
    at += width(&count);
    let mut hits = Vec::new();
    for (label, action) in buttons(state) {
        p.put(at, y + 1, label, BUTTON);
        if let Some(hit) = Hit::clipped(area, at, y + 1, width(label), Target::Find(action)) {
            hits.push(hit);
        }
        at += width(label);
        p.put(at, y + 1, " ", body);
        at += 1;
    }
    p.put(at, y + 1, "│", border);
    hits
}

fn buttons(state: &Find) -> [(&'static str, FindAction); 4] {
    [
        (
            if state.case_sensitive {
                " ABC "
            } else {
                " abc "
            },
            FindAction::Case,
        ),
        (" ← ", FindAction::Previous),
        (" ▶ ", FindAction::Next),
        (" ✕ ", FindAction::Close),
    ]
}

pub(super) fn hits(area: Rect, state: &Find) -> impl Iterator<Item = Hit> {
    let (left, _, field, count) = find_geometry(state, area);
    let y = usize::from(area.y) + 1;
    let active = state.active && area.height >= 3;
    let mut at = left + 2 + width(&field) + width(&count);
    buttons(state)
        .into_iter()
        .filter_map(move |(label, action)| {
            let cols = width(label);
            let hit = active
                .then(|| Hit::clipped(area, at, y, cols, Target::Find(action)))
                .flatten();
            at += cols + 1;
            hit
        })
}

pub fn render_latest(area: Rect, buffer: &mut Buffer, label: &str, palette: &dyn Palette) {
    Painter::new(area, buffer, palette).put(
        usize::from(area.x),
        usize::from(area.y),
        label,
        BUTTON,
    );
}
