//! Keep a compact recipe for short answers, not a second cache of paint rows.

use vis_tui_text::{Style, StyledRun};

use super::Row;
use crate::transcript::Target;

type Hit = (usize, usize, Target);
type Hits = (usize, Box<[Hit]>);

pub(super) struct Rows {
    lines: Box<[Line]>,
    runs: Box<[Run]>,
    text: Box<str>,
    styles: Box<[Style]>,
    hits: Box<[Hits]>,
}

struct Line {
    end: usize,
    selection: (u16, u16),
    fill: Option<(u16, u16, u8)>,
}

struct Run {
    col: u16,
    end: u16,
    style: u8,
}

fn save_style(styles: &mut Vec<Style>, style: Style) -> Option<u8> {
    if let Some(at) = styles.iter().position(|old| *old == style) {
        return u8::try_from(at).ok();
    }
    let at = u8::try_from(styles.len()).ok()?;
    styles.push(style);
    Some(at)
}

fn short_target(target: &Target) -> bool {
    match target {
        Target::Fork { session, turn } => session.len().saturating_add(turn.len()) <= 1024,
        Target::Link { url, .. } | Target::Path(url) | Target::Toggle(url) => url.len() <= 1024,
        _ => false,
    }
}

impl Line {
    fn pack(row: &Row, end: usize, styles: &mut Vec<Style>) -> Option<Self> {
        if row.activity_ink_carry.is_some()
            || row.source_width.is_some()
            || row.image.is_some()
            || row.component.is_some()
            || row.spinner.is_some()
        {
            return None;
        }
        let fill = if let Some((col, width, style)) = row.fill {
            Some((
                u16::try_from(col).ok()?,
                u16::try_from(width).ok()?,
                save_style(styles, style)?,
            ))
        } else {
            None
        };
        Some(Self {
            end,
            selection: row.selection,
            fill,
        })
    }
}

impl Rows {
    pub fn pack(rows: &[Row]) -> Option<Box<Self>> {
        if !(5..=48).contains(&rows.len()) {
            return None;
        }
        let mut lines = Vec::with_capacity(rows.len());
        let (mut text, mut runs, mut styles, mut hits) =
            (String::new(), Vec::new(), Vec::new(), Vec::new());
        for (index, row) in rows.iter().enumerate() {
            for (col, run) in &row.runs {
                if runs.len() >= 256 || text.len().saturating_add(run.text.len()) > 8192 {
                    return None;
                }
                text.push_str(&run.text);
                runs.push(Run {
                    col: u16::try_from(*col).ok()?,
                    end: text.len() as u16,
                    style: save_style(&mut styles, run.style)?,
                });
            }
            lines.push(Line::pack(row, runs.len(), &mut styles)?);
            if !row.hits.is_empty() {
                if hits.len() >= 16
                    || row.hits.len() > 8
                    || row.hits.iter().any(|(_, _, target)| !short_target(target))
                {
                    return None;
                }
                hits.push((index, row.hits.clone().into_boxed_slice()));
            }
        }
        Some(Box::new(Self {
            lines: lines.into_boxed_slice(),
            runs: runs.into_boxed_slice(),
            text: text.into_boxed_str(),
            styles: styles.into_boxed_slice(),
            hits: hits.into_boxed_slice(),
        }))
    }

    pub fn unpack(&self) -> Vec<Row> {
        let (mut first, mut start) = (0, 0);
        let mut hits = self.hits.iter().peekable();
        self.lines
            .iter()
            .enumerate()
            .map(|(index, line)| {
                let runs = self.runs[first..line.end]
                    .iter()
                    .map(|run| {
                        let end = usize::from(run.end);
                        let text = &self.text[start..end];
                        start = end;
                        (
                            usize::from(run.col),
                            StyledRun::new(text, self.styles[usize::from(run.style)]),
                        )
                    })
                    .collect();
                first = line.end;
                Row {
                    fill: line.fill.map(|(col, width, style)| {
                        (
                            usize::from(col),
                            usize::from(width),
                            self.styles[usize::from(style)],
                        )
                    }),
                    runs,
                    hits: hits
                        .next_if(|item| item.0 == index)
                        .map(|item| item.1.to_vec())
                        .unwrap_or_default(),
                    selection: line.selection,
                    ..Row::new()
                }
            })
            .collect()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn recipes_keep_exact_runs_fill_copy_lanes_and_hits() {
        let plain = Style::new("answer-fg", "answer-bg");
        let bold = Style {
            bold: true,
            ..plain
        };
        let mut rows = vec![Row::new(); 7];
        rows[1] = Row::band(80, plain);
        rows[1].push(2, "猫 e\u{301}  ", bold);
        rows[1].push(5, "  ", plain);
        rows[1].push(8, "", bold);
        rows[1].selection = (2, 73);
        rows[1].hit(
            4,
            8,
            Target::Link {
                url: "https://example.com".into(),
                user: false,
            },
        );
        rows[5].push(10, "run after blank rows", plain);
        rows[5].hit(12, 1, Target::Toggle("other row".into()));
        let restored = Rows::pack(&rows).unwrap().unpack();
        assert_eq!(restored.len(), rows.len());
        for (old, new) in rows.iter().zip(restored) {
            assert_eq!(old.runs, new.runs);
            assert_eq!(old.hits, new.hits);
            assert_eq!(old.fill, new.fill);
            assert_eq!(old.selection, new.selection);
        }
        rows[1].activity_ink_carry = Some("answer-fg");
        assert!(Rows::pack(&rows).is_none());
        rows[1].activity_ink_carry = None;
        rows[1].hit(4, 8, Target::Path("p".repeat(1025)));
        assert!(Rows::pack(&rows).is_none());
    }
}
