//! The Java client's reasoning band: three preview rows and a separate disclosure.
use vis_tui_text::{Style, ellipsize, truncate_columns, width};

use super::{
    Disclosure, Target,
    paint::{Row, bold},
    prose::{self, LayoutKind},
};

const PAPER: Style = Style::new("dialog-hint", "iteration-header-bg");
const INK: Style = Style {
    italic: true,
    ..PAPER
};

/// `bare`: under a THINKING digest row, the band repeats no label and hides nothing.
pub(super) fn rows(
    text: &str,
    cols: usize,
    folds: &Disclosure,
    node: &str,
    bare: bool,
) -> Vec<Row> {
    let text = normalize(text);
    let mut body = prose::rows(&text, cols, 2, LayoutKind::Thinking);
    for row in &mut body {
        if row.fill.is_some_and(|(_, _, style)| style.bg == PAPER.bg) {
            row.fill = Some((0, cols, PAPER));
        }
    }
    let mut rows = vec![Row::new(), Row::band(cols, PAPER)];
    // Hiding only one or two rows costs more space than it saves.
    if bare {
        // The digest row above names the band and folds it.
    } else if body.len() >= 6 {
        let open = folds.open(node, false);
        let suffix = if open {
            " ▾".to_owned()
        } else {
            format!(" ▸  +{} more", body.len() - 3)
        };
        let mut header = Row::band(cols, PAPER);
        header.push(2, "THINKING", bold(INK));
        header.push(10, ellipsize(&suffix, cols.saturating_sub(12)), INK);
        header.hit(2, cols.saturating_sub(4), Target::Toggle(node.into()));
        rows.push(header);
        rows.push(Row::band(cols, PAPER));
        if !open {
            body.truncate(3);
            while body.len() > 1 && body.last().is_some_and(|row| row.text().trim().is_empty()) {
                body.pop();
            }
            if let Some(last) = body.last_mut() {
                let end = width(&last.text()).min(cols.saturating_sub(4));
                for (col, run) in &mut last.runs {
                    run.text = truncate_columns(&run.text, end.saturating_sub(*col)).into_owned();
                }
                last.push(end, " …", INK);
                last.hit(2, cols.saturating_sub(4), Target::Toggle(node.into()));
            }
        }
    } else {
        // A short band keeps its label without a disclosure, like the Companion's band.
        let mut header = Row::band(cols, PAPER);
        header.push(2, "THINKING", bold(INK));
        rows.push(header);
        rows.push(Row::band(cols, PAPER));
    }
    rows.extend(body);
    rows.push(Row::band(cols, PAPER));
    rows
}

// Match the Java reasoning IR: hard line breaks, with a blank after a sentence.
fn normalize(text: &str) -> String {
    let lines: Vec<_> = text
        .trim()
        .lines()
        .map(str::trim_end)
        .filter(|s| !s.is_empty())
        .collect();
    let mut out = String::new();
    for (i, line) in lines.iter().enumerate() {
        out.push_str(line);
        if i + 1 < lines.len() {
            out.push('\n');
            let end = line.strip_suffix(['"', '\'', ')', ']']).unwrap_or(line);
            if end.ends_with(['.', '!', '?', '…']) && !lines[i + 1].starts_with(char::is_whitespace)
            {
                out.push('\n');
            }
        }
    }
    out
}
