//! Paint Mermaid diagram blocks in the colors of the active Vis theme.

mod block;
mod canvas;
mod charts;
mod gitgraph;
mod graph;
mod graph_layout;
mod graphs;
mod railroad;
mod sequence;
mod trees;

use canvas::{Row, Tone, clean_label, clip};
use ratatui::{
    buffer::{Buffer, CellDiffOption},
    layout::Position,
    style::{Color, Style},
    text::{Line, Span},
};

type Drawing = Result<(Vec<Row>, Option<String>), String>;

/// The height of a terminal cell divided by its width.
#[derive(Clone, Copy, Debug)]
pub struct Options {
    pub cell_aspect: f64,
}

impl Default for Options {
    fn default() -> Self {
        Self { cell_aspect: 2.0 }
    }
}

/// Test the language of a fenced code block.
pub fn is_mermaid(language: &str) -> bool {
    language.eq_ignore_ascii_case("mermaid")
}

/// Draw at most `width` columns, using `color` to resolve Vis theme roles.
/// On failure, return the text for the fallback notice. The caller retains the source.
pub fn draw(
    source: &str,
    width: usize,
    color: impl Fn(&str) -> Option<Color>,
) -> Result<Vec<Line<'static>>, String> {
    draw_with_options(source, width, Options::default(), color)
}

/// Like [`draw`], but with the terminal aspect ratio for round shapes.
pub fn draw_with_options(
    source: &str,
    width: usize,
    options: Options,
    color: impl Fn(&str) -> Option<Color>,
) -> Result<Vec<Line<'static>>, String> {
    let rows = render(source, width, options)?;
    let bg = color("code-block-bg").unwrap_or(Color::Reset);
    Ok(rows
        .into_iter()
        .map(|r| {
            Line::from_iter(paintable(r, width).into_iter().map(|(text, tone)| {
                let fg = color(tone.role()).unwrap_or(Color::Reset);
                Span::styled(text, Style::default().fg(fg).bg(bg))
            }))
        })
        .collect())
}

/// Paint the drawn lines into a filled code block. Unlike a generic Ratatui
/// paragraph, this uses Vis terminal widths when it places each cell.
pub fn paint_lines(buffer: &mut Buffer, origin: Position, lines: &[Line<'_>]) {
    for (dy, line) in lines.iter().enumerate() {
        let Ok(dy) = u16::try_from(dy) else { break };
        let Some(y) = origin.y.checked_add(dy) else {
            break;
        };
        if y >= buffer.area.bottom() {
            break;
        }
        let mut x = origin.x;
        for span in &line.spans {
            for (g, n) in vis_tui_width::graphemes(&span.content) {
                let Some(n) = std::num::NonZeroU16::new(n as u16) else {
                    continue;
                };
                if x.saturating_add(n.get()) > buffer.area.right() {
                    break;
                }
                if let Some(cell) = buffer.cell_mut(Position::new(x, y)) {
                    cell.set_symbol(g).set_style(line.style.patch(span.style));
                    cell.diff_option = CellDiffOption::ForcedWidth(n);
                }
                x += n.get();
            }
        }
    }
}

// Each ANSI run paints at its measured offset. A control ends or extends the
// painted run without changing the offset of the next one.
fn paintable(row: Row, cols: usize) -> Row {
    if !row
        .iter()
        .any(|(s, _)| s.bytes().any(|b| b < 0x20) || s.contains(vis_tui_width::is_inline_sentinel))
    {
        return row;
    }
    let mut chunks: Row = Vec::new();
    for (text, tone) in row {
        if tone == Tone::None
            && let Some((previous, Tone::None)) = chunks.last_mut()
        {
            previous.push_str(&text);
        } else {
            chunks.push((text, tone));
        }
    }
    let mut cells = vec![(String::from(" "), Tone::None); cols];
    let mut start = 0;
    for (text, tone) in chunks {
        let mut stop = start;
        let mut utf16 = start;
        let mut safe = String::new();
        for c in text.chars() {
            match c {
                '\n' | '\r' => break,
                '\t' => {
                    let n = vis_tui_width::TAB_WIDTH - utf16 % vis_tui_width::TAB_WIDTH;
                    safe.extend(std::iter::repeat_n(' ', n));
                    utf16 += n;
                }
                c if vis_tui_width::is_inline_sentinel(c) => (),
                c => {
                    safe.push(if c < '\u{20}' { ' ' } else { c });
                    utf16 += c.len_utf16();
                }
            }
        }
        for (g, n) in vis_tui_width::graphemes(&safe) {
            if stop >= cols {
                break;
            }
            if n == 0 {
                continue;
            }
            let glyph = if stop + n > cols { " " } else { g };
            cells[stop] = (glyph.to_owned(), tone);
            if n == 2 && stop + 1 < cols {
                cells[stop + 1] = (String::new(), tone);
            }
            stop += n;
        }
        start += canvas::width(&text);
    }
    canvas::row(cells)
}

#[derive(Debug)]
struct Source<'a> {
    kind: String,
    args: &'a str,
    lines: Vec<&'a str>,
    title: Option<String>,
    settings: String,
}

fn read_source(source: &str) -> Option<Source<'_>> {
    let mut lines = source.lines().peekable();
    while lines.peek().is_some_and(|s| s.trim().is_empty()) {
        lines.next();
    }
    let mut title = None;
    let mut settings = Vec::new();
    if lines.peek().is_some_and(|s| s.trim() == "---") {
        lines.next();
        for line in lines.by_ref() {
            if line.trim() == "---" {
                break;
            }
            if title.is_none() {
                title = line.strip_prefix("title:").map(clean_label);
            }
            settings.push(line);
        }
    }
    let remaining: Vec<_> = lines
        .filter(|s| {
            let trimmed = s.trim_start();
            if trimmed.starts_with("%%{") {
                settings.push(s);
            }
            !trimmed.starts_with("%%")
        })
        .collect();
    let mut lines = remaining.into_iter().skip_while(|s| s.trim().is_empty());
    let line = lines.next()?.trim_start();
    let split = line.find(char::is_whitespace).unwrap_or(line.len());
    let (kind, args) = line.split_at(split);
    let args = args.split_once("%%").map_or(args, |(args, _)| args).trim();
    Some(Source {
        kind: kind.to_lowercase(),
        args,
        lines: lines.collect(),
        title,
        settings: settings.join("\n"),
    })
}

fn render(source: &str, width: usize, options: Options) -> Result<Vec<Row>, String> {
    if width == 0 {
        return Err("no width".into());
    }
    let source = read_source(source).ok_or("empty diagram")?;
    let (mut rows, title) = match source.kind.as_str() {
        "flowchart" | "graph" | "swimlane-beta" | "agentflow-beta" | "usecase-beta" => {
            graph::flowchart(&source, width)
        }
        "gitgraph" | "gitgraph:" => gitgraph::draw(&source, width),
        "pie" => charts::pie(&source, width, options.cell_aspect),
        "xychart" | "xychart-beta" => charts::xy_chart(&source, width),
        "radar-beta" => charts::radar(&source, width),
        "sankey" | "sankey-beta" => charts::sankey(&source, width),
        "gantt" => charts::gantt(&source, width),
        "packet" | "packet-beta" => charts::packet(&source, width),
        "quadrantchart" => charts::quadrant(&source, width),
        "wardley-beta" => charts::wardley(&source, width),
        "journey" => charts::journey(&source, width),
        "venn-beta" => charts::venn(&source, width),
        "cynefin-beta" => charts::cynefin(&source, width),
        "eventmodeling" => charts::event_modeling(&source, width),
        "block" | "block-beta" => block::draw(&source, width),
        "classdiagram" | "classdiagram-v2" => graphs::class(&source, width),
        "statediagram" | "statediagram-v2" => graphs::state(&source, width),
        "erdiagram" => graphs::er(&source, width),
        "requirementdiagram" => graphs::requirement(&source, width),
        "c4context" | "c4container" | "c4component" | "c4dynamic" | "c4deployment" => {
            graphs::c4(&source, width)
        }
        "architecture-beta" => graphs::architecture(&source, width),
        "sequencediagram" | "zenuml" => sequence::draw(&source, width),
        "mindmap" => trees::mindmap(&source, width),
        "treeview-beta" => trees::tree_view(&source, width),
        "treemap" | "treemap-beta" => trees::treemap(&source, width),
        "ishikawa" | "ishikawa-beta" => trees::ishikawa(&source, width),
        "timeline" => trees::timeline(&source, width),
        "railroad-beta" | "railroad-ebnf-beta" | "railroad-abnf-beta" | "railroad-peg-beta" => {
            railroad::draw(&source, width)
        }
        "kanban" => trees::kanban(&source, width),
        _ => Err(format!("unknown diagram type: {}", clip(&source.kind, 30))),
    }?;
    if let Some(title) = source
        .title
        .into_iter()
        .chain(title)
        .find(|s| !s.trim().is_empty())
    {
        rows.splice(0..0, [vec![(clip(&title, width), Tone::Text)], vec![]]);
    }
    if rows.is_empty() {
        return Err("empty diagram".into());
    }
    let max = rows.iter().map(canvas::row_width).max().unwrap_or(0);
    if max > width {
        return Err(format!("too wide: {max} > {width} cols"));
    }
    Ok(rows)
}
