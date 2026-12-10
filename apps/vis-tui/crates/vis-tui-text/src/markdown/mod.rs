//! Markdown parser, text layout and terminal row styles.

mod parse;
mod prose;

use crate::{
    ANSWER, CODE, Style, StyledRun, ansi, expand_tabs, fold_columns, graphemes, pad_right,
    table::{Border, border},
    truncate_columns, width, word_wrap,
};
use parse::{Kind, Node};
use prose::{blank, greedy, run, wrap};
use std::borrow::Cow;
use std::sync::Arc;

/// Produce Vis SGR syntax colors without depending on a lexer crate.
pub trait Highlighter {
    fn highlight<'a>(&self, source: &'a str, language: &str) -> Cow<'a, str>;
}

/// Optional Mermaid adapter. A successful drawing contains ANSI text rows.
pub trait Diagram {
    fn draw(&self, source: &str, width: usize) -> Result<Vec<String>, String>;
}

pub struct Plain;
impl Highlighter for Plain {
    fn highlight<'a>(&self, source: &'a str, _language: &str) -> Cow<'a, str> {
        Cow::Borrowed(source)
    }
}

#[derive(Clone, Copy)]
pub struct Options<'a> {
    pub hard_soft_breaks: bool,
    pub justify: bool,
    pub full_justify: bool,
    pub code_fence: bool,
    pub code_spacing: bool,
    pub max_lines: Option<usize>,
    pub highlighter: &'a dyn Highlighter,
    pub diagram: Option<&'a dyn Diagram>,
    pub opaque_fences: &'a [&'a str],
}

impl Default for Options<'_> {
    fn default() -> Self {
        Self {
            hard_soft_breaks: false,
            justify: true,
            full_justify: false,
            code_fence: false,
            code_spacing: true,
            max_lines: None,
            highlighter: &Plain,
            diagram: None,
            opaque_fences: &[],
        }
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct InlineStyle {
    pub bold: bool,
    pub italic: bool,
    pub code: bool,
    pub dim: bool,
    pub link: bool,
    pub marker: bool,
    pub quote: bool,
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Inline {
    pub text: String,
    pub style: InlineStyle,
    pub href: Option<Arc<str>>,
    hard_break: bool,
}

fn plain() -> Inline {
    Inline::default()
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Block {
    #[default]
    Paragraph,
    Margin,
    Heading(u8),
    Quote,
    List,
    Code,
    TableHead,
    TableBody,
    TableBorder,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Diff {
    #[default]
    Context,
    Metadata,
    Hunk,
    Add,
    Delete,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct LinkSpan {
    pub col: usize,
    pub width: usize,
    pub url: Arc<str>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct OpaqueFence {
    pub language: String,
    pub body: String,
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Line {
    pub runs: Vec<Inline>,
    pub block: Block,
    pub wrap: bool,
    pub optimized: bool,
    pub list_indent: usize,
    pub diff: Diff,
    pub table_links: Vec<LinkSpan>,
    pub opaque_fence: Option<OpaqueFence>,
}

impl Line {
    pub fn text(&self) -> String {
        self.runs.iter().map(|r| r.text.as_str()).collect()
    }
    pub fn links(&self) -> Vec<LinkSpan> {
        let mut spans = self.table_links.clone();
        let Some(last) = self
            .runs
            .iter()
            .rposition(|r| r.style.link && r.href.is_some())
        else {
            return spans;
        };
        let mut col = 0;
        for r in &self.runs[..=last] {
            let w = width(&r.text);
            if r.style.link
                && let Some(url) = &r.href
            {
                append_span(&mut spans, col, w, url);
            }
            col += w;
        }
        spans
    }
    fn blank(&self) -> bool {
        self.opaque_fence.is_none() && self.runs.iter().all(|r| blank(&r.text))
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct PaintRow {
    /// A base fill under any drawn cells.
    pub base: Style,
    pub overlays: Vec<(usize, Style)>,
    pub runs: Vec<(usize, StyledRun)>,
}

fn append_span(out: &mut Vec<LinkSpan>, col: usize, w: usize, url: &Arc<str>) {
    if let Some(last) = out.last_mut()
        && last.url == *url
        && last.col + last.width == col
    {
        last.width += w;
    } else {
        out.push(LinkSpan {
            col,
            width: w,
            url: url.clone(),
        });
    }
}

fn inline(node: &Node, mut style: InlineStyle, href: &Option<Arc<str>>, out: &mut Vec<Inline>) {
    let mut link = href.clone();
    let text = match &node.kind {
        Kind::Text(s) if href.is_none() => {
            let mut start = 0;
            for (at, url) in crate::web_link::bare_links(s) {
                if at > start {
                    out.push(Inline {
                        text: s[start..at].into(),
                        style,
                        ..plain()
                    });
                }
                out.push(Inline {
                    text: crate::web_link::long_label(url).unwrap_or_else(|| url.into()),
                    style: InlineStyle {
                        link: true,
                        ..style
                    },
                    href: Some(Arc::from(url)),
                    hard_break: false,
                });
                start = at + url.len();
            }
            Some(&s[start..])
        }
        Kind::Text(s) | Kind::Literal(s) => Some(s.as_str()),
        Kind::SoftSpace => Some(" "),
        Kind::Code(s) => {
            style.code = true;
            Some(s.as_str())
        }
        Kind::Break => {
            out.push(Inline {
                hard_break: true,
                ..plain()
            });
            return;
        }
        Kind::Image(s) => {
            style.dim = true;
            Some(s.as_str())
        }
        Kind::Emphasis => {
            style.italic = true;
            None
        }
        Kind::Strong => {
            style.bold = true;
            None
        }
        Kind::Link(url)
            if url.split_once("://").is_some_and(|(scheme, _)| {
                !scheme.contains('/') && crate::web_link::scheme(url).is_none()
            }) =>
        {
            out.push(Inline {
                text: plain_text(node),
                style,
                ..plain()
            });
            return;
        }
        Kind::Link(url) => {
            style.link = true;
            link = Some(Arc::from(url.as_str()));
            let label = plain_text(node);
            if let Some(text) = crate::file_link::label(url, &label)
                .or_else(|| crate::web_link::forge_label(url, &label))
                .or_else(|| {
                    (label.trim().trim_end_matches('/') == url.trim_end_matches('/'))
                        .then(|| crate::web_link::long_label(url))
                        .flatten()
                })
            {
                style.code = false;
                out.push(Inline {
                    text,
                    style,
                    href: link,
                    hard_break: false,
                });
                return;
            }
            None
        }
        _ => None,
    };
    if let Some(text) = text {
        if !text.is_empty() {
            out.push(Inline {
                text: text.to_owned(),
                style,
                href: link,
                hard_break: false,
            });
        }
    } else {
        let literal = matches!(node.kind, Kind::LiteralTilde);
        let start = out.len();
        if literal {
            out.push(Inline {
                text: "~".into(),
                style,
                href: link.clone(),
                hard_break: false,
            });
        }
        for child in &node.children {
            inline(child, style, &link, out);
        }
        if literal {
            if out[start..]
                .iter()
                .all(|s| s.style == style && s.href == link && !s.hard_break)
            {
                let mut joined: String = out.drain(start..).map(|s| s.text).collect();
                joined.push('~');
                out.push(Inline {
                    text: joined,
                    style,
                    href: link,
                    hard_break: false,
                });
            } else {
                out.push(Inline {
                    text: "~".into(),
                    style,
                    href: link,
                    hard_break: false,
                });
            }
        }
    }
}

/// The text of a node without its Markdown marks.
fn plain_text(node: &Node) -> String {
    match &node.kind {
        Kind::Text(s) | Kind::Literal(s) | Kind::Code(s) => s.clone(),
        Kind::SoftSpace | Kind::Break => " ".into(),
        _ => node.children.iter().map(plain_text).collect(),
    }
}

fn inlines(nodes: &[Node], style: InlineStyle) -> Vec<Inline> {
    let mut out = Vec::new();
    for node in nodes {
        inline(node, style, &None, &mut out);
    }
    out
}

fn is_inline(kind: &Kind) -> bool {
    matches!(
        kind,
        Kind::Text(_)
            | Kind::Literal(_)
            | Kind::Code(_)
            | Kind::Break
            | Kind::SoftSpace
            | Kind::Image(_)
            | Kind::Emphasis
            | Kind::Strong
            | Kind::Link(_)
            | Kind::LiteralTilde
    )
}

fn blank_line(block: Block) -> Line {
    Line {
        block,
        ..Line::default()
    }
}

fn retag(lines: &mut [Line], block: Block) {
    for line in lines {
        if line.block != Block::Code {
            line.block = block;
        }
    }
}

/// Parse and lay out Markdown. No theme or syntax crate is needed.
pub fn layout(text: &str, cols: usize, options: Options<'_>) -> Vec<Line> {
    let parser = parse::tree(text, options.hard_soft_breaks);
    let walker = Walker(options);
    let mut output = Vec::new();
    let mut previous_blank = None;
    for block in &parser.children {
        for mut line in walker.block(block, cols.max(1)) {
            let blank = line.blank().then_some(line.block);
            if blank.is_none() || blank != previous_blank {
                trim_trailing_runs(&mut line);
                output.push(line);
            }
            previous_blank = blank;
        }
    }
    let retain = |line: &Line| line.block == Block::Code || !line.blank();
    let start = output.iter().position(retain).unwrap_or(output.len());
    let end = output.iter().rposition(retain).map_or(start, |i| i + 1);
    output.truncate(end);
    output.drain(..start);
    if options.code_spacing {
        if output.first().is_some_and(|l| l.block == Block::Code) {
            output.insert(0, blank_line(Block::Margin));
        }
        if output.last().is_some_and(|l| l.block == Block::Code) {
            output.push(blank_line(Block::Margin));
        }
    }
    if let Some(n) = options.max_lines {
        output.truncate(n);
    }
    if options.justify {
        for line in &mut output {
            if line.wrap && matches!(line.block, Block::Paragraph | Block::List | Block::Quote) {
                justify_runs(&mut line.runs, cols, options.full_justify && line.optimized);
            }
        }
    }
    output
}

fn gap(ch: char) -> bool {
    matches!(ch, ' ' | '\t' | '\r' | '\n' | '\u{b}' | '\u{c}')
}

fn chunks(mut text: &str) -> impl Iterator<Item = &str> {
    std::iter::from_fn(move || {
        let space = gap(text.chars().next()?);
        let end = text.find(|c| gap(c) != space).unwrap_or(text.len());
        let (part, rest) = text.split_at(end);
        text = rest;
        Some(part)
    })
}

/// Justify a line without touching leading list or quote marks or code spaces.
pub fn justify_runs(runs: &mut [Inline], cols: usize, full: bool) {
    let used: usize = runs.iter().map(|r| width(&r.text)).sum();
    if used >= cols {
        return;
    }
    let prefix = runs
        .iter()
        .take_while(|r| r.style.marker || r.style.quote || blank(&r.text))
        .count();
    let text: String = runs[prefix..]
        .iter()
        .flat_map(|r| {
            r.text
                .chars()
                .map(|c| if r.style.code && gap(c) { '\u{a0}' } else { c })
        })
        .collect();
    let count = chunks(&text).filter(|s| s.starts_with(gap)).count();
    let slack = cols - used;
    if count == 0 || (full && slack > 2 * count) || (!full && slack >= count) {
        return;
    }
    let width = cols - runs[..prefix].iter().map(|r| width(&r.text)).sum::<usize>();
    let adjusted = crate::justify_line(&text, width);
    let widened: Vec<_> = chunks(&adjusted).filter(|s| s.starts_with(gap)).collect();
    if count != widened.len()
        || !text
            .split(gap)
            .filter(|w| !w.is_empty())
            .eq(adjusted.split(gap).filter(|w| !w.is_empty()))
    {
        return;
    }
    let mut prev = false;
    let mut i = 0;
    for run in &mut runs[prefix..] {
        if run.style.code {
            prev = false;
            continue;
        }
        if run.text.is_empty() {
            continue;
        }
        let mut next = String::with_capacity(run.text.len());
        for (j, piece) in chunks(&run.text).enumerate() {
            if piece.starts_with(gap) {
                if !(j == 0 && prev) {
                    next.push_str(widened.get(i).copied().unwrap_or(piece));
                    i += 1;
                }
            } else {
                next.push_str(piece);
            }
        }
        prev = run.text.ends_with(gap);
        run.text = next;
    }
}

fn trim_trailing_runs(line: &mut Line) {
    while line.runs.last().is_some_and(|r| blank(&r.text)) {
        line.runs.pop();
    }
}

struct Walker<'a>(Options<'a>);

impl Walker<'_> {
    fn block(&self, node: &Node, cols: usize) -> Vec<Line> {
        let mut lines = match &node.kind {
            Kind::Paragraph => {
                if let [
                    Node {
                        kind: Kind::Code(s),
                        ..
                    },
                ] = node.children.as_slice()
                    && s.encode_utf16().count() >= 40
                    && !is_file_like(s)
                {
                    return self.code(s, "", false, cols);
                }
                let mut lines = wrap(
                    &inlines(&node.children, InlineStyle::default()),
                    cols,
                    &[],
                    &[],
                );
                if lines.is_empty() {
                    lines.push(Line::default());
                }
                lines
            }
            Kind::Heading(n) => heading(*n, &node.children, cols),
            Kind::Quote => self.quote(&node.children, cols),
            Kind::CodeFence { language, open } => {
                let src: String = node
                    .children
                    .iter()
                    .filter_map(|ch| {
                        if let Kind::Text(s) = &ch.kind {
                            Some(s.as_str())
                        } else {
                            None
                        }
                    })
                    .collect();
                if self.0.opaque_fences.contains(&language.as_str()) && !*open {
                    vec![Line {
                        opaque_fence: Some(OpaqueFence {
                            language: language.clone(),
                            body: src,
                        }),
                        ..Line::default()
                    }]
                } else {
                    return self.code(&src, language, *open, cols);
                }
            }
            Kind::List(n) => self.list(*n, &node.children, cols),
            Kind::Table => markdown_table(&node.children, cols),
            Kind::Container => {
                return node
                    .children
                    .iter()
                    .flat_map(|ch| self.block(ch, cols))
                    .collect();
            }
            _ => Vec::new(),
        };
        lines.push(blank_line(Block::Margin));
        lines
    }

    fn quote(&self, nodes: &[Node], cols: usize) -> Vec<Line> {
        let mut lines: Vec<_> = nodes
            .iter()
            .flat_map(|n| self.block(n, cols.saturating_sub(2).max(1)))
            .collect();
        let start = lines
            .iter()
            .position(|l| l.block != Block::Margin)
            .unwrap_or(lines.len());
        lines.drain(..start);
        while lines.last().is_some_and(|l| l.block == Block::Margin) {
            lines.pop();
        }
        lines.dedup_by(|a, b| a.block == Block::Margin && b.block == Block::Margin);
        for line in &mut lines {
            line.runs.insert(
                0,
                Inline {
                    text: "│ ".into(),
                    style: InlineStyle {
                        quote: true,
                        ..InlineStyle::default()
                    },
                    ..plain()
                },
            );
        }
        retag(&mut lines, Block::Quote);
        lines
    }

    fn list(&self, ordered: Option<u64>, items: &[Node], cols: usize) -> Vec<Line> {
        let mut lines = Vec::new();
        let marker_cols = ordered.map_or(2, |n| {
            2 + n
                .saturating_add(items.len().saturating_sub(1) as u64)
                .to_string()
                .len()
        });
        for (i, item) in items.iter().enumerate() {
            let parts = list_parts(&item.children);
            let marker = parts.iter().find_map(|p| {
                if let Part::Inline(nodes) = p {
                    nodes.first().and_then(|n| {
                        if let Kind::Text(s) = &n.kind {
                            Some(s.as_str())
                        } else {
                            None
                        }
                    })
                } else {
                    None
                }
            });
            let task = if ordered.is_some() {
                None
            } else {
                marker.and_then(task_marker)
            };
            let prefix = if let Some(begin) = ordered {
                pad_right(&format!("{}. ", begin + i as u64), marker_cols)
            } else {
                task.map_or("- ", |x| x.0).to_owned()
            };
            let indent = width(&prefix);
            let padding = [run(" ".repeat(indent))];
            let marked = [Inline {
                text: prefix,
                style: InlineStyle {
                    marker: true,
                    ..InlineStyle::default()
                },
                ..plain()
            }];
            for (p, part) in parts.iter().enumerate() {
                let first = if p == 0 { &marked } else { &padding };
                match part {
                    Part::Inline(nodes) => {
                        let mut runs = inlines(nodes, InlineStyle::default());
                        if p == 0
                            && let Some((_, skip)) = task
                            && let Some(initial) = runs.first_mut()
                        {
                            initial.text.drain(..skip);
                        }
                        if p != 0 {
                            lines.push(Line::default());
                        }
                        lines.extend(wrap(&runs, cols, first, &padding));
                    }
                    Part::Block(child) => {
                        let mut inner = self.block(child, cols.saturating_sub(indent).max(1));
                        if matches!(child.kind, Kind::List(_))
                            && inner.last().is_some_and(|l| l.block == Block::Margin)
                        {
                            inner.pop();
                        }
                        for (row, line) in inner.iter_mut().enumerate() {
                            line.runs.insert(
                                0,
                                if p == 0 && row == 0 {
                                    marked[0].clone()
                                } else {
                                    padding[0].clone()
                                },
                            );
                            if line.block == Block::Code {
                                line.list_indent += indent;
                            }
                        }
                        lines.extend(inner);
                    }
                }
            }
        }
        retag(&mut lines, Block::List);
        lines
    }

    fn code(&self, src: &str, lang: &str, open: bool, cols: usize) -> Vec<Line> {
        let content: String = src
            .split('\n')
            .map(expand_tabs)
            .collect::<Vec<_>>()
            .join("\n");
        let normalized = lang.to_ascii_lowercase();
        let mut body = Vec::new();
        if self.0.code_spacing {
            body.push(code_line("", Diff::Context));
        }
        let mermaid_open = normalized == "mermaid" && open;
        if mermaid_open {
            body.extend(code_note(
                "Mermaid diagram: waiting for the closing fence",
                cols,
            ));
        } else if normalized == "mermaid"
            && let Some(renderer) = self.0.diagram
        {
            match renderer.draw(&content, cols) {
                Ok(rows) => body.extend(rows.iter().map(|row| code_line(row, Diff::Context))),
                Err(reason) => {
                    body.extend(code_note(
                        &format!("Mermaid diagram not drawn: {reason}"),
                        cols,
                    ));
                    body.extend(plain_code(&content, cols));
                }
            }
        } else if matches!(normalized.as_str(), "text" | "plain" | "output" | "log") {
            for line in split_code(&content) {
                let mut rows = greedy(&[run(line)], cols, &[], &[]);
                if rows.is_empty() {
                    rows.push(Line::default());
                }
                for row in &mut rows {
                    row.block = Block::Code;
                }
                body.extend(rows);
            }
        } else if normalized == "diff" {
            for line in split_code(&content) {
                let diff = diff_kind(line);
                for part in fold_columns(line, cols) {
                    body.push(code_line(&tone_diff(&part, diff), diff));
                }
            }
        } else if content.contains("\x1b[")
            || matches!(
                normalized.as_str(),
                "python" | "py" | "python3" | "clojure" | "clj" | "cljs" | "cljc" | "edn"
            )
        {
            let source = if content.contains("\x1b[") {
                Cow::Borrowed(content.as_str())
            } else {
                self.0.highlighter.highlight(&content, lang)
            };
            for line in split_code(&source) {
                body.extend(
                    ansi::fold(line, cols)
                        .iter()
                        .map(|s| code_line(s, Diff::Context)),
                );
            }
        } else {
            body.extend(plain_code(&content, cols));
        }
        if !mermaid_open && content.ends_with('\n') {
            body.push(code_line("", Diff::Context));
        }
        if self.0.code_spacing {
            body.push(code_line("", Diff::Context));
        }
        if self.0.code_fence {
            body.insert(0, code_line(&format!("```{lang}"), Diff::Context));
            body.push(code_line("```", Diff::Context));
        }
        if self.0.code_spacing {
            body.insert(0, blank_line(Block::Margin));
            body.push(blank_line(Block::Margin));
        }
        body
    }
}

fn is_file_like(s: &str) -> bool {
    let scheme = s.split_once(':').is_some_and(|(pre, _)| {
        pre.starts_with(|c: char| c.is_ascii_alphabetic())
            && pre
                .bytes()
                .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'+' | b'.' | b'-'))
    });
    !scheme && s.contains('/') && !s.chars().any(|c| c.is_ascii_whitespace() || c == '\u{b}')
}

fn heading(level: u8, nodes: &[Node], cols: usize) -> Vec<Line> {
    let marker = match level {
        3 => "▍ ",
        4 => "▸ ",
        5 => "· ",
        6 => "  · ",
        _ => "",
    };
    let initial = [run(marker)];
    let hanging = [run(" ".repeat(width(marker)))];
    let mut lines = greedy(
        &inlines(
            nodes,
            InlineStyle {
                bold: true,
                ..InlineStyle::default()
            },
        ),
        cols,
        &initial,
        &hanging,
    );
    if lines.is_empty() {
        lines.push(Line::default());
    }
    if level <= 2 {
        let w = if level == 1 {
            cols
        } else {
            lines
                .iter()
                .map(|l| l.runs.iter().map(|r| width(&r.text)).sum())
                .max()
                .unwrap_or(0)
                .min(cols)
        };
        if w != 0 {
            lines.push(Line {
                runs: vec![run(if level == 1 {
                    "━".repeat(w)
                } else {
                    "─".repeat(w)
                })],
                ..Line::default()
            });
        }
    }
    retag(&mut lines, Block::Heading(level));
    lines
}

enum Part<'a> {
    Inline(&'a [Node]),
    Block(&'a Node),
}
fn list_parts(nodes: &[Node]) -> Vec<Part<'_>> {
    let mut out = Vec::new();
    let mut pos = 0;
    while pos < nodes.len() {
        let node = &nodes[pos];
        if matches!(node.kind, Kind::Paragraph) {
            out.push(Part::Inline(&node.children));
            pos += 1;
        } else if is_inline(&node.kind) {
            let len = nodes[pos..]
                .iter()
                .take_while(|n| is_inline(&n.kind))
                .count();
            out.push(Part::Inline(&nodes[pos..pos + len]));
            pos += len;
        } else {
            out.push(Part::Block(node));
            pos += 1;
        }
    }
    out
}

fn task_marker(text: &str) -> Option<(&'static str, usize)> {
    let rest = text.get(3..)?;
    let trimmed = rest.trim_start_matches(|c: char| c.is_ascii_whitespace() || c == '\u{b}');
    if trimmed.len() == rest.len() {
        return None;
    }
    let mark = match &text[..3] {
        "[x]" | "[X]" => "[✓] ",
        "[ ]" => "[ ] ",
        _ => return None,
    };
    Some((mark, text.len() - trimmed.len()))
}

fn split_code(s: &str) -> impl Iterator<Item = &str> {
    let trimmed = s.trim_end_matches('\n');
    let body = if trimmed.ends_with('\r') && s.ends_with('\n') {
        trimmed.trim_end_matches('\r')
    } else {
        trimmed
    };
    body.split('\n')
        .filter(move |_| !body.is_empty() || s.is_empty())
        .map(|r| r.strip_suffix('\r').unwrap_or(r))
}

fn code_line(s: &str, diff: Diff) -> Line {
    let runs = if s.is_empty() {
        Vec::new()
    } else {
        vec![Inline {
            text: s.to_owned(),
            style: InlineStyle {
                code: true,
                ..InlineStyle::default()
            },
            ..plain()
        }]
    };
    Line {
        block: Block::Code,
        runs,
        diff,
        ..Line::default()
    }
}

fn plain_code(content: &str, cols: usize) -> impl Iterator<Item = Line> {
    split_code(content).flat_map(move |line| {
        fold_columns(line, cols)
            .into_iter()
            .map(|part| code_line(&part, Diff::Context))
    })
}

fn code_note(note: &str, cols: usize) -> Vec<Line> {
    let mut rows = greedy(&[run(note)], cols, &[], &[]);
    for row in &mut rows {
        row.block = Block::Code;
    }
    rows
}

pub fn diff_kind(line: &str) -> Diff {
    if line.starts_with("+++") || line.starts_with("---") {
        Diff::Metadata
    } else if line.starts_with("@@") {
        Diff::Hunk
    } else if line.starts_with('+') {
        Diff::Add
    } else if line.starts_with('-') {
        Diff::Delete
    } else {
        Diff::Context
    }
}

fn tone_diff(line: &str, diff: Diff) -> Cow<'_, str> {
    let code = match diff {
        Diff::Metadata => 90,
        Diff::Hunk => 36,
        Diff::Add => 32,
        Diff::Delete => 91,
        Diff::Context => return Cow::Borrowed(line),
    };
    if line.is_empty() {
        Cow::Borrowed(line)
    } else {
        Cow::Owned(format!("\x1b[{code}m{line}\x1b[0m"))
    }
}

fn table_cell(cell: &Node) -> Vec<(char, Option<Arc<str>>)> {
    let runs = inlines(&cell.children, InlineStyle::default());
    let mut chars = Vec::new();
    let mut gap = false;
    for run in &runs {
        let href = if run.style.link { &run.href } else { &None };
        for c in if run.hard_break { " " } else { &run.text }.chars() {
            let ws = c.is_ascii_whitespace() || c == '\u{b}';
            if !ws || !gap {
                chars.push((if ws { ' ' } else { c }, href.clone()));
            }
            gap = ws;
        }
    }
    while chars.last().is_some_and(|&(c, _)| c <= ' ') {
        chars.pop();
    }
    let start = chars.iter().take_while(|&&(c, _)| c <= ' ').count();
    chars.drain(..start);
    chars
}

fn shrink(widths: &mut [usize], cols: usize) {
    let target = cols.saturating_sub(1 + 3 * widths.len()).max(widths.len());
    let natural = widths.iter().sum::<usize>();
    if natural <= target {
        return;
    }
    // Lower the tallest columns in one pass per height, in source order for ties.
    let mut low = 1;
    let mut high = widths.iter().copied().max().unwrap_or(1);
    while low < high {
        let level = low + (high - low).div_ceil(2);
        if widths.iter().map(|&w| w.min(level)).sum::<usize>() <= target {
            low = level;
        } else {
            high = level - 1;
        }
    }
    let mut spare = target - widths.iter().map(|&w| w.min(low)).sum::<usize>();
    for w in widths.iter_mut().rev() {
        if *w > low {
            *w = low + usize::from(spare > 0);
            spare = spare.saturating_sub(1);
        }
    }
}

fn table_border(widths: &[usize], cols: usize, kind: Border) -> Line {
    Line {
        runs: vec![run(truncate_columns(&border(widths, kind, true), cols))],
        block: Block::TableBorder,
        ..Line::default()
    }
}

fn markdown_table(nodes: &[Node], cols: usize) -> Vec<Line> {
    let rows: Vec<_> = nodes
        .iter()
        .filter(|n| matches!(n.kind, Kind::TableHead | Kind::TableRow))
        .collect();
    let ncols = rows.iter().map(|r| r.children.len()).max().unwrap_or(0);
    if ncols == 0 {
        return Vec::new();
    }
    let mut widths = vec![1; ncols];
    let data: Vec<_> = rows
        .iter()
        .map(|row| {
            row.children
                .iter()
                .enumerate()
                .map(|(i, node)| {
                    let cell = table_cell(node);
                    let text: String = cell.iter().map(|&(c, _)| c).collect();
                    widths[i] = widths[i].max(width(&text));
                    (text, cell)
                })
                .collect::<Vec<_>>()
        })
        .collect();
    shrink(&mut widths, cols);
    let mid = table_border(&widths, cols, Border::Middle);
    let mut out = vec![table_border(&widths, cols, Border::Top)];
    for (i, (node, row)) in rows.iter().zip(&data).enumerate() {
        let header = matches!(node.kind, Kind::TableHead);
        if header && i > 0 && !matches!(rows[i - 1].kind, Kind::TableHead) {
            out.push(mid.clone());
        }
        let mut cells = Vec::new();
        let mut height = 1;
        let mut x = 2;
        for (j, &w) in widths.iter().enumerate() {
            let (mut text, mut pairs) = ("", &[][..]);
            if let Some((s, chars)) = row.get(j) {
                text = s.as_str();
                pairs = chars.as_slice();
            }
            let mut cursor = 0;
            let wrapped: Vec<_> = word_wrap(text, w)
                .into_iter()
                .map(|text| {
                    let links = cell_links(&text, pairs, &mut cursor, x, cols, w);
                    (pad_right(&truncate_columns(&text, w), w), links)
                })
                .collect();
            height = height.max(wrapped.len());
            cells.push(wrapped);
            x += w + 3;
        }
        for y in 0..height {
            let mut body = String::from("│");
            let mut links = Vec::new();
            for (j, wrapped) in cells.iter().enumerate() {
                body.push(' ');
                if let Some((text, spans)) = wrapped.get(y) {
                    body.push_str(text);
                    links.extend_from_slice(spans);
                } else {
                    body.extend(std::iter::repeat_n(' ', widths[j]));
                }
                body.push_str(" │");
            }
            out.push(Line {
                runs: vec![run(truncate_columns(&body, cols))],
                block: if header {
                    Block::TableHead
                } else {
                    Block::TableBody
                },
                table_links: links,
                ..Line::default()
            });
        }
        if header {
            out.push(mid.clone());
        }
    }
    out.push(table_border(&widths, cols, Border::Bottom));
    out
}

fn cell_links(
    text: &str,
    chars: &[(char, Option<Arc<str>>)],
    cursor: &mut usize,
    offset: usize,
    cap: usize,
    cols: usize,
) -> Vec<LinkSpan> {
    let mut out = Vec::new();
    if offset >= cap || !chars.iter().any(|(_, u)| u.is_some()) {
        return out;
    }
    let mut byte = 0;
    for (i, g) in graphemes(text) {
        let mut url = None;
        for c in i.chars() {
            while *cursor < chars.len() && chars[*cursor].0 != c {
                *cursor += 1;
            }
            if *cursor < chars.len() {
                url = url.or(chars[*cursor].1.as_ref());
                *cursor += 1;
            }
        }
        let w = g
            .min(cols.saturating_sub(byte))
            .min(cap.saturating_sub(offset + byte));
        if w > 0
            && let Some(url) = url
        {
            append_span(&mut out, offset + byte, w, url);
        }
        byte += g;
    }
    out
}

/// Apply the answer-row theme roles to a layout line without painting a screen.
pub fn paint_answer(line: &Line) -> PaintRow {
    let mut row = PaintRow {
        base: ANSWER,
        overlays: Vec::new(),
        runs: Vec::new(),
    };
    let mut text_style = ANSWER;
    match line.block {
        Block::Heading(level) => {
            let role = match level {
                1 => "md-h1-fg",
                2 => "md-h2-fg",
                _ => "md-h3-fg",
            };
            row.base.fg = role;
            text_style = Style {
                bold: true,
                ..row.base
            };
        }
        Block::Quote => {
            row.base.fg = "dialog-hint";
            text_style = Style {
                italic: true,
                ..row.base
            };
        }
        Block::TableHead | Block::TableBody | Block::TableBorder => {
            row.base.fg = "code-border-fg";
            let s = line.text();
            let header = line.block == Block::TableHead;
            let mut offset = 0;
            if line.block == Block::TableBorder {
                row.runs.push((offset, StyledRun::new(s, row.base)));
            } else {
                for part in s.split_inclusive(['│', '┃']) {
                    let end = part
                        .ends_with(['│', '┃'])
                        .then(|| part.char_indices().next_back().expect("Nonempty part").0);
                    let text = &part[..end.unwrap_or(part.len())];
                    if !text.is_empty() {
                        row.runs.push((
                            offset,
                            StyledRun::new(
                                text,
                                Style {
                                    bold: header,
                                    ..ANSWER
                                },
                            ),
                        ));
                    }
                    offset += width(text);
                    if let Some(i) = end {
                        row.runs
                            .push((offset, StyledRun::new(&part[i..], row.base)));
                        offset += 1;
                    }
                }
            }
            return row;
        }
        Block::Code => {
            let code = match line.diff {
                Diff::Add => Style::new("code-success-fg", "code-ok-bg"),
                Diff::Delete => Style::new("code-error-fg", "code-err-bg"),
                _ => CODE,
            };
            if line.list_indent == 0 {
                row.base = code;
            } else {
                row.overlays.push((line.list_indent, code));
            }
            let line_text = line.text();
            let text = line_text.get(line.list_indent..).unwrap_or("");
            let mut offset = line.list_indent + 2;
            for run in ansi::styled_runs(text, code, CODE) {
                let w = width(&run.text);
                row.runs.push((offset, run));
                offset += w;
            }
            return row;
        }
        _ => (),
    }
    let mut s = String::new();
    for r in &line.runs {
        let flags = [
            (r.style.link, '\u{e118}', '\u{e119}'),
            (r.style.bold, '\u{e110}', '\u{e111}'),
            (r.style.italic, '\u{e112}', '\u{e113}'),
            (r.style.code, '\u{e116}', '\u{e117}'),
        ];
        for (active, on, _) in flags {
            if active {
                s.push(on);
            }
        }
        s.push_str(&r.text);
        for (active, _, off) in flags.into_iter().rev() {
            if active {
                s.push(off);
            }
        }
    }
    let mut offset = 0;
    for run in ansi::inline_runs(&s, text_style, CODE) {
        let w = width(&run.text);
        row.runs.push((offset, run));
        offset += w;
    }
    row
}
