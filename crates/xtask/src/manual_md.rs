//! Markdown to HTML for the manual.
//!
//! The output uses the HTML form of the CommonMark spec examples: one block per line,
//! `<hr />` and `<br />`, GFM tables with `align` attributes, and `<del>`.

use pulldown_cmark::{
    Alignment, CodeBlockKind, Event, HeadingLevel, LinkType, Options, Parser, Tag, TagEnd,
};

/// How the renderer treats raw HTML in the source.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum RawHtml {
    /// Copy raw HTML to the output.
    Keep,
    /// Escape raw HTML as text and mark links no-follow.
    Escape,
}

/// Escape text for HTML content and attribute values.
pub(crate) fn escape(text: &str, out: &mut String) {
    for c in text.chars() {
        match c {
            '&' => out.push_str("&amp;"),
            '<' => out.push_str("&lt;"),
            '>' => out.push_str("&gt;"),
            '"' => out.push_str("&quot;"),
            _ => out.push(c),
        }
    }
}

struct Writer {
    out: String,
    raw: RawHtml,
    table: Vec<Alignment>,
    cell: usize,
    in_head: bool,
    body_open: bool,
    // Alt text collects here while an image is open.
    alt: Option<String>,
    image: Option<(String, String)>,
}

impl Writer {
    fn line(&mut self) {
        if !self.out.is_empty() && !self.out.ends_with('\n') {
            self.out.push('\n');
        }
    }

    fn text(&mut self, text: &str) {
        if let Some(alt) = self.alt.as_mut() {
            alt.push_str(text);
        } else {
            escape(text, &mut self.out);
        }
    }

    fn raw_html(&mut self, html: &str) {
        match self.raw {
            RawHtml::Keep => self.out.push_str(html),
            RawHtml::Escape => escape(html, &mut self.out),
        }
    }

    fn attr(&mut self, name: &str, value: &str) {
        self.out.push(' ');
        self.out.push_str(name);
        self.out.push_str("=\"");
        escape(value, &mut self.out);
        self.out.push('"');
    }

    fn cell_open(&mut self) {
        let name = if self.in_head { "th" } else { "td" };
        self.out.push('<');
        self.out.push_str(name);
        match self.table.get(self.cell) {
            Some(Alignment::Left) => self.attr("align", "left"),
            Some(Alignment::Center) => self.attr("align", "center"),
            Some(Alignment::Right) => self.attr("align", "right"),
            _ => {}
        }
        self.out.push('>');
    }

    fn start(&mut self, tag: Tag<'_>) {
        if self.alt.is_some() {
            return;
        }
        match tag {
            Tag::Paragraph => {
                self.line();
                self.out.push_str("<p>");
            }
            Tag::Heading { level, .. } => {
                self.line();
                self.out.push_str(&format!("<h{}>", level_number(level)));
            }
            Tag::BlockQuote(_) => {
                self.line();
                self.out.push_str("<blockquote>");
                self.line();
            }
            Tag::CodeBlock(kind) => {
                self.line();
                self.out.push_str("<pre><code");
                if let CodeBlockKind::Fenced(info) = kind {
                    let language = info.split_whitespace().next().unwrap_or_default();
                    if !language.is_empty() {
                        self.attr("class", &format!("language-{language}"));
                    }
                }
                self.out.push('>');
            }
            Tag::HtmlBlock => self.line(),
            Tag::List(Some(start)) => {
                self.line();
                self.out.push_str("<ol");
                if start != 1 {
                    self.attr("start", &start.to_string());
                }
                self.out.push('>');
                self.line();
            }
            Tag::List(None) => {
                self.line();
                self.out.push_str("<ul>");
                self.line();
            }
            Tag::Item => self.out.push_str("<li>"),
            Tag::Table(alignments) => {
                self.table = alignments;
                self.body_open = false;
                self.line();
                self.out.push_str("<table>");
                self.line();
            }
            Tag::TableHead => {
                self.in_head = true;
                self.cell = 0;
                self.line();
                self.out.push_str("<thead>\n<tr>\n");
            }
            Tag::TableRow => {
                self.cell = 0;
                if !self.body_open {
                    self.body_open = true;
                    self.line();
                    self.out.push_str("<tbody>\n");
                }
                self.line();
                self.out.push_str("<tr>\n");
            }
            Tag::TableCell => self.cell_open(),
            Tag::Emphasis => self.out.push_str("<em>"),
            Tag::Strong => self.out.push_str("<strong>"),
            Tag::Strikethrough => self.out.push_str("<del>"),
            Tag::Link {
                link_type,
                dest_url,
                title,
                ..
            } => {
                self.out.push_str("<a");
                // Untrusted pages get no-follow links.
                if self.raw == RawHtml::Escape {
                    self.attr("rel", "nofollow");
                }
                if link_type == LinkType::Email {
                    self.attr("href", &format!("mailto:{dest_url}"));
                } else {
                    self.attr("href", &dest_url);
                }
                if !title.is_empty() {
                    self.attr("title", &title);
                }
                self.out.push('>');
            }
            Tag::Image {
                dest_url, title, ..
            } => {
                self.alt = Some(String::new());
                self.image = Some((dest_url.into_string(), title.into_string()));
            }
            _ => {}
        }
    }

    fn end(&mut self, tag: TagEnd) {
        if let TagEnd::Image = tag {
            let alt = self.alt.take().unwrap_or_default();
            let (src, title) = self.image.take().unwrap_or_default();
            self.out.push_str("<img");
            self.attr("src", &src);
            self.attr("alt", &alt);
            if !title.is_empty() {
                self.attr("title", &title);
            }
            self.out.push_str(" />");
            return;
        }
        if self.alt.is_some() {
            return;
        }
        match tag {
            TagEnd::Paragraph => {
                self.out.push_str("</p>");
                self.line();
            }
            TagEnd::Heading(level) => {
                self.out.push_str(&format!("</h{}>", level_number(level)));
                self.line();
            }
            TagEnd::BlockQuote(_) => {
                self.line();
                self.out.push_str("</blockquote>");
                self.line();
            }
            TagEnd::CodeBlock => {
                self.out.push_str("</code></pre>");
                self.line();
            }
            TagEnd::HtmlBlock => self.line(),
            TagEnd::List(ordered) => {
                self.line();
                self.out.push_str(if ordered { "</ol>" } else { "</ul>" });
                self.line();
            }
            TagEnd::Item => {
                self.out.push_str("</li>");
                self.line();
            }
            TagEnd::Table => {
                if self.body_open {
                    self.line();
                    self.out.push_str("</tbody>");
                }
                self.line();
                self.out.push_str("</table>");
                self.line();
            }
            TagEnd::TableHead => {
                self.in_head = false;
                self.line();
                self.out.push_str("</tr>\n</thead>\n");
            }
            TagEnd::TableRow => {
                self.line();
                self.out.push_str("</tr>\n");
            }
            TagEnd::TableCell => {
                self.out
                    .push_str(if self.in_head { "</th>\n" } else { "</td>\n" });
                self.cell = self.cell.saturating_add(1);
            }
            TagEnd::Emphasis => self.out.push_str("</em>"),
            TagEnd::Strong => self.out.push_str("</strong>"),
            TagEnd::Strikethrough => self.out.push_str("</del>"),
            TagEnd::Link => self.out.push_str("</a>"),
            _ => {}
        }
    }
}

fn level_number(level: HeadingLevel) -> u8 {
    match level {
        HeadingLevel::H1 => 1,
        HeadingLevel::H2 => 2,
        HeadingLevel::H3 => 3,
        HeadingLevel::H4 => 4,
        HeadingLevel::H5 => 5,
        HeadingLevel::H6 => 6,
    }
}

/// Render one Markdown document.
#[cfg(test)]
pub(crate) fn to_html(markdown: &str, raw: RawHtml) -> String {
    to_html_with(markdown, raw, &|dest| dest.to_owned())
}

/// Render one Markdown document. `link` maps each link destination.
pub(crate) fn to_html_with(markdown: &str, raw: RawHtml, link: &dyn Fn(&str) -> String) -> String {
    let options = Options::ENABLE_TABLES | Options::ENABLE_STRIKETHROUGH;
    let mut writer = Writer {
        out: String::with_capacity(markdown.len().saturating_mul(2)),
        raw,
        table: Vec::new(),
        cell: 0,
        in_head: false,
        body_open: false,
        alt: None,
        image: None,
    };
    for event in Parser::new_ext(markdown, options) {
        match event {
            Event::Start(Tag::Link {
                link_type,
                dest_url,
                title,
                id,
            }) => writer.start(Tag::Link {
                link_type,
                dest_url: link(&dest_url).into(),
                title,
                id,
            }),
            Event::Start(tag) => writer.start(tag),
            Event::End(tag) => writer.end(tag),
            Event::Text(text) => writer.text(&text),
            Event::Code(code) => {
                if let Some(alt) = writer.alt.as_mut() {
                    alt.push_str(&code);
                } else {
                    writer.out.push_str("<code>");
                    escape(&code, &mut writer.out);
                    writer.out.push_str("</code>");
                }
            }
            Event::Html(html) | Event::InlineHtml(html) => {
                if writer.alt.is_none() {
                    writer.raw_html(&html);
                }
            }
            Event::SoftBreak => writer.text("\n"),
            Event::HardBreak => {
                if writer.alt.is_some() {
                    writer.text("\n");
                } else {
                    writer.out.push_str("<br />");
                    writer.line();
                }
            }
            Event::Rule => {
                writer.line();
                writer.out.push_str("<hr />");
                writer.line();
            }
            _ => {}
        }
    }
    writer.out
}

/// Map each link destination in the Markdown source and keep all other text.
/// A destination that the map does not change stays as the author wrote it.
pub(crate) fn rewrite_links(markdown: &str, link: &dyn Fn(&str) -> String) -> String {
    let options = Options::ENABLE_TABLES | Options::ENABLE_STRIKETHROUGH;
    let parser = Parser::new_ext(markdown, options);
    let mut edits: Vec<(usize, usize, String)> = Vec::new();
    let mut add = |start: usize, span: &str, dest: &str| {
        let next = link(dest);
        if next == dest || dest.is_empty() {
            return;
        }
        let from = span.rfind("](").map_or(0, |at| at.saturating_add(2));
        if let Some(at) = span.get(from..).and_then(|tail| tail.find(dest)) {
            let begin = start.saturating_add(from).saturating_add(at);
            edits.push((begin, begin.saturating_add(dest.len()), next));
        }
    };
    let mut parser = parser.into_offset_iter();
    for (event, range) in parser.by_ref() {
        if let Event::Start(Tag::Link {
            link_type: LinkType::Inline,
            dest_url,
            ..
        }) = event
        {
            add(
                range.start,
                markdown.get(range).unwrap_or_default(),
                &dest_url,
            );
        }
    }
    for (_, definition) in parser.reference_definitions().iter() {
        let span = definition.span.clone();
        let start = span.start;
        let text = markdown.get(span).unwrap_or_default();
        let next = link(&definition.dest);
        if next != definition.dest.as_ref()
            && let Some(close) = text.find("]:")
            && let Some(at) = text
                .get(close..)
                .and_then(|tail| tail.find(definition.dest.as_ref()))
        {
            let begin = start.saturating_add(close).saturating_add(at);
            edits.push((begin, begin.saturating_add(definition.dest.len()), next));
        }
    }
    edits.sort_by_key(|edit| edit.0);
    let mut out = String::with_capacity(markdown.len());
    let mut last = 0;
    for (begin, end, next) in edits {
        if begin < last {
            continue;
        }
        out.push_str(markdown.get(last..begin).unwrap_or_default());
        out.push_str(&next);
        last = end;
    }
    out.push_str(markdown.get(last..).unwrap_or_default());
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn rewrites_only_link_destinations_in_markdown() {
        let map = |dest: &str| match dest {
            "a.md" => "runtime.x.a.md".to_owned(),
            other => other.to_owned(),
        };
        assert_eq!(
            rewrite_links(
                "See [a](a.md) and [*a*](a.md \"t\"), [r][1], [w](https://a.md).\n\n[1]: a.md\n",
                &map
            ),
            "See [a](runtime.x.a.md) and [*a*](runtime.x.a.md \"t\"), [r][1], [w](https://a.md).\n\n[1]: runtime.x.a.md\n"
        );
    }

    #[test]
    fn renders_blocks_in_the_reference_form() {
        let html = to_html(
            "# Title\n\nA *b* `c` & \"d\".\n\n- one\n- two\n\n```bash\necho <x>\n```\n\n---\n",
            RawHtml::Keep,
        );
        assert_eq!(
            html,
            "<h1>Title</h1>\n<p>A <em>b</em> <code>c</code> &amp; &quot;d&quot;.</p>\n\
             <ul>\n<li>one</li>\n<li>two</li>\n</ul>\n\
             <pre><code class=\"language-bash\">echo &lt;x&gt;\n</code></pre>\n<hr />\n"
        );
    }

    #[test]
    fn renders_tables_with_alignment() {
        let html = to_html("| a | b |\n|:--|--:|\n| 1 | 2 |\n", RawHtml::Keep);
        assert_eq!(
            html,
            "<table>\n<thead>\n<tr>\n<th align=\"left\">a</th>\n<th align=\"right\">b</th>\n\
             </tr>\n</thead>\n<tbody>\n<tr>\n<td align=\"left\">1</td>\n<td align=\"right\">2</td>\n\
             </tr>\n</tbody>\n</table>\n"
        );
    }

    #[test]
    fn loose_items_and_raw_html() {
        let html = to_html("- a\n\n- b\n\n<div>x</div>\n", RawHtml::Escape);
        assert_eq!(
            html,
            "<ul>\n<li>\n<p>a</p>\n</li>\n<li>\n<p>b</p>\n</li>\n</ul>\n&lt;div&gt;x&lt;/div&gt;\n"
        );
    }
}
