use pulldown_cmark::{CodeBlockKind, Event, Options, Parser, Tag};
use std::borrow::Cow;

#[derive(Debug, Default)]
pub(super) struct Node {
    pub kind: Kind,
    pub children: Vec<Node>,
}

#[derive(Debug, Default)]
pub(super) enum Kind {
    #[default]
    Container,
    Paragraph,
    HtmlBlock,
    Heading(u8),
    Quote,
    CodeFence {
        language: String,
        open: bool,
    },
    List(Option<u64>),
    Item,
    Table,
    TableHead,
    TableRow,
    TableCell,
    Emphasis,
    LiteralTilde,
    Strong,
    Link(String),
    Image(String),
    Text(String),
    Literal(String),
    Code(String),
    Break,
    SoftSpace,
}

impl Node {
    fn new(kind: Kind) -> Self {
        Self {
            kind,
            children: Vec::new(),
        }
    }

    fn push(&mut self, node: Self) {
        if let Kind::Text(s) = &node.kind
            && let Some(Self {
                kind: Kind::Text(prev),
                ..
            }) = self.children.last_mut()
        {
            prev.push_str(s);
        } else {
            self.children.push(node);
        }
    }
}

fn delimiter_row(line: &str) -> bool {
    let t = line.trim_matches(|c| c <= '\u{20}');
    t.contains('-') && t.contains('|') && t.bytes().all(|c| matches!(c, b' ' | b'-' | b':' | b'|'))
}

fn prepare(text: &str, soft_is_hard: bool) -> Cow<'_, str> {
    if soft_is_hard {
        return Cow::Borrowed(text);
    }
    let lines: Vec<_> = text.lines().collect();
    let mut out = Vec::with_capacity(lines.len());
    for (i, &line) in lines.iter().enumerate() {
        if i >= 2
            && delimiter_row(line)
            && lines[i - 1].contains('|')
            && !lines[i - 2].trim().is_empty()
        {
            let header = out.pop().expect("Table header");
            out.push("");
            out.push(header);
        }
        out.push(line);
    }
    while out.last() == Some(&"") {
        out.pop();
    }
    Cow::Owned(out.join("\n"))
}

fn marker(text: &str) -> Option<(u8, usize)> {
    let line = text.trim_start_matches([' ', '\t', '>']);
    let ch = *line.as_bytes().first()?;
    if !matches!(ch, b'`' | b'~') {
        return None;
    }
    let n = line.bytes().take_while(|&b| b == ch).count();
    (n >= 3).then_some((ch, n))
}

fn still_open(source: &str) -> bool {
    let Some((ch, n)) = marker(source) else {
        return false;
    };
    !source.lines().skip(1).any(|s| {
        let t = s.trim_start_matches([' ', '\t', '>']);
        let count = t.bytes().take_while(|&b| b == ch).count();
        count >= n && t[count..].trim().is_empty()
    })
}

fn tag_kind(tag: Tag<'_>, source: &str) -> Kind {
    match tag {
        Tag::Paragraph => Kind::Paragraph,
        Tag::Heading { level, .. } => Kind::Heading(level as u8),
        Tag::BlockQuote(_) => Kind::Quote,
        Tag::CodeBlock(CodeBlockKind::Fenced(language)) => Kind::CodeFence {
            language: language.into_string(),
            open: still_open(source),
        },
        Tag::CodeBlock(CodeBlockKind::Indented) => Kind::CodeFence {
            language: String::new(),
            open: false,
        },
        Tag::List(n) => Kind::List(n),
        Tag::Item => Kind::Item,
        Tag::Table(_) => Kind::Table,
        Tag::TableHead => Kind::TableHead,
        Tag::TableRow => Kind::TableRow,
        Tag::TableCell => Kind::TableCell,
        Tag::Emphasis => Kind::Emphasis,
        Tag::Strikethrough if source.starts_with("~~") => Kind::Emphasis,
        Tag::Strikethrough => Kind::LiteralTilde,
        Tag::Strong => Kind::Strong,
        Tag::Link {
            link_type: pulldown_cmark::LinkType::Email,
            dest_url,
            ..
        } => Kind::Link(format!("mailto:{dest_url}")),
        Tag::Link { dest_url, .. } => Kind::Link(dest_url.into_string()),
        Tag::Image {
            dest_url, title, ..
        } => Kind::Image(if title.is_empty() {
            dest_url.into_string()
        } else {
            title.into_string()
        }),
        Tag::HtmlBlock => Kind::HtmlBlock,
        _ => Kind::Container,
    }
}

fn ascii_space(c: char) -> bool {
    c.is_ascii_whitespace() || c == '\u{b}'
}

fn collapse_html(text: &str) -> String {
    let mut out = String::new();
    let mut start = 0;
    for (i, c) in text.char_indices() {
        if c != '\n' || i < start {
            continue;
        }
        out.push_str(text[start..i].trim_end_matches(ascii_space));
        out.push(' ');
        start = text.len() - text[i + 1..].trim_start_matches(ascii_space).len();
    }
    out.push_str(&text[start..]);
    out
}

pub(super) fn tree(text: &str, soft_is_hard: bool) -> Node {
    let input = prepare(text, soft_is_hard);
    let mut stack = vec![Node::default()];
    let parser = Parser::new_ext(
        &input,
        Options::ENABLE_TABLES | Options::ENABLE_STRIKETHROUGH,
    );
    for (event, range) in parser.into_offset_iter() {
        let kind = match event {
            Event::Start(tag) => {
                stack.push(Node::new(tag_kind(tag, &input[range])));
                continue;
            }
            Event::End(_) => {
                let mut node = stack.pop().expect("A balanced Markdown node");
                if matches!(node.kind, Kind::HtmlBlock) {
                    let html: String = node
                        .children
                        .into_iter()
                        .filter_map(|ch| {
                            if let Kind::Text(s) = ch.kind {
                                Some(s)
                            } else {
                                None
                            }
                        })
                        .collect();
                    let trimmed = html.trim();
                    if trimmed.starts_with("<!--") && trimmed.ends_with("-->") {
                        continue;
                    }
                    let text = collapse_html(html.trim_end_matches('\n'));
                    node = Node {
                        kind: Kind::Paragraph,
                        children: vec![Node::new(Kind::Literal(text))],
                    };
                }
                stack.last_mut().expect("Root node exists").push(node);
                continue;
            }
            Event::Text(s) => Kind::Text(s.into_string()),
            Event::InlineHtml(s) => Kind::Literal(s.into_string()),
            Event::Html(s) => Kind::Text(s.into_string()),
            Event::Code(s) => Kind::Code(s.into_string()),
            Event::HardBreak => Kind::Break,
            Event::SoftBreak if soft_is_hard => Kind::Break,
            Event::SoftBreak => Kind::SoftSpace,
            Event::Rule => Kind::Paragraph,
            _ => continue,
        };
        stack
            .last_mut()
            .expect("Root node exists")
            .push(Node::new(kind));
    }
    stack.pop().expect("Root node exists")
}
