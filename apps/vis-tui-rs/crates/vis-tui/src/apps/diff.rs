//! The diff and comment row projection. This module does not paint cells.

use regex::Regex;
use serde_json::Value;
use std::{
    collections::{BTreeMap, BTreeSet},
    ops::Range,
    sync::LazyLock,
};
use vis_tui_width::{fold_columns, width};

use super::model::{Anchor, Side, Target, find_node, flag, items, receipt_text, text};

static HUNK: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r"^@@ -(\d+)(?:,\d+)? \+(\d+)(?:,\d+)? @@").unwrap());
static PAIR: LazyLock<[Regex; 3]> = LazyLock::new(|| {
    [
        r#"^("(?:\\.|[^"])*") (.*)$"#,
        r#"^(.*?) ("(?:\\.|[^"])*")$"#,
        r"^(a/.*?) (b/.*)$",
    ]
    .map(|s| Regex::new(s).unwrap())
});
static TEST_FILE: LazyLock<Regex> = LazyLock::new(|| {
    Regex::new(
    r"(?i)(?:^|/)(?:tests?|__tests__|specs?)(?:/|$)|(?:^|/)(?:test_[^/]+|[^/]+(?:[._-](?:test|spec))\.[^/]+)$"
).unwrap()
});

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Kind {
    #[default]
    Meta,
    File,
    FileItem,
    Hunk,
    Add,
    Del,
    Context,
    Split,
    Title,
    Empty,
    Preview,
    Thread,
    Discussion,
    MessageHead,
    Message,
    DraftHead,
    Draft,
    ThreadEmpty,
    ReceiptsHead,
    Receipt,
    Gap,
    Node,
}
impl Kind {
    pub fn code(self) -> bool {
        matches!(self, Self::Add | Self::Del | Self::Context)
    }
    pub fn change(self) -> bool {
        matches!(self, Self::Add | Self::Del)
    }
    pub fn thread(self) -> bool {
        matches!(
            self,
            Self::Thread
                | Self::MessageHead
                | Self::Message
                | Self::DraftHead
                | Self::Draft
                | Self::ThreadEmpty
        )
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum FileStatus {
    Added,
    Deleted,
    Renamed,
    #[default]
    Modified,
}
impl FileStatus {
    fn prefix(self) -> char {
        match self {
            Self::Added => 'A',
            Self::Deleted => 'D',
            Self::Renamed => 'R',
            Self::Modified => 'M',
        }
    }
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Row {
    pub kind: Kind,
    pub text: String,
    pub path: String,
    pub old_path: String,
    pub node_id: String,
    pub thread_id: Option<String>,
    pub anchor: Option<Anchor>,
    pub old: Option<u64>,
    pub new: Option<u64>,
    pub status: FileStatus,
    pub binary: bool,
    pub counts: (usize, usize),
    pub gap: u64,
    pub trailing: bool,
    pub folded: bool,
    pub selectable: bool,
    pub number_width: usize,
    pub mark: Option<Range<usize>>,
    pub side: Option<Side>,
    pub split: Option<Box<Split>>,
    pub wrapped: bool,
    pub source_text: Option<String>,
    pub preview: Option<Value>,
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Split {
    pub old: Option<Row>,
    pub new: Option<Row>,
    pub half: usize,
}

impl Row {
    pub fn new(kind: Kind, text: impl Into<String>) -> Self {
        Self {
            kind,
            text: text.into(),
            ..Self::default()
        }
    }
    pub fn chosen_side(&self, side: Side) -> Option<&Self> {
        self.split.as_ref().map_or(Some(self), |split| match side {
            Side::Old => split.old.as_ref(),
            Side::New => split.new.as_ref(),
        })
    }
    pub fn count_label(&self) -> Option<String> {
        if self.binary || !matches!(self.kind, Kind::File | Kind::FileItem) {
            return None;
        }
        let (add, del) = self.counts;
        Some(if del > 0 || add == 0 {
            format!("-{del} +{add}")
        } else {
            format!("+{add}")
        })
    }
    pub fn file_title(&self, max: usize) -> String {
        use vis_tui_width::ellipsize;
        let start = self.status.prefix();
        let simple = format!("{start} {}", self.path);
        if self.status == FileStatus::Renamed {
            let full = format!("R {} → {}", self.old_path, self.path);
            if width(&full) <= max {
                return full;
            }
            let room = max.saturating_sub(5 + width(&self.path));
            if room >= 4 {
                return format!("R {} → {}", ellipsize(&self.old_path, room), self.path);
            }
        }
        ellipsize(&simple, max).into_owned()
    }
    pub fn parts(&self) -> (String, String) {
        let n = self.number_width.max(1);
        let num = |value: Option<u64>| {
            format!("{:>n$}", value.map_or_else(String::new, |v| v.to_string()))
        };
        let rail = "    │ ";
        let plain = || self.text.clone();
        match self.kind {
            Kind::Add | Kind::Del | Kind::Context => {
                let sign = match self.kind {
                    Kind::Add => '+',
                    Kind::Del => '-',
                    _ => ' ',
                };
                let gutter = match self.side {
                    Some(Side::Old) => format!("{} {sign} ", num(self.old)),
                    Some(Side::New) => format!("{} {sign} ", num(self.new)),
                    None => format!("{} {} {sign} ", num(self.old), num(self.new)),
                };
                (gutter, plain())
            }
            Kind::File | Kind::FileItem => {
                let gutter = if self.kind == Kind::FileItem {
                    "  "
                } else if self.folded {
                    "▸ "
                } else {
                    "▾ "
                };
                (gutter.into(), self.file_title(usize::MAX))
            }
            Kind::Thread => (rail.into(), format!("Thread · {}", self.text)),
            Kind::MessageHead | Kind::DraftHead | Kind::ThreadEmpty => (rail.into(), plain()),
            Kind::Message | Kind::Draft => (format!("{rail}  "), plain()),
            Kind::Hunk => (
                String::new(),
                if self.trailing {
                    "⋯ More unchanged context may be available".into()
                } else if self.gap == 0 {
                    "⋯".into()
                } else {
                    format!(
                        "⋯ {} unmodified line{}",
                        self.gap,
                        if self.gap == 1 { "" } else { "s" }
                    )
                },
            ),
            _ => (String::new(), plain()),
        }
    }
}

fn path(token: &str) -> Option<String> {
    let token = token.split('\t').next().unwrap_or_default();
    let token = if let Some(inner) = token.strip_prefix('"').and_then(|s| s.strip_suffix('"')) {
        let mut bytes = inner.bytes().peekable();
        let mut out = Vec::new();
        while let Some(b) = bytes.next() {
            if b != b'\\' {
                out.push(b);
                continue;
            }
            match bytes.next() {
                Some(c @ b'0'..=b'7') => {
                    let mut n = c - b'0';
                    for _ in 0..2 {
                        if let Some(b'0'..=b'7') = bytes.peek() {
                            n = n.wrapping_mul(8).wrapping_add(bytes.next().unwrap() - b'0');
                        } else {
                            break;
                        }
                    }
                    out.push(n);
                }
                Some(c) => match c {
                    b'n' => out.push(b'\n'),
                    b't' => out.push(b'\t'),
                    b'r' => out.push(b'\r'),
                    b'b' => out.push(8),
                    b'f' => out.push(12),
                    b'v' => out.push(11),
                    b'\\' | b'"' => out.push(c),
                    _ => out.extend([b'\\', c]),
                },
                None => out.push(b'\\'),
            }
        }
        String::from_utf8_lossy(&out).into_owned()
    } else {
        token.into()
    };
    if token == "/dev/null" {
        None
    } else {
        Some(
            token
                .strip_prefix("a/")
                .or_else(|| token.strip_prefix("b/"))
                .unwrap_or(&token)
                .into(),
        )
    }
}

fn status(old: Option<&str>, new: Option<&str>) -> FileStatus {
    match (old, new) {
        (None, _) => FileStatus::Added,
        (_, None) => FileStatus::Deleted,
        (Some(old), Some(new)) if old != new => FileStatus::Renamed,
        _ => FileStatus::Modified,
    }
}

fn plain(lines: &[&str]) -> Vec<Row> {
    let (mut current, mut prior, mut old, mut new) = (None, None, 0u64, 0u64);
    let mut out = Vec::new();
    for &line in lines {
        if let Some(token) = line.strip_prefix("--- ") {
            prior = path(token);
        } else if let Some(token) = line.strip_prefix("+++ ") {
            let next = path(token);
            let file = next
                .as_deref()
                .or(prior.as_deref())
                .unwrap_or("file")
                .to_owned();
            out.push(Row {
                kind: Kind::File,
                text: file.clone(),
                path: file.clone(),
                old_path: prior.clone().unwrap_or_default(),
                status: status(prior.as_deref(), next.as_deref()),
                ..Row::default()
            });
            current = Some(file);
        } else if line.starts_with("@@") {
            if let Some(c) = HUNK.captures(line) {
                old = c[1].parse().unwrap_or(old);
                new = c[2].parse().unwrap_or(new);
            }
            out.push(Row {
                kind: Kind::Hunk,
                text: line.into(),
                path: current.clone().unwrap_or_default(),
                gap: old,
                ..Row::default()
            });
        } else {
            let kind = match (current.as_ref(), line.as_bytes().first()) {
                (Some(_), Some(b'+')) => Kind::Add,
                (Some(_), Some(b'-')) => Kind::Del,
                (Some(_), Some(b' ') | None) => Kind::Context,
                _ => Kind::Meta,
            };
            if kind.code() {
                let file = current.as_deref().unwrap_or_default();
                out.push(Row {
                    kind,
                    text: line.get(1..).unwrap_or_default().into(),
                    path: file.into(),
                    old: (kind != Kind::Add).then_some(old),
                    new: (kind != Kind::Del).then_some(new),
                    anchor: Some(Anchor {
                        path: file.into(),
                        side: if kind == Kind::Del {
                            Side::Old
                        } else {
                            Side::New
                        },
                        line: if kind == Kind::Del { old } else { new },
                    }),
                    ..Row::default()
                });
                if kind != Kind::Add {
                    old = old.saturating_add(1);
                }
                if kind != Kind::Del {
                    new = new.saturating_add(1);
                }
            } else if !line.trim().is_empty() && !line.starts_with("index ") {
                out.push(Row::new(Kind::Meta, line));
            }
        }
    }
    out
}

pub fn parse_patch(patch: &str) -> Vec<Row> {
    let lines: Vec<_> = patch.lines().collect();
    let mut chunks = lines
        .split_inclusive(|_| false)
        .flat_map(|lines| {
            let mut starts: Vec<_> = lines
                .iter()
                .enumerate()
                .filter_map(|(i, s)| s.starts_with("diff --git ").then_some(i))
                .collect();
            starts.push(lines.len());
            starts
                .windows(2)
                .map(|w| &lines[w[0]..w[1]])
                .collect::<Vec<_>>()
        })
        .peekable();
    if chunks.peek().is_none() {
        return plain(&lines);
    }
    let mut out = Vec::new();
    for chunk in chunks {
        let paths = PAIR.iter().find_map(|r| r.captures(&chunk[0][11..]));
        let (before, after) = paths.map_or((None, None), |m| (path(&m[1]), path(&m[2])));
        let kind = if chunk.iter().any(|s| s.starts_with("new file mode ")) {
            FileStatus::Added
        } else if chunk.iter().any(|s| s.starts_with("deleted file mode ")) {
            FileStatus::Deleted
        } else if before != after {
            FileStatus::Renamed
        } else {
            FileStatus::Modified
        };
        let file = after.unwrap_or_default();
        out.push(Row {
            kind: Kind::File,
            text: file.clone(),
            path: file,
            old_path: before.unwrap_or_default(),
            status: kind,
            binary: chunk
                .iter()
                .any(|s| s.starts_with("Binary files ") || *s == "GIT binary patch"),
            ..Row::default()
        });
        out.extend(
            plain(&chunk[1..])
                .into_iter()
                .filter(|row| !matches!(row.kind, Kind::Meta | Kind::File)),
        );
    }
    out
}

/// The ranges count UTF-16 units, as in the reference editor.
pub fn word_span(a: &str, b: &str) -> Option<(Range<usize>, Range<usize>)> {
    let a: Vec<_> = a.encode_utf16().collect();
    let b: Vec<_> = b.encode_utf16().collect();
    if a == b {
        return None;
    }
    let pre = a.iter().zip(&b).take_while(|(a, b)| a == b).count();
    let suf = a[pre..]
        .iter()
        .rev()
        .zip(b[pre..].iter().rev())
        .take_while(|(a, b)| a == b)
        .count();
    let word = |c| char::from_u32(u32::from(c)).is_some_and(|c| c.is_alphanumeric() || c == '_');
    let widen = |s: &[u16]| {
        let mut from = pre;
        let mut to = s.len() - suf;
        while from > 0 && word(s[from - 1]) {
            from -= 1;
        }
        while to < s.len() && to > 0 && word(s[to - 1]) && word(s[to]) {
            to += 1;
        }
        from..to
    };
    let x = widen(&a);
    let y = widen(&b);
    (x != (0..a.len()) && y != (0..b.len())).then_some((x, y))
}

pub fn diff_shape(rows: &mut [Row]) {
    let mut map: BTreeMap<String, (usize, usize, u64)> = BTreeMap::new();
    for row in rows.iter() {
        let fields = map.entry(row.path.clone()).or_default();
        fields.0 += usize::from(row.kind == Kind::Add);
        fields.1 += usize::from(row.kind == Kind::Del);
        fields.2 = fields
            .2
            .max(row.old.unwrap_or_default())
            .max(row.new.unwrap_or_default());
    }
    let mut old_end = 0;
    for row in rows.iter_mut() {
        match row.kind {
            Kind::File => {
                let (a, d, _) = map[&row.path];
                row.counts = (a, d);
                old_end = 0;
            }
            Kind::Hunk => {
                row.gap = row.gap.saturating_sub(old_end + 1);
            }
            k if k.code() => {
                let (_, _, largest) = map[&row.path];
                row.number_width = largest.to_string().len();
                if let Some(old) = row.old {
                    old_end = old;
                }
            }
            _ => {}
        }
    }
    let mut start = 0;
    while start < rows.len() {
        let (middle, end) = changes(rows, start);
        for (d, a) in (start..middle).zip(middle..end) {
            if let Some((dm, am)) = word_span(&rows[d].text, &rows[a].text) {
                rows[d].mark = Some(dm);
                rows[a].mark = Some(am);
            }
        }
        start = end.max(start + 1);
    }
}

fn changes(rows: &[Row], start: usize) -> (usize, usize) {
    let middle = start
        + rows[start..]
            .iter()
            .take_while(|r| r.kind == Kind::Del)
            .count();
    let end = middle
        + rows[middle..]
            .iter()
            .take_while(|r| r.kind == Kind::Add)
            .count();
    (middle, end)
}

pub const SPLIT_MIN: usize = 100;
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Options {
    pub folded: BTreeSet<String>,
    pub unified: bool,
    pub wrap: bool,
    pub file_list: bool,
    pub hide_tests: bool,
    pub hide_whitespace: bool,
}
impl Default for Options {
    fn default() -> Self {
        Self {
            folded: BTreeSet::new(),
            unified: true,
            wrap: true,
            file_list: false,
            hide_tests: false,
            hide_whitespace: false,
        }
    }
}

fn without_space(rows: &[Row], kind: Kind) -> Vec<String> {
    rows.iter()
        .filter(|r| r.kind == kind)
        .map(|r| {
            r.text
                .chars()
                .filter(|c| !c.is_ascii_whitespace())
                .collect::<String>()
        })
        .filter(|s| !s.is_empty())
        .collect()
}
fn test_file(path: &str) -> bool {
    TEST_FILE.is_match(path)
}

fn filtered_patch(patch: &str, opts: &Options) -> Vec<Row> {
    let mut raw = parse_patch(patch);
    if opts.hide_tests {
        raw.retain(|row| !test_file(&row.path));
    }
    if opts.hide_whitespace {
        raw = raw
            .chunk_by(|a, b| a.kind.change() == b.kind.change())
            .filter(|group| {
                !group[0].kind.change()
                    || without_space(group, Kind::Add) != without_space(group, Kind::Del)
            })
            .flatten()
            .cloned()
            .collect();
    }
    diff_shape(&mut raw);
    let mut lines = Vec::new();
    for group in raw.chunk_by(|a, b| a.path == b.path) {
        lines.extend(
            group
                .iter()
                .filter(|r| r.kind != Kind::Hunk || r.gap > 0)
                .cloned(),
        );
        let first = &group[0];
        if !matches!(first.status, FileStatus::Added | FileStatus::Deleted)
            && group.iter().any(|r| r.anchor.is_some())
        {
            lines.push(Row {
                kind: Kind::Hunk,
                path: first.path.clone(),
                trailing: true,
                ..Row::default()
            });
        }
    }
    lines
}

fn author(msg: &Value) -> &str {
    let author = &msg["author"];
    match text(author, "name") {
        "" => match text(author, "kind") {
            "human" => "You",
            "agent" => "Agent",
            "extension" => "Extension",
            _ => "Unknown",
        },
        name => name,
    }
}

fn thread_wrap(s: &str, columns: usize) -> Vec<String> {
    let columns = columns.max(8);
    let mut out = Vec::new();
    for line in s.split('\n') {
        let mut left = line;
        if left.trim().is_empty() {
            out.push(String::new());
            continue;
        }
        loop {
            let Some((end, _)) = left.char_indices().nth(columns) else {
                out.push(left.into());
                break;
            };
            let cut = left[..end].rfind(' ').filter(|&i| i > 0).unwrap_or(end);
            out.push(left[..cut].into());
            left = left[cut..].trim_start();
        }
    }
    out
}

pub fn thread_rows(node_id: &str, thread: &Value, cols: usize) -> Vec<Row> {
    let anchor = serde_json::from_value(thread["anchor"].clone()).ok();
    let row = |kind, s: &str| Row {
        kind,
        text: s.into(),
        node_id: node_id.into(),
        anchor: anchor.clone(),
        thread_id: thread["id"].as_str().map(str::to_owned),
        selectable: kind == Kind::Thread,
        ..Row::default()
    };
    let messages = items(thread, "messages");
    let draft = thread["draft"].as_str();
    let mut out = vec![row(
        Kind::Thread,
        &format!(
            "{} message{}{}",
            messages.len(),
            if messages.len() == 1 { "" } else { "s" },
            if draft.is_some() { " · draft" } else { "" }
        ),
    )];
    if messages.is_empty() && draft.is_none() {
        out.push(row(Kind::ThreadEmpty, "No messages yet"));
    }
    let room = cols.saturating_sub(8);
    for msg in messages {
        out.push(row(Kind::MessageHead, author(msg)));
        out.extend(
            thread_wrap(text(msg, "body"), room)
                .iter()
                .map(|line| row(Kind::Message, line)),
        );
    }
    if let Some(draft) = draft {
        if draft.trim().is_empty() {
            out.push(row(
                Kind::DraftHead,
                "Draft: attach messages without a note",
            ));
        } else {
            out.push(row(Kind::DraftHead, "Draft (saved, not sent)"));
            out.extend(
                thread_wrap(draft, room)
                    .iter()
                    .map(|line| row(Kind::Draft, line)),
            );
        }
    }
    if flag(thread, "is_resolved") {
        out.push(row(Kind::ThreadEmpty, "Resolved"));
    }
    out
}

fn split_row(mut old: Option<Row>, mut new: Option<Row>, half: usize) -> Row {
    if let Some(old) = old.as_mut() {
        old.side = Some(Side::Old);
    }
    if let Some(new) = new.as_mut() {
        new.side = Some(Side::New);
    }
    let base = new.as_ref().or(old.as_ref()).expect("split side");
    Row {
        kind: Kind::Split,
        path: base.path.clone(),
        node_id: base.node_id.clone(),
        anchor: base.anchor.clone(),
        selectable: base.selectable,
        split: Some(Box::new(Split { old, new, half })),
        ..Row::default()
    }
}

fn split_rows(rows: Vec<Row>, half: usize) -> Vec<Row> {
    let mut out = Vec::new();
    let mut i = 0;
    while let Some(row) = rows.get(i) {
        match row.kind {
            Kind::Context => {
                out.push(split_row(Some(row.clone()), Some(row.clone()), half));
                i += 1;
            }
            Kind::Add | Kind::Del => {
                let (middle, end) = changes(&rows, i);
                let (old, new) = (&rows[i..middle], &rows[middle..end]);
                for j in 0..old.len().max(new.len()) {
                    out.push(split_row(old.get(j).cloned(), new.get(j).cloned(), half));
                }
                i = end;
            }
            _ => {
                out.push(row.clone());
                i += 1;
            }
        }
    }
    out
}

fn wrap_code(row: Row, columns: usize) -> Vec<Row> {
    let room = columns.saturating_sub(width(&row.parts().0)).max(1);
    if width(&row.text) <= room {
        return vec![row];
    }
    let chunks = fold_columns(&row.text, room);
    chunks
        .iter()
        .enumerate()
        .map(|(i, chunk)| {
            let mut part = row.clone();
            part.text = chunk.to_string();
            if i == 0 {
                let len = chunk.encode_utf16().count();
                part.mark = row
                    .mark
                    .clone()
                    .and_then(|r| (r.start < len).then(|| r.start..r.end.min(len)));
                part.source_text = Some(row.text.clone());
            } else {
                part.wrapped = true;
                part.selectable = false;
                part.anchor = None;
                part.mark = None;
                part.old = None;
                part.new = None;
            }
            part
        })
        .collect()
}

fn wrap_rows(rows: Vec<Row>, cols: usize) -> Vec<Row> {
    let mut out = Vec::new();
    for mut row in rows {
        if row.kind.code() {
            out.extend(wrap_code(row, cols));
        } else if let Some(split) = row.split.take() {
            let Split { old, new, half } = *split;
            let old = old.map_or_else(Vec::new, |r| wrap_code(r, half));
            let new = new.map_or_else(Vec::new, |r| wrap_code(r, half));
            for i in 0..old.len().max(new.len()) {
                let mut part = split_row(old.get(i).cloned(), new.get(i).cloned(), half);
                if i > 0 {
                    part.wrapped = true;
                    part.anchor = None;
                    part.selectable = false;
                }
                out.push(part);
            }
        } else {
            out.push(row);
        }
    }
    out
}

pub fn layout_diff(node: &Value, cols: usize, opts: &Options) -> Vec<Row> {
    let id = text(node, "id");
    let lines = filtered_patch(text(node, "patch"), opts);
    let label = node["label"].as_str().unwrap_or("Changes");
    let rev = match (node["old_revision"].as_str(), node["new_revision"].as_str()) {
        (Some(a), Some(b)) => format!("  {a} → {b}"),
        (None, Some(b)) => format!("  {b}"),
        (Some(a), None) => format!("  from {a}"),
        _ => String::new(),
    };
    let mut rows = vec![Row {
        kind: Kind::Title,
        text: format!("{label}{rev}"),
        node_id: id.into(),
        ..Row::default()
    }];
    let files: Vec<_> = lines.iter().filter(|r| r.kind == Kind::File).collect();
    if files.is_empty() {
        rows.push(Row::new(Kind::Empty, "No net changes in this selection."));
    }
    if opts.file_list && files.len() > 1 {
        rows.extend(files.into_iter().map(|file| Row {
            kind: Kind::FileItem,
            selectable: true,
            node_id: id.into(),
            ..file.clone()
        }));
    }
    let threads: Vec<_> = items(node, "threads")
        .iter()
        .filter_map(|t| {
            let anchor: Option<Anchor> = serde_json::from_value(t["anchor"].clone()).ok();
            if opts.hide_tests && anchor.as_ref().is_some_and(|a| test_file(&a.path)) {
                None
            } else {
                Some((t, anchor))
            }
        })
        .collect();
    let mut seen = vec![false; threads.len()];
    let mut folded = false;
    for mut row in lines {
        row.node_id = id.into();
        let file = row.kind == Kind::File;
        if file {
            folded = opts.folded.contains(&row.path);
            row.folded = folded;
        }
        row.selectable = file || row.anchor.is_some();
        let previews = items(node, "previews")
            .iter()
            .filter(|p| text(p, "path") == row.path);
        let anchored = threads
            .iter()
            .enumerate()
            .filter(|(_, (_, a))| a.is_some() && a == &row.anchor);
        if !folded || file {
            rows.push(row.clone());
        }
        for (idx, (thread, _)) in anchored {
            seen[idx] = true;
            if !folded {
                rows.extend(thread_rows(id, thread, cols));
            }
        }
        if file && !folded {
            rows.extend(previews.map(|p| Row {
                kind: Kind::Preview,
                node_id: id.into(),
                path: row.path.clone(),
                preview: p.get("node").cloned(),
                selectable: true,
                ..Row::default()
            }));
        }
    }
    for ((thread, _), seen) in threads.into_iter().zip(seen) {
        if !seen {
            rows.extend(thread_rows(id, thread, cols));
        }
    }
    if !opts.unified && cols >= SPLIT_MIN {
        rows = split_rows(rows, ((cols + 3) / 2).saturating_sub(3).max(1));
    }
    if opts.wrap {
        rows = wrap_rows(rows, cols);
    }
    rows
}

pub fn layout_receipts(view: &Value, expanded: bool) -> Vec<Row> {
    let receipts = items(view, "submissions");
    if receipts.is_empty() {
        return Vec::new();
    }
    let mut rows = vec![Row {
        kind: Kind::ReceiptsHead,
        selectable: true,
        text: format!("{} Send receipts", if expanded { "▾" } else { "▸" }),
        ..Row::default()
    }];
    if expanded {
        rows.extend(receipts.iter().rev().map(|r| Row {
            kind: Kind::Receipt,
            text: receipt_text(r),
            preview: Some(r.clone()),
            ..Row::default()
        }));
    }
    rows
}

pub fn target(view: &Value, row: &Row, side: Side) -> Option<Target> {
    let row = row.chosen_side(side)?;
    let node = find_node(view, &row.node_id)?;
    let thread = if row.kind == Kind::Discussion {
        Some(node)
    } else if row.kind == Kind::Thread {
        items(node, "threads")
            .iter()
            .find(|t| t["id"].as_str() == row.thread_id.as_deref())
    } else if text(node, "type") == "diff" && row.anchor.is_some() {
        items(node, "threads")
            .iter()
            .find(|t| serde_json::from_value::<Anchor>(t["anchor"].clone()).ok() == row.anchor)
    } else {
        return None;
    };
    Some(Target {
        node_id: row.node_id.clone(),
        anchor: row.anchor.clone(),
        thread_id: thread.and_then(|t| t["id"].as_str()).map(str::to_owned),
        draft: thread.and_then(|t| t["draft"].as_str()).map(str::to_owned),
        item_id: None,
    })
}

pub fn find_code(
    rows: &[Row],
    query: &str,
    after: Option<usize>,
    backwards: bool,
) -> Option<usize> {
    if query.trim().is_empty() || rows.is_empty() {
        return None;
    }
    let query = query.to_lowercase();
    let len = rows.len();
    let start = if backwards {
        after.unwrap_or(0).min(len) + len - 1
    } else {
        after.map_or(0, |i| i.saturating_add(1).min(len))
    };
    (0..len)
        .map(|i| {
            if backwards {
                (start - i) % len
            } else {
                (start + i) % len
            }
        })
        .find(|&i| {
            let row = &rows[i];
            let matches = |r: &Row| {
                r.source_text
                    .as_ref()
                    .unwrap_or(&r.text)
                    .to_lowercase()
                    .contains(&query)
            };
            !row.wrapped
                && if let Some(split) = &row.split {
                    split.old.as_ref().is_some_and(matches)
                        || split.new.as_ref().is_some_and(matches)
                } else {
                    row.kind.code() && matches(row)
                }
        })
}
