use crate::{
    Access, Caller, Error, Page, Replay, Window,
    file::{lines, number_line},
    glob::Pattern,
    integer, page_count,
};
use regex_automata::meta::Regex;
use serde::Deserialize;
use serde_json::{Map, Value, json};
use std::{
    borrow::Cow,
    collections::BTreeMap,
    fmt::{self, Write},
    ops::Range,
};
use vis_contract::{foreign, runtime::PageReplyNextOffset};

const MAX_FILE_BYTES: usize = 256 * 1024 * 1024;
const MAX_RESULT_BYTES: usize = 50 * 1024;
const BUDGET_MS: u64 = 20_000;
const EXTRA_FILES: usize = 5_000;
/// File names shown when no line matches, and names of files that were not searched.
const NAME_LIMIT: usize = 5;
/// Most bytes shown of one line. A minified file is one line of many megabytes.
const MAX_LINE_BYTES: usize = 2_000;
/// Bytes shown before the match of a cut line.
const LEAD_BYTES: usize = 500;

#[derive(Clone, Debug)]
pub struct GrepSpec {
    pub terms: Vec<String>,
    pub regex: bool,
    pub files_only: bool,
    pub hidden: bool,
    pub ignored: bool,
    pub limit: usize,
    pub offset: usize,
    pub before: usize,
    pub after: usize,
    pub deadline_ms: u64,
}

impl GrepSpec {
    /// File names help a listing or a plain word, not a pattern.
    pub fn wants_names(&self) -> bool {
        !self.files_only && (!self.regex || self.terms.iter().all(|term| plain(term)))
    }
}

fn plain(term: &str) -> bool {
    !term.chars().any(|c| r"\.^$|?*+()[]{}".contains(c))
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Candidate {
    pub path: String,
    pub display: String,
}

/// Why a search does not know the text of a file.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Skip {
    Binary,
    /// The file has more bytes than this limit.
    Over(usize),
    /// The host could not read the file.
    Unreadable,
}

impl fmt::Display for Skip {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Binary => out.write_str("binary"),
            Self::Over(limit) => write!(out, "over {} MB", limit >> 20),
            Self::Unreadable => out.write_str("not readable"),
        }
    }
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Skipped {
    pub file: Candidate,
    pub why: Skip,
}

#[derive(Clone, Debug, Default)]
pub struct Candidates {
    /// A superset of content candidates. False positives are filtered by the matcher.
    pub content: Vec<Candidate>,
    /// Ranked fuzzy names, before applying `offset` or `limit`.
    pub names: Vec<Candidate>,
    /// Files that the search did not read, but not the binary files that it found.
    pub skipped: Vec<Skipped>,
    pub timed_out: bool,
}

fn string_list(
    raw: Option<&Value>,
    allow_blank: bool,
    fallback: &[&str],
) -> Result<Vec<String>, Error> {
    let Some(raw) = raw.filter(|v| !v.is_null()) else {
        return Ok(fallback.iter().map(|s| (*s).into()).collect());
    };
    let parsed = raw
        .as_str()
        .filter(|s| s.trim().starts_with('['))
        .and_then(|s| serde_json::from_str::<Value>(s).ok());
    let raw = parsed.as_ref().unwrap_or(raw);
    let values = if let Some(s) = raw.as_str() {
        vec![s]
    } else if let Some(a) = raw.as_array() {
        a.iter()
            .map(Value::as_str)
            .collect::<Option<Vec<_>>>()
            .ok_or_else(|| {
                Error::tool("grep field must be a string or non-empty vector of strings.")
            })?
    } else {
        return Err(Error::tool(
            "grep field must be a string or non-empty vector of strings.",
        ));
    };
    if values.is_empty() {
        return Ok(fallback.iter().map(|s| (*s).into()).collect());
    }
    if !allow_blank && values.iter().any(|v| v.trim().is_empty()) {
        return Err(Error::tool("grep string values must be non-blank."));
    }
    Ok(values
        .into_iter()
        .filter(|s| !s.trim().is_empty())
        .map(str::to_owned)
        .collect())
}

/// The spec of a `grep` call. Some keys have more than one spelling: the first one that is
/// there counts, also with a null.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(crate) struct Options {
    #[serde(deserialize_with = "foreign::given")]
    pub query: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    any: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    all: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    pattern: Option<Value>,
    is_literal: Option<Value>,
    /// Gone. A spec that still has it is refused.
    #[serde(deserialize_with = "foreign::given")]
    is_regex: Option<Value>,
    is_files_only: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    paths: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    path: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    include: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    glob: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    globs: Option<Value>,
    exclude: Option<Value>,
    is_hidden: Option<Value>,
    is_ignored: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    context: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    context_lines: Option<Value>,
    before: Option<Value>,
    after: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    limit: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    max_results: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    max_count: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    max_matches: Option<Value>,
    offset: Option<Value>,
}

/// The option of the call itself, not of its spec.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Paging {
    #[serde(deserialize_with = "foreign::given")]
    max_pages: Option<Value>,
}

/// Any value but null and false sets a switch.
fn is_set(switch: Option<&Value>) -> bool {
    switch.is_some_and(|value| !value.is_null() && value != &Value::Bool(false))
}

fn nonnegative(label: &str, value: Option<&Value>, fallback: usize) -> Result<usize, Error> {
    let Some(value) = value.filter(|v| !v.is_null()) else {
        return Ok(fallback);
    };
    integer(value)
        .map(|s| s.parse().unwrap_or(usize::MAX))
        .ok_or_else(|| Error::tool(format!("grep :{label} must be a non-negative integer")))
}

fn format_count(n: usize, unit: &str) -> String {
    format!("{n} {unit}{}", if n == 1 { "" } else { "s" })
}

enum LineMatcher {
    Regex(Vec<Regex>),
    Literal {
        exact: Vec<String>,
        folded: Vec<String>,
    },
}

/// Cut a text after a line break into parts of about this size.
const PART_BYTES: usize = 32 * 1024;

fn parts(mut text: &str) -> impl Iterator<Item = &str> {
    std::iter::from_fn(move || {
        let near = text.floor_char_boundary(PART_BYTES);
        let line_break = text.get(near..)?.find('\n');
        let end = line_break.map_or(text.len(), |at| near.saturating_add(at).saturating_add(1));
        let (part, rest) = text.split_at_checked(end)?;
        text = rest;
        (!part.is_empty()).then_some(part)
    })
}

impl LineMatcher {
    fn compile(terms: &[String], regex: bool) -> Result<Self, Error> {
        let has_upper = |s: &str| s.chars().any(char::is_uppercase);
        if regex {
            let tests = terms
                .iter()
                .map(|s| {
                    crate::matcher::build(s, !has_upper(s))
                        .ok_or_else(|| Error::tool(format!("grep: invalid regex {s:?}")))
                })
                .collect::<Result<_, _>>()?;
            return Ok(Self::Regex(tests));
        }
        let mut exact = Vec::new();
        let mut folded = Vec::new();
        for s in terms {
            if has_upper(s) {
                exact.push(s.clone());
            } else {
                folded.push(s.to_lowercase());
            }
        }
        Ok(Self::Literal { exact, folded })
    }

    /// Each line of `text`, and whether it matches. One lowercase copy serves all lines of an
    /// ASCII part: it is quicker than a copy of each line, and it has the same places.
    fn lines<'t>(&self, text: &'t str) -> impl Iterator<Item = (&'t str, bool)> {
        let is_folded = matches!(self, Self::Literal { folded, .. } if !folded.is_empty());
        parts(text).flat_map(move |part| {
            let lower = (is_folded && part.is_ascii()).then(|| part.to_lowercase());
            lines(part).map(move |(start, row)| {
                let end = start.saturating_add(row.len());
                let lower = lower.as_ref().and_then(|lower| lower.get(start..end));
                (row, self.matches(row, lower))
            })
        })
    }

    fn matches(&self, row: &str, lower: Option<&str>) -> bool {
        match self {
            Self::Regex(tests) => tests.iter().any(|r| r.is_match(row)),
            Self::Literal { exact, folded } => {
                exact.iter().any(|s| row.contains(s.as_str()))
                    || (!folded.is_empty() && {
                        let lower =
                            lower.map_or_else(|| Cow::Owned(row.to_lowercase()), Cow::Borrowed);
                        folded.iter().any(|s| lower.contains(s.as_str()))
                    })
            }
        }
    }

    /// The byte where the first match starts.
    fn find(&self, row: &str) -> Option<usize> {
        match self {
            Self::Regex(tests) => {
                let found = tests.iter().filter_map(|r| r.find(row));
                found.map(|hit| hit.start()).min()
            }
            Self::Literal { exact, folded } => {
                let lower = row.to_lowercase();
                let folded = folded.iter().filter_map(|s| lower.find(s.as_str()));
                let folded = folded.min().map(|at| unfold(row, at));
                exact
                    .iter()
                    .filter_map(|s| row.find(s.as_str()))
                    .chain(folded)
                    .min()
            }
        }
    }
}

/// The byte of `row` for the byte `at` of its lowercase text. A new case can have another length.
fn unfold(row: &str, at: usize) -> usize {
    let mut folded = 0_usize;
    let start = row.char_indices().find(|(_, c)| {
        let here = folded >= at;
        folded = c
            .to_lowercase()
            .fold(folded, |sum, c| sum.saturating_add(c.len_utf8()));
        here
    });
    start.map_or(row.len(), |(byte, _)| byte)
}

/// A long line is cut to the part around the byte `at`, and says so.
fn cut(row: &str, at: impl FnOnce() -> Option<usize>) -> Cow<'_, str> {
    let Some(last) = row.len().checked_sub(MAX_LINE_BYTES).filter(|n| *n > 0) else {
        return row.into();
    };
    let start = at()
        .unwrap_or_default()
        .saturating_sub(LEAD_BYTES)
        .min(last);
    let start = row.floor_char_boundary(start);
    let end = row.floor_char_boundary(start.saturating_add(MAX_LINE_BYTES));
    let shown = row.get(start..end).unwrap_or_default();
    format!("{shown} … [line cut: bytes {start}-{end} of {}]", row.len()).into()
}

/// Name the files that were not searched: "0 hits" does not speak for them. Many `binary`
/// files are only counted.
fn skip_note(
    mut skipped: Vec<Skipped>,
    mut binary: Vec<Candidate>,
    label: impl Fn(&Candidate) -> Option<String>,
) -> String {
    if binary.len() <= NAME_LIMIT {
        let why = Skip::Binary;
        skipped.extend(binary.drain(..).map(|file| Skipped { file, why }));
    }
    skipped.sort_by(|a, b| a.file.display.cmp(&b.file.display));
    skipped.dedup_by(|a, b| a.file.display == b.file.display);
    // A file that `paths` names has a larger limit than a file that a walk finds.
    let can_name = skipped
        .iter()
        .any(|skip| matches!(skip.why, Skip::Over(limit) if limit < MAX_FILE_BYTES));
    let mut skipped = skipped.into_iter();
    let mut parts: Vec<String> = skipped
        .by_ref()
        .filter_map(|skip| Some(format!("{} ({})", label(&skip.file)?, skip.why)))
        .take(NAME_LIMIT)
        .collect();
    for (count, unit) in [
        (skipped.count(), "more file"),
        (binary.len(), "binary file"),
    ] {
        if count > 0 {
            parts.push(format_count(count, unit));
        }
    }
    if parts.is_empty() {
        return String::new();
    }
    let advice = if can_name {
        ". Name a large file in \"paths\" to search it."
    } else {
        ""
    };
    format!("\nnot searched: {}{advice}", parts.join(", "))
}

/// The bytes of one text file, or why the search leaves the file out.
fn read(
    files: &dyn crate::Files,
    caller: &Caller,
    path: &crate::PathGrant,
) -> Result<Vec<u8>, Skip> {
    let bytes = files
        .read(caller, path, MAX_FILE_BYTES)
        .map_err(|_| Skip::Unreadable)?;
    if bytes.len() > MAX_FILE_BYTES {
        Err(Skip::Over(MAX_FILE_BYTES))
    } else if bytes.contains(&0) {
        Err(Skip::Binary)
    } else {
        Ok(bytes)
    }
}

/// One page of a search.
struct Sheet {
    offset: usize,
    deadline_ms: u64,
    kept: usize,
    bytes: usize,
    /// Files with a line on this page.
    files: usize,
    cap: Option<&'static str>,
    /// A full page still counts the files with a match up to this one.
    last: usize,
    /// Files with a match, from the first file of the search on.
    total_files: usize,
    more: bool,
    exact: bool,
    timed_out: bool,
    body: String,
    /// The files of a page that names only files, and their matches.
    counts: Vec<(String, usize)>,
}

impl Sheet {
    const fn new(offset: usize, deadline_ms: u64) -> Self {
        Self {
            offset,
            deadline_ms,
            kept: 0,
            bytes: 0,
            files: 0,
            cap: None,
            last: usize::MAX,
            total_files: 0,
            more: false,
            exact: true,
            timed_out: false,
            body: String::new(),
            counts: Vec::new(),
        }
    }

    const fn next(&self) -> usize {
        self.offset.saturating_add(self.kept)
    }

    /// Show the matches of one file until the page is full. Gives how many it took.
    fn take(
        &mut self,
        spec: &GrepSpec,
        tests: &LineMatcher,
        path: &str,
        rows: &[&str],
        hits: &[usize],
    ) -> usize {
        let around = |hit: usize| -> Range<usize> {
            let end = hit.saturating_add(spec.after).saturating_add(1);
            hit.saturating_sub(spec.before)..end.min(rows.len())
        };
        let mut taken = 0;
        for &hit in hits {
            taken += 1;
            self.kept += 1;
            for row in rows.get(around(hit)).unwrap_or_default() {
                self.bytes = self.bytes.saturating_add(row.len().min(MAX_LINE_BYTES));
            }
            if self.kept == spec.limit {
                self.cap = Some("limit");
            } else if self.bytes >= MAX_RESULT_BYTES {
                self.cap = Some("bytes");
            }
            if self.cap.is_some() {
                break;
            }
        }
        self.files += 1;
        let _ = write!(self.body, "\n{path}  ({taken})");
        let mut shown = None;
        for &hit in hits.iter().take(taken) {
            let Range { start, end } = around(hit);
            if shown.is_some_and(|shown| start > shown) {
                self.body.push_str("\n…");
            }
            let start = shown.unwrap_or(start).max(start);
            for (i, row) in rows.iter().enumerate().take(end).skip(start) {
                number_line(&mut self.body, i + 1, &cut(row, || tests.find(row)));
            }
            shown = Some(end.max(start));
        }
        taken
    }

    /// The text of the page, and the offset of the next one.
    fn render(mut self, tools: &crate::Tools<'_>, spec: &GrepSpec) -> Found {
        let query = spec
            .terms
            .iter()
            .map(|s| format!("'{s}'"))
            .collect::<Vec<_>>()
            .join(" | ");
        let hits = if spec.files_only {
            self.counts.iter().map(|(_, hits)| hits).sum()
        } else {
            self.kept
        };
        let files = self.files;
        let unseen = if files == 0 {
            0
        } else {
            self.total_files.saturating_sub(files)
        };
        let breadth = if unseen > 0 {
            format!(
                "{files} of {}{} files",
                if self.exact { "" } else { "~" },
                self.total_files
            )
        } else {
            format_count(files, "file")
        };
        let mut out = format!("grep {query}  {} · {breadth}", format_count(hits, "hit"));
        if self.offset > 0 {
            let _ = write!(out, "  from offset {}", self.offset);
        }
        let next = self
            .cap
            .filter(|_| self.more || !self.exact)
            .map(|cap| (cap, self.next()));
        if self.timed_out && self.cap.is_none() {
            out.push_str("  stopped at the scan budget — PARTIAL, narrow the scope");
        }
        if let Some((cap, next)) = next {
            let _ = write!(out, "  capped by {cap}, next \"offset\": {next}");
            if !spec.files_only && unseen != 0 {
                let _ = write!(
                    out,
                    "; {} match — add \"is_files_only\": True for every file with its hit count",
                    format_count(unseen, "more file")
                );
            }
        }
        out.push_str(&self.body);
        self.counts
            .sort_by(|(a, m), (b, n)| n.cmp(m).then_with(|| a.cmp(b)));
        for (display, hits) in &self.counts {
            let _ = write!(out, "\n{}  {hits}", tools.path_label(display));
        }
        Found {
            text: out,
            next: next.map(|(_, next)| next),
        }
    }
}

/// Goes over the files once and gives each match to the page that shows it.
struct Scan<'a> {
    tools: &'a crate::Tools<'a>,
    request: &'a Request<'a>,
    /// Matches before the first page.
    skip: usize,
    /// Files with a match so far.
    matched: usize,
    /// Pages that can still start.
    left: usize,
    /// Only the last page can take a match. The full ones before it count files.
    sheets: Vec<Sheet>,
    /// Pages that are full and do not count files any more.
    closed: usize,
}

impl Scan<'_> {
    /// Whether a page waits for the file `at`.
    fn wants(&mut self, at: usize) -> bool {
        let now = self.request.clock.monotonic_ms();
        while let Some(sheet) = self.sheets.get(self.closed) {
            if now < sheet.deadline_ms && at <= sheet.last {
                return true;
            }
            let end = self.closed.saturating_add(1);
            self.close(end, false);
        }
        false
    }

    /// The pages before `end` have seen all their files, or stopped too early.
    fn close(&mut self, end: usize, exact: bool) {
        for sheet in self.sheets.iter_mut().take(end).skip(self.closed) {
            sheet.more |= self.matched > sheet.total_files;
            sheet.total_files = self.matched;
            sheet.exact &= exact;
            sheet.timed_out |= !exact;
        }
        self.closed = end;
    }

    /// Search the file `at`. False when the time is over.
    fn add(&mut self, at: usize, display: &str, bytes: &[u8]) -> bool {
        let Request {
            spec, tests, clock, ..
        } = self.request;
        let Some(sheet) = self.sheets.last() else {
            return false;
        };
        let (is_open, deadline_ms) = (sheet.cap.is_none(), sheet.deadline_ms);
        let text = crate::lossy(bytes);
        let mut rows = Vec::new();
        let mut hits = Vec::new();
        let mut count = 0;
        for (i, (row, is_match)) in tests.lines(&text).enumerate() {
            if i % 4096 == 0 && clock.monotonic_ms() >= deadline_ms {
                return false;
            }
            if !spec.files_only && is_open {
                rows.push(row);
            }
            if !is_match {
                continue;
            }
            // One match is enough to count a file after the pages.
            if !is_open {
                self.matched += 1;
                return true;
            }
            count += 1;
            if !spec.files_only {
                hits.push(i);
            }
        }
        if count == 0 {
            return true;
        }
        self.matched += 1;
        if spec.files_only {
            if self.skip > 0 {
                self.skip -= 1;
            } else if let Some(sheet) = self.sheets.last_mut() {
                sheet.counts.push((display.to_owned(), count));
                sheet.files += 1;
                sheet.kept += 1;
                if sheet.kept == spec.limit {
                    sheet.cap = Some("limit");
                    self.fill(at, false);
                }
            }
            return true;
        }
        let skipped = self.skip.min(hits.len());
        self.skip -= skipped;
        let mut hits = hits.get(skipped..).unwrap_or_default();
        let path = self.tools.path_label(display);
        while let Some(sheet) = self.sheets.last_mut()
            && sheet.cap.is_none()
            && !hits.is_empty()
        {
            let taken = sheet.take(spec, tests, &path, &rows, hits);
            hits = hits.get(taken..).unwrap_or_default();
            if sheet.cap.is_some() {
                self.fill(at, !hits.is_empty());
            }
        }
        true
    }

    /// The last page is full at the file `at`. The next one starts if the call wants it.
    fn fill(&mut self, at: usize, more: bool) {
        let Some(sheet) = self.sheets.last_mut() else {
            return;
        };
        sheet.last = at.saturating_add(EXTRA_FILES);
        sheet.total_files = self.matched;
        sheet.more = more;
        let next = sheet.next();
        if let Some(left) = self.left.checked_sub(1) {
            self.left = left;
            let now = self.request.clock.monotonic_ms();
            let sheet = Sheet::new(next, now.saturating_add(BUDGET_MS));
            self.sheets.push(sheet);
        }
    }
}

/// The text of one page, and the offset of the next one.
struct Found {
    text: String,
    next: Option<usize>,
}

/// A `grep` call after the check of its spec.
struct Request<'a> {
    clock: &'a dyn crate::Clock,
    search: &'a dyn crate::Search,
    spec: GrepSpec,
    tests: LineMatcher,
    includes: Vec<Pattern>,
    excludes: Vec<Pattern>,
    roots: Vec<crate::PathGrant>,
}

impl<'a> Request<'a> {
    fn read(
        tools: &crate::Tools<'a>,
        caller: &Caller,
        raw: &Map<String, Value>,
    ) -> Result<Self, Error> {
        let clock = tools
            .clock
            .ok_or_else(|| Error::tool("Search is not available on this host."))?;
        let search = tools
            .search
            .ok_or_else(|| Error::tool("Search is not available on this host."))?;
        let options: Options = foreign::view(raw);
        if options.is_regex.is_some() {
            return Err(Error::tool(
                "grep: \"is_regex\" is gone. A query is a regex; add \"is_literal\": True to match the exact text.",
            ));
        }
        let query = options.query.or(options.any);
        let query = query.or(options.all).or(options.pattern);
        let regex = !is_set(options.is_literal.as_ref());
        let files_only = is_set(options.is_files_only.as_ref());
        let is_blank = |query: &Value| query.as_str().is_some_and(|s| s.trim().is_empty());
        let terms = string_list(query.filter(|q| !is_blank(q)).as_ref(), false, &[])?;
        let tests = LineMatcher::compile(&terms, regex)?;
        let paths = string_list(options.paths.or(options.path).as_ref(), false, &["."])?;
        let includes = options.include.or(options.glob).or(options.globs);
        let includes = string_list(includes.as_ref(), true, &[])?;
        let excludes = string_list(options.exclude.as_ref(), true, &[])?;
        let globs = |list: &[String]| {
            list.iter()
                .map(|s| Pattern::new(s))
                .collect::<Result<Vec<_>, _>>()
        };
        let includes = globs(&includes)?;
        let excludes = globs(&excludes)?;
        let context = options.context.or(options.context_lines);
        let context = nonnegative("context", context.as_ref(), 0)?;
        let limit = options.limit.or(options.max_results);
        let limit = limit.or(options.max_count).or(options.max_matches);
        let spec = GrepSpec {
            terms,
            regex,
            files_only,
            hidden: is_set(options.is_hidden.as_ref()),
            ignored: is_set(options.is_ignored.as_ref()),
            limit: limit
                .as_ref()
                .and_then(integer)
                .and_then(|s| s.parse().ok())
                .filter(|n| *n > 0)
                .unwrap_or(if files_only { 500 } else { 50 }),
            offset: nonnegative("offset", options.offset.as_ref(), 0)?,
            before: nonnegative("before", options.before.as_ref(), context)?,
            after: nonnegative("after", options.after.as_ref(), context)?,
            deadline_ms: 0,
        };
        let mut roots = paths
            .iter()
            .map(|path| tools.policy.path(caller, Access::Search, path))
            .collect::<Result<Vec<_>, _>>()?;
        roots.sort_by(|a, b| {
            (a.path.matches('/').count(), &a.path).cmp(&(b.path.matches('/').count(), &b.path))
        });
        let mut minimal: Vec<crate::PathGrant> = Vec::new();
        for root in roots {
            if !minimal.iter().any(|p| {
                root.path == p.path
                    || root
                        .path
                        .strip_prefix(p.path.trim_end_matches('/'))
                        .is_some_and(|suffix| suffix.starts_with('/'))
            }) {
                minimal.push(root);
            }
        }
        Ok(Self {
            clock,
            search,
            spec,
            tests,
            includes,
            excludes,
            roots: minimal,
        })
    }

    fn shows(&self, file: &Candidate) -> bool {
        let basename = file.display.rsplit('/').next().unwrap_or(&file.display);
        let hits = |patterns: &[Pattern]| {
            patterns
                .iter()
                .any(|p| p.matches(&file.display) || p.matches(basename))
        };
        (self.includes.is_empty() || hits(&self.includes)) && !hits(&self.excludes)
    }

    /// Search once from `offset` on, for `pages` pages at most.
    fn search(
        &mut self,
        tools: &crate::Tools<'_>,
        caller: &Caller,
        offset: usize,
        pages: usize,
    ) -> Result<Vec<Found>, Error> {
        self.spec.offset = offset;
        self.spec.deadline_ms = self.clock.monotonic_ms().saturating_add(BUDGET_MS);
        let request = &*self;
        let spec = &request.spec;
        let mut candidates = request.search.candidates(caller, &request.roots, spec)?;
        let is_readable =
            |file: &Candidate| tools.policy.path(caller, Access::Read, &file.path).is_ok();
        if !spec.wants_names() {
            candidates.names.clear();
        }
        if spec.terms.is_empty() {
            candidates
                .names
                .retain(|file| request.shows(file) && is_readable(file));
            return Ok(vec![listing(tools, &candidates.names, spec.limit)]);
        }
        candidates.content.retain(|file| request.shows(file));
        candidates.skipped.retain(|skip| request.shows(&skip.file));
        // Pages need one fixed order, not the UTF-16 order of the wire. The index
        // gives long sorted runs, which the stable sort only merges.
        candidates.content.sort_by(|a, b| a.display.cmp(&b.display));
        candidates.content.dedup_by(|a, b| a.display == b.display);
        // After a list that is not complete, the next page asks for the files again.
        let pages = if candidates.timed_out { 1 } else { pages };
        let mut scan = Scan {
            tools,
            request,
            skip: offset,
            matched: 0,
            left: pages.saturating_sub(1),
            sheets: vec![Sheet {
                exact: !candidates.timed_out,
                timed_out: candidates.timed_out,
                ..Sheet::new(offset, spec.deadline_ms)
            }],
            closed: 0,
        };
        let mut in_time = true;
        for (at, file) in candidates.content.into_iter().enumerate() {
            if !scan.wants(at) {
                break;
            }
            let Ok(path) = tools.policy.path(caller, Access::Read, &file.path) else {
                continue;
            };
            match read(tools.files, caller, &path) {
                Ok(bytes) => {
                    in_time = scan.add(at, &file.display, &bytes);
                    if !in_time {
                        break;
                    }
                }
                // Only the first page names the files that were not searched.
                Err(why) if scan.closed == 0 => candidates.skipped.push(Skipped { file, why }),
                Err(_) => {}
            }
        }
        scan.close(scan.sheets.len(), in_time);
        let mut found: Vec<Found> = Vec::with_capacity(scan.sheets.len());
        for sheet in scan.sheets {
            // A page after the last match does not exist.
            if found.last().is_some_and(|page| page.next.is_none()) {
                break;
            }
            let (is_first, is_empty) = (sheet.offset == 0, sheet.total_files == 0);
            let mut page = sheet.render(tools, spec);
            if is_first {
                let mut binary = Vec::new();
                if is_empty {
                    let names = candidates.names.iter();
                    let names = names.filter(|file| request.shows(file) && is_readable(file));
                    for (i, name) in names.take(NAME_LIMIT).enumerate() {
                        if i == 0 {
                            page.text
                                .push_str("\nNo line matches. Files with a similar name:");
                        }
                        let _ = write!(page.text, "\n~ {}", tools.path_label(&name.display));
                    }
                    binary = request.search.binary(spec);
                    binary.retain(|file| request.shows(file));
                }
                let skipped = std::mem::take(&mut candidates.skipped);
                page.text.push_str(&skip_note(skipped, binary, |file| {
                    is_readable(file).then(|| tools.path_label(&file.display).into_owned())
                }));
            }
            found.push(page);
        }
        Ok(found)
    }
}

/// The names of the files, for a search without a query.
fn listing(tools: &crate::Tools<'_>, names: &[Candidate], limit: usize) -> Found {
    let count = names.len().min(limit);
    let mut text = format!("grep '' — file listing  {}", format_count(count, "file"));
    for name in names.iter().take(count) {
        let _ = write!(text, "\n~ {}", tools.path_label(&name.display));
    }
    Found { text, next: None }
}

/// Up to `count` pages from the offset of `spec` on.
fn search(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    request: &mut Request<'_>,
    count: usize,
) -> Result<Vec<Found>, Error> {
    let mut pages: Vec<Found> = Vec::new();
    let mut next = Some(request.spec.offset);
    while let Some(at) = next.filter(|_| pages.len() < count) {
        let left = count.saturating_sub(pages.len());
        pages.extend(request.search(tools, caller, at, left)?);
        next = pages.last().and_then(|page| page.next);
    }
    Ok(pages)
}

fn spec(args: &Replay) -> Result<&Map<String, Value>, Error> {
    match args.arg(0).as_object() {
        Some(raw) => Ok(raw),
        None if args.args.is_empty() => Ok(&args.options),
        None => Err(Error::tool(
            "grep takes one spec map: {\"query\": [...], \"paths\": [...]}.",
        )),
    }
}

/// Up to `count` pages of one search. A call for one of them alone searches again.
pub(crate) fn pages(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    args: &Replay,
    count: usize,
) -> Result<Vec<Page>, Error> {
    let mut spec = spec(args)?.clone();
    let mut request = Request::read(tools, caller, &spec)?;
    let found = search(tools, caller, &mut request, count)?;
    let replay = |spec: &Map<String, Value>| {
        Replay::new("grep", vec![Value::Object(spec.clone())], Map::new())
    };
    let mut pages = Vec::with_capacity(found.len());
    for Found { text, next } in found {
        let all = replay(&spec);
        let next = next.map(|at| {
            spec.insert("offset".into(), json!(at));
            (
                PageReplyNextOffset::Number(crate::shell::wide(at)),
                replay(&spec),
            )
        });
        let (cursor, next) = next.unzip();
        pages.push(Page {
            text,
            cursor,
            next,
            all,
            data: BTreeMap::new(),
        });
    }
    Ok(pages)
}

pub(crate) fn grep(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    args: &Replay,
) -> Result<Window, Error> {
    let Paging { max_pages } = foreign::view(args.options_after(1));
    if max_pages.is_none() {
        let page = pages(tools, caller, args, 1)?.pop();
        let page = page.ok_or_else(|| Error::tool("The search has no page."))?;
        return Ok(Window::Page(Box::new(page)));
    }
    let mut request = Request::read(tools, caller, spec(args)?)?;
    let count = page_count(max_pages.as_ref())?.unwrap_or(usize::MAX);
    let pages = search(tools, caller, &mut request, count)?;
    let bytes = pages.iter().map(|page| page.text.len().saturating_add(1));
    let mut text = String::with_capacity(bytes.sum());
    let mut next = None;
    for page in pages {
        if !text.is_empty() {
            text.push('\n');
        }
        text.push_str(&page.text);
        next = page.next;
    }
    if let Some(at) = next {
        let _ = write!(
            text,
            "\n… stopped after {count} pages — more hits remain. Repeat the search with offset {at}, increase max_pages or narrow the search."
        );
    }
    Ok(Window::text(text))
}
