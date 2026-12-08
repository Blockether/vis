use crate::{
    Access, Caller, Error, Page, Replay, Window, file::lines, glob::Pattern, integer, page_count,
};
use regex_automata::meta::Regex;
use serde_json::{Map, Value, json};
use std::{collections::BTreeMap, fmt::Write};

const MAX_FILE_BYTES: usize = 256 * 1024 * 1024;
const MAX_RESULT_BYTES: usize = 50 * 1024;
const BUDGET_MS: u64 = 20_000;
const EXTRA_FILES: usize = 5_000;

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

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Candidate {
    pub path: String,
    pub display: String,
}

#[derive(Clone, Debug, Default)]
pub struct Candidates {
    /// A superset of content candidates. False positives are filtered by the matcher.
    pub content: Vec<Candidate>,
    /// Ranked fuzzy names, before applying `offset` or `limit`.
    pub names: Vec<Candidate>,
    pub timed_out: bool,
    pub hint: Option<String>,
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

fn pick<'a>(spec: &'a Map<String, Value>, keys: &[&str]) -> Option<&'a Value> {
    keys.iter().find_map(|k| spec.get(*k))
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

struct HitFile {
    display: String,
    hits: Vec<usize>,
    context: BTreeMap<usize, String>,
}

enum LineMatcher<'a> {
    Regex(Vec<Regex>),
    Literal {
        exact: Vec<&'a str>,
        folded: Vec<String>,
    },
}

impl<'a> LineMatcher<'a> {
    fn compile(terms: &'a [String], regex: bool) -> Result<Self, Error> {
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
                exact.push(s.as_str());
            } else {
                folded.push(s.to_lowercase());
            }
        }
        Ok(Self::Literal { exact, folded })
    }

    fn matches(&self, row: &str) -> bool {
        match self {
            Self::Regex(tests) => tests.iter().any(|r| r.is_match(row)),
            Self::Literal { exact, folded } => {
                exact.iter().any(|&s| row.contains(s))
                    || (!folded.is_empty() && {
                        let row = row.to_lowercase();
                        folded.iter().any(|s| row.contains(s.as_str()))
                    })
            }
        }
    }
}

struct Scan<'a> {
    spec: &'a GrepSpec,
    tests: LineMatcher<'a>,
    timed_out: bool,
    exact: bool,
    cap: Option<&'static str>,
    more: bool,
    bytes: usize,
    kept: usize,
    skipped: usize,
    total_files: usize,
    shown: Vec<HitFile>,
}

impl Scan<'_> {
    fn add(&mut self, clock: &dyn crate::Clock, display: String, bytes: &[u8]) -> bool {
        if bytes.contains(&0) {
            return false;
        }
        let text = String::from_utf8_lossy(bytes);
        let mut rows = Vec::new();
        let mut hits = Vec::new();
        let mut exact_hit_count = 0;
        for (i, (_, row)) in lines(&text).enumerate() {
            if i % 4096 == 0 && clock.monotonic_ms() >= self.spec.deadline_ms {
                self.timed_out = true;
                self.exact = false;
                return false;
            }
            if !self.spec.files_only && self.cap.is_none() {
                rows.push(row);
            }
            if !self.tests.matches(row) {
                continue;
            }
            if self.cap.is_some() && (self.spec.files_only || !hits.is_empty()) {
                self.more = true;
                if hits.is_empty() {
                    self.total_files += 1;
                }
                return true;
            }
            exact_hit_count += 1;
            if !self.spec.files_only {
                hits.push(i);
            }
        }
        if exact_hit_count == 0 {
            return false;
        }
        self.total_files += 1;
        if self.cap.is_some() {
            self.more = true;
            return true;
        }
        if self.spec.files_only {
            if self.total_files <= self.spec.offset {
                return true;
            }
            self.shown.push(HitFile {
                display,
                hits: vec![exact_hit_count],
                context: BTreeMap::new(),
            });
            self.kept += 1;
            if self.kept == self.spec.limit {
                self.cap = Some("limit");
            }
            return true;
        }
        let mut shown = HitFile {
            display,
            hits: Vec::new(),
            context: BTreeMap::new(),
        };
        for hit in hits {
            if self.skipped < self.spec.offset {
                self.skipped += 1;
                continue;
            }
            if self.cap.is_some() {
                self.more = true;
                break;
            }
            shown.hits.push(hit);
            self.kept += 1;
            let lo = hit.saturating_sub(self.spec.before);
            let hi = hit.saturating_add(self.spec.after).min(rows.len() - 1);
            for (i, row) in rows.iter().enumerate().take(hi + 1).skip(lo) {
                self.bytes = self.bytes.saturating_add(row.len());
                shown.context.entry(i).or_insert_with(|| (*row).to_owned());
            }
            if self.kept == self.spec.limit {
                self.cap = Some("limit");
            } else if self.bytes >= MAX_RESULT_BYTES {
                self.cap = Some("bytes");
            }
        }
        if !shown.hits.is_empty() {
            self.shown.push(shown);
        }
        true
    }

    fn render(
        mut self,
        tools: &crate::Tools<'_>,
        names: Vec<Candidate>,
        hint: Option<String>,
        query: &[String],
    ) -> (String, Option<usize>) {
        let spec = self.spec;
        if query.is_empty() {
            let count = names.len().min(spec.limit);
            let mut out = format!("grep '' — file listing  {}", format_count(count, "file"));
            for name in names.into_iter().take(count) {
                let _ = write!(out, "\n~ {}", tools.path_label(&name.display));
            }
            return (out, None);
        }
        let query = query
            .iter()
            .map(|s| format!("'{s}'"))
            .collect::<Vec<_>>()
            .join(" | ");
        let hits = if spec.files_only {
            self.shown
                .iter()
                .map(|f| f.hits.first().copied().unwrap_or_default())
                .sum()
        } else {
            self.kept
        };
        let files = self.shown.len();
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
        if spec.offset > 0 {
            let _ = write!(out, "  from offset {}", spec.offset);
        }
        let names = names
            .into_iter()
            .filter(|name| !self.shown.iter().any(|f| f.display == name.display))
            .collect::<Vec<_>>();
        let name_next = (names.len().saturating_sub(spec.offset) > spec.limit)
            .then_some(spec.offset.saturating_add(spec.limit));
        let content_next = self
            .cap
            .filter(|_| self.more || !self.exact)
            .map(|_| spec.offset.saturating_add(self.kept));
        let next = if self.timed_out && self.cap.is_none() {
            out.push_str("  stopped at the scan budget — PARTIAL, narrow the scope");
            None
        } else {
            let next = content_next.into_iter().chain(name_next).min();
            if let Some(next) = next {
                if let Some(cap) = self.cap {
                    let _ = write!(out, "  capped by {cap}");
                } else {
                    out.push_str("  file NAME matches capped by limit");
                }
                let _ = write!(out, ", next \"offset\": {next}");
                if !spec.files_only && unseen != 0 {
                    let _ = write!(
                        out,
                        "; {} match — add \"is_files_only\": True for every file with its hit count",
                        format_count(unseen, "more file")
                    );
                }
            }
            next
        };
        if spec.files_only {
            self.shown.sort_by(|a, b| {
                b.hits
                    .first()
                    .cmp(&a.hits.first())
                    .then_with(|| a.display.cmp(&b.display))
            });
        }
        for f in self.shown {
            let path = tools.path_label(&f.display);
            if spec.files_only {
                let _ = write!(
                    out,
                    "\n{}  {}",
                    path,
                    f.hits.first().copied().unwrap_or_default()
                );
                continue;
            }
            let _ = write!(out, "\n{path}  ({})", f.hits.len());
            let mut last = None;
            for (i, row) in f.context {
                if last.is_some_and(|last| i > last + 1) {
                    out.push_str("\n…");
                }
                let _ = write!(out, "\n{}│ {row}", i + 1);
                last = Some(i);
            }
        }
        for name in names.into_iter().skip(spec.offset).take(spec.limit) {
            let _ = write!(out, "\n~ {}", tools.path_label(&name.display));
        }
        if let Some(hint) = hint.filter(|h| !h.is_empty()) {
            let _ = write!(out, "\nhint: {hint}");
        }
        (out, next)
    }
}

fn grep_page(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    raw: &Map<String, Value>,
) -> Result<(String, Option<usize>), Error> {
    let clock = tools
        .clock
        .ok_or_else(|| Error::tool("Search is not available on this host."))?;
    let search = tools
        .search
        .ok_or_else(|| Error::tool("Search is not available on this host."))?;
    let q = pick(raw, &["query", "any", "all", "pattern"]);
    let regex = raw.get("is_regex").is_some_and(crate::truthy);
    let files_only = raw.get("is_files_only").is_some_and(crate::truthy);
    let mut terms =
        if q.is_none_or(|v| v.is_null() || v.as_str().is_some_and(|s| s.trim().is_empty())) {
            Vec::new()
        } else {
            string_list(q, false, &[])?
        };
    if !regex && !terms.is_empty() {
        terms = terms
            .iter()
            .flat_map(|s| {
                s.split(',')
                    .map(str::trim)
                    .filter(|s| !s.is_empty())
                    .map(str::to_owned)
            })
            .collect();
        if terms.is_empty() {
            return Err(Error::tool("grep query has no non-blank terms."));
        }
    }
    let tests = LineMatcher::compile(&terms, regex)?;
    let paths = string_list(pick(raw, &["paths", "path"]), false, &["."])?;
    let includes = string_list(pick(raw, &["include", "glob", "globs"]), true, &[])?;
    let excludes = string_list(raw.get("exclude"), true, &[])?;
    let globs = |list: &[String]| {
        list.iter()
            .map(|s| Pattern::new(s))
            .collect::<Result<Vec<_>, _>>()
    };
    let includes = globs(&includes)?;
    let excludes = globs(&excludes)?;
    let context = nonnegative("context", pick(raw, &["context", "context_lines"]), 1)?;
    let spec = GrepSpec {
        terms: terms.clone(),
        regex,
        files_only,
        hidden: raw.get("is_hidden").is_some_and(crate::truthy),
        ignored: raw.get("is_ignored").is_some_and(crate::truthy),
        limit: pick(raw, &["limit", "max_results", "max_count", "max_matches"])
            .and_then(integer)
            .and_then(|s| s.parse().ok())
            .filter(|n| *n > 0)
            .unwrap_or(if files_only { 500 } else { 50 }),
        offset: nonnegative("offset", raw.get("offset"), 0)?,
        before: nonnegative("before", raw.get("before"), context)?,
        after: nonnegative("after", raw.get("after"), context)?,
        deadline_ms: clock.monotonic_ms().saturating_add(BUDGET_MS),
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
    let mut candidates = search.candidates(caller, &minimal, &spec)?;
    let visible = |f: &Candidate| {
        let basename = f.display.rsplit('/').next().unwrap_or(&f.display);
        let hits = |patterns: &[Pattern]| {
            patterns
                .iter()
                .any(|p| p.matches(&f.display) || p.matches(basename))
        };
        (includes.is_empty() || hits(&includes)) && !hits(&excludes)
    };
    candidates.content.retain(&visible);
    candidates
        .content
        .sort_by(|a, b| a.display.encode_utf16().cmp(b.display.encode_utf16()));
    candidates.content.dedup_by(|a, b| a.display == b.display);
    let mut scan = Scan {
        spec: &spec,
        tests,
        timed_out: candidates.timed_out,
        exact: !candidates.timed_out,
        cap: None,
        more: false,
        bytes: 0,
        kept: 0,
        skipped: 0,
        total_files: 0,
        shown: Vec::new(),
    };
    let mut probes = 0;
    if !terms.is_empty() {
        for f in candidates.content {
            if clock.monotonic_ms() >= spec.deadline_ms {
                scan.timed_out = true;
                scan.exact = false;
                break;
            }
            if scan.cap.is_some() {
                probes += 1;
                if probes > EXTRA_FILES {
                    scan.exact = false;
                    break;
                }
            }
            let Ok(path) = tools.policy.path(caller, Access::Read, &f.path) else {
                continue;
            };
            let Ok(bytes) = tools.files.read(caller, &path, MAX_FILE_BYTES) else {
                continue;
            };
            if bytes.len() <= MAX_FILE_BYTES {
                scan.add(clock, f.display, &bytes);
            }
        }
    }
    let names = if regex || files_only {
        Vec::new()
    } else {
        candidates
            .names
            .into_iter()
            .filter(|f| visible(f) && tools.policy.path(caller, Access::Read, &f.path).is_ok())
            .collect()
    };
    Ok(scan.render(tools, names, candidates.hint, &terms))
}

pub(crate) fn grep(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    args: &Replay,
) -> Result<Window, Error> {
    let mut spec = if let Some(raw) = args.arg(0).as_object() {
        raw.clone()
    } else if args.args.is_empty() {
        args.options.clone()
    } else {
        return Err(Error::tool(
            "grep takes one spec map: {\"query\": [...], \"paths\": [...]}.",
        ));
    };
    let opts = args.options_after(1);
    let max = opts.get("max_pages");
    spec.remove("max_pages");
    let all = Replay::new("grep", vec![json!(spec)], Map::new());
    let (mut text, mut next) = grep_page(tools, caller, &spec)?;
    if max.is_some() {
        let maximum = page_count(max)?;
        let mut pages = 1;
        while let Some(at) = next {
            if maximum.is_some_and(|max| pages >= max) {
                let _ = write!(
                    text,
                    "\n… stopped after {pages} pages — more hits remain: grep({{..., \"offset\": {at}}}), a higher max_pages, or a narrower search."
                );
                break;
            }
            spec.insert("offset".into(), json!(at));
            let (page, following) = grep_page(tools, caller, &spec)?;
            let _ = write!(text, "\n{page}");
            next = following.filter(|following| *following > at);
            pages += 1;
        }
        return Ok(Window::Value(json!(text)));
    }
    let following = next.map(|cursor| {
        spec.insert("offset".into(), json!(cursor));
        Replay::new("grep", vec![json!(spec)], Map::new())
    });
    Ok(Window::Page(Box::new(Page {
        text,
        cursor: json!(next),
        next: following,
        all,
        data: json!({}),
    })))
}
