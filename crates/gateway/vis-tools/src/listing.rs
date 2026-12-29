use crate::{Access, Caller, Error, Page, PathGrant, Policy, Replay, Window, integer, page_count};
use serde::Deserialize;
use serde_json::{Value, json};
use std::{borrow::Cow, collections::BTreeMap, ops::Range};
use vis_contract::{foreign, runtime::PageReplyNextOffset};

#[derive(Clone, Debug, Default)]
pub struct WalkOptions {
    pub depth: usize,
    pub hidden: bool,
    pub ignored: bool,
}

#[derive(Clone, Debug)]
pub struct Entry {
    pub name: String,
    /// A path usable for authorization, not necessarily the display path.
    pub path: String,
    pub size: u64,
    pub directory: bool,
    pub children: Option<Vec<Entry>>,
}

#[derive(Clone, Debug)]
pub struct Listing {
    pub path: String,
    pub entries: Vec<Entry>,
}

pub(crate) fn sort_and_filter(
    entries: &mut Vec<Entry>,
    policy: &dyn Policy,
    caller: &Caller,
    matches: &dyn Fn(&str) -> bool,
) {
    entries.retain_mut(|entry| {
        let is_match = matches(&entry.name);
        if !is_match && entry.children.as_ref().is_none_or(Vec::is_empty) {
            return false;
        }
        // Another path means that a link took the place of the entry.
        let grant = policy.path(caller, Access::Read, &entry.path);
        if !grant.is_ok_and(|grant| grant.path == entry.path) {
            return false;
        }
        if let Some(children) = &mut entry.children {
            sort_and_filter(children, policy, caller, matches);
        }
        is_match
            || entry
                .children
                .as_ref()
                .is_some_and(|children| !children.is_empty())
    });
    entries.sort_by(|a, b| {
        (!a.directory)
            .cmp(&!b.directory)
            .then_with(|| vis_codec::wire::utf16_cmp(&a.name, &b.name))
    });
}

/// The options of `ls`. An entry of `paths` can have its own. Where a null is refused or has
/// a meaning, it is not the same as no option.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Options {
    #[serde(deserialize_with = "foreign::given")]
    depth: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    is_hidden: Option<Value>,
    /// Another spelling of `is_hidden`. This one wins.
    hidden: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    is_ignored: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    as_paths: Option<Value>,
    pattern: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    limit: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    offset: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    max_pages: Option<Value>,
}

fn flag(key: &str, value: Option<&Value>) -> Result<Option<bool>, Error> {
    value
        .map(|value| {
            value
                .as_bool()
                .ok_or_else(|| Error::tool(format!("ls: {key} must be a boolean")))
        })
        .transpose()
}

impl Options {
    /// What to walk. This checks each flag, also one that the walk does not need.
    fn walk(&self) -> Result<WalkOptions, Error> {
        let depth = self.depth.as_ref().map_or(Ok(1), |depth| {
            integer(depth)
                .and_then(|s| s.parse::<i64>().ok())
                .map(|depth| depth as usize)
                .ok_or_else(|| Error::tool("ls: depth must be a non-negative integer"))
        })?;
        let is_hidden = flag("is_hidden", self.is_hidden.as_ref())?;
        let is_ignored = flag("is_ignored", self.is_ignored.as_ref())?;
        flag("as_paths", self.as_paths.as_ref())?;
        let hidden = flag("hidden", self.hidden.as_ref())?;
        Ok(WalkOptions {
            depth,
            hidden: hidden.or(is_hidden).unwrap_or(false),
            ignored: is_ignored.unwrap_or(false),
        })
    }
}

/// An entry of `paths` that has its own options.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Place<'a> {
    #[serde(borrow, deserialize_with = "foreign::word")]
    path: Option<Cow<'a, str>>,
}

fn count(label: &str, value: &Value, min: usize, nullable: bool) -> Result<Option<usize>, Error> {
    if nullable && value.is_null() {
        return Ok(None);
    }
    integer(value)
        .map(|s| s.parse::<usize>().unwrap_or(usize::MAX))
        .filter(|n| *n >= min)
        .map(Some)
        .ok_or_else(|| {
            Error::tool(format!(
                "ls: {label} must be an int >= {min}{}, got {}",
                if nullable { " or None" } else { "" },
                crate::python_text(value)
            ))
        })
}

fn entry_name(entry: &Entry) -> Cow<'_, str> {
    let name = &entry.name;
    if name.is_empty()
        || name.starts_with(['"', '+'])
        || name.contains(|c: char| c.is_whitespace() || ('\u{1c}'..='\u{1f}').contains(&c))
    {
        json!(name).to_string().into()
    } else {
        name.into()
    }
}

fn size_label(size: u64) -> String {
    let mut n = size as f64 / 1024.0;
    let units = ["k", "M", "G", "T"];
    let mut i = 0;
    while n >= 1000.0 && i < units.len() - 1 {
        i += 1;
        n /= 1024.0;
    }
    let unit = units.get(i).unwrap_or(&"T");
    if n < 10.0 {
        format!("{n:.1}{unit}")
    } else {
        format!("{n:.0}{unit}")
    }
}

fn label(entry: &Entry, output: &mut String) {
    output.push_str(&entry_name(entry));
    if entry.directory {
        output.push('/');
        if let Some(children) = &entry.children {
            output.push_str(&format!(" {}", children.len()));
        }
    } else if entry.size >= 64 * 1024 {
        output.push(' ');
        output.push_str(&size_label(entry.size));
    }
}

fn later_label(later: &[Row<'_>]) -> String {
    let mut kinds = BTreeMap::new();
    for Row { entry, .. } in later {
        let kind = if entry.directory {
            "dirs"
        } else {
            entry
                .name
                .rfind('.')
                .filter(|i| *i != 0)
                .and_then(|i| entry.name.get(i..))
                .unwrap_or("other")
        };
        *kinds.entry(kind).or_insert(0) += 1;
    }
    let mut kinds: Vec<_> = kinds.into_iter().collect();
    kinds.sort_by(|(a, n), (b, m)| m.cmp(n).then_with(|| a.cmp(b)));
    let words: Vec<_> = kinds
        .iter()
        .take(4)
        .map(|&(kind, n)| {
            format!(
                "{n} {}",
                if kind == "dirs" && n == 1 {
                    "dir"
                } else {
                    kind
                }
            )
        })
        .collect();
    format!(
        "+{} more ({}{})",
        later.len(),
        words.join(", "),
        if kinds.len() > 4 { ", …" } else { "" }
    )
}

/// One entry of a listing. An offset counts the rows level by level, so the entries of one
/// folder are neighbours.
struct Row<'a> {
    entry: &'a Entry,
    parent: Option<usize>,
    children: Range<usize>,
    /// The page shows something in this folder.
    is_open: bool,
}

fn rows(entries: &[Entry]) -> Vec<Row<'_>> {
    let row = |parent| {
        move |entry| Row {
            entry,
            parent,
            children: 0..0,
            is_open: false,
        }
    };
    let mut rows: Vec<_> = entries.iter().map(row(None)).collect();
    let mut at = 0;
    while let Some(Row { entry, .. }) = rows.get(at) {
        let below = entry.children.as_deref().unwrap_or_default();
        let start = rows.len();
        rows.extend(below.iter().map(row(Some(at))));
        let end = rows.len();
        if let Some(row) = rows.get_mut(at) {
            row.children = start..end;
        }
        at = at.saturating_add(1);
    }
    rows
}

/// Draw the entries `level` of one folder and the open folders below it.
fn tree_lines(
    rows: &[Row<'_>],
    level: Range<usize>,
    depth: usize,
    page: &Range<usize>,
    output: &mut String,
) {
    let line = |output: &mut String| {
        output.push('\n');
        for _ in 0..depth {
            output.push_str("  ");
        }
    };
    let mut is_begun = false;
    let mut next = |output: &mut String| {
        if std::mem::replace(&mut is_begun, true) {
            output.push_str("  ");
        } else {
            line(output);
        }
    };
    let here = level.start.max(page.start)..level.end.min(page.end);
    for row in rows.get(here).unwrap_or_default() {
        if !row.is_open {
            next(output);
            label(row.entry, output);
        }
    }
    let later = rows.get(level.start.max(page.end)..level.end);
    if let Some(later) = later.filter(|later| !later.is_empty()) {
        next(output);
        output.push_str(&later_label(later));
    }
    for row in rows.get(level).unwrap_or_default() {
        if row.is_open {
            line(output);
            output.push_str(&entry_name(row.entry));
            output.push('/');
            tree_lines(
                rows,
                row.children.clone(),
                depth.saturating_add(1),
                page,
                output,
            );
        }
    }
}

fn section(
    path: &str,
    list: &Listing,
    offset: usize,
    limit: Option<usize>,
) -> (String, Option<usize>) {
    if list.entries.is_empty() {
        return (format!("{path}  empty"), None);
    }
    let mut rows = rows(&list.entries);
    let total = rows.len();
    let dirs = list.entries.iter().filter(|e| e.directory).count();
    let files = list.entries.len() - dirs;
    if offset >= total {
        return (
            format!("{path}  {dirs}d {files}f  · offset {offset} is past the last entry ({total})"),
            None,
        );
    }
    let hi = limit.map_or(total, |n| offset.saturating_add(n).min(total));
    let next = (hi < total).then_some(hi);
    let mut text = if next.is_some() || offset != 0 {
        format!("{path}  {dirs}d {files}f  {}-{hi} of {total}", offset + 1)
    } else {
        path.to_owned()
    };
    for at in offset..hi {
        let mut parent = rows.get(at).and_then(|row| row.parent);
        while let Some(row) = parent.and_then(|at| rows.get_mut(at)) {
            if row.is_open {
                break;
            }
            row.is_open = true;
            parent = row.parent;
        }
    }
    tree_lines(&rows, 0..list.entries.len(), 0, &(offset..hi), &mut text);
    (text, next)
}

fn flat_paths(root: &str, entries: &[Entry], output: &mut Vec<String>) {
    for entry in entries {
        let slash = if root.is_empty() || root.ends_with('/') {
            ""
        } else {
            "/"
        };
        let end = if entry.directory { "/" } else { "" };
        let path = [root, slash, &entry.name, end].concat();
        if let Some(children) = &entry.children {
            output.push(path.clone());
            flat_paths(&path, children, output);
        } else {
            output.push(path);
        }
    }
}

pub(crate) fn ls(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    args: &Replay,
) -> Result<Window, Error> {
    let mut opts = args.options_after(1);
    let options: Options = foreign::view(&opts);
    options.walk()?;
    let paths = if args.arg(0).is_null() {
        ".".into()
    } else {
        args.arg(0).clone()
    };
    let batch = paths.is_array();
    let specs = paths
        .as_array()
        .cloned()
        .unwrap_or_else(|| vec![paths.clone()]);
    let max_pages = page_count(options.max_pages.as_ref())?;
    let as_paths = options.as_paths == Some(Value::Bool(true));
    if as_paths && (options.limit.is_some() || options.offset.is_some()) {
        return Err(Error::tool(
            "ls: limit and offset require a text page, not as_paths=True",
        ));
    }
    if specs.is_empty() {
        return Err(Error::tool("ls `paths` must be a non-empty array of paths"));
    }
    let limit = count("limit", &options.limit.unwrap_or(json!(250)), 1, true)?;
    let raw_offset = options.offset.unwrap_or(json!(0));
    let offsets = if let Some(offsets) = raw_offset
        .as_array()
        .filter(|v| batch && v.len() == specs.len())
    {
        offsets
            .iter()
            .map(|n| count("offset", n, 0, false).map(Option::unwrap_or_default))
            .collect::<Result<Vec<_>, _>>()?
    } else {
        vec![count("offset", &raw_offset, 0, false)?.unwrap_or_default(); specs.len()]
    };
    let requests = specs
        .iter()
        .map(|spec| {
            let path = spec
                .as_str()
                .map(Cow::Borrowed)
                .or_else(|| foreign::view::<Place<'_>>(spec).path)
                .filter(|s| !s.trim().is_empty())
                .ok_or_else(|| {
                    Error::tool(
                        "ls `paths` entries must be a path string or a {\"path\": …} object",
                    )
                })?;
            let mut per_path = opts.clone();
            if let Some(per) = spec.as_object() {
                per_path.extend(per.clone());
            }
            let own: Options = foreign::view(&per_path);
            let walk = own.walk()?;
            let pattern = match own.pattern {
                None => None,
                Some(Value::String(pattern)) => Some(pattern),
                Some(_) => {
                    return Err(Error::tool("ls: `pattern` must be a glob string or None"));
                }
            };
            let grant = tools
                .policy
                .path(caller, Access::List, &path)
                .map_err(|e| Error::tool(format!("ls blocked: {e}")))?;
            Ok::<_, Error>((path.into_owned(), grant, walk, pattern))
        })
        .collect::<Result<Vec<_>, _>>()?;
    let adapter = tools
        .search
        .ok_or_else(|| Error::tool("Directory listing is not available on this host."))?;
    let listings = requests
        .iter()
        .map(|(_, grant, walk, pattern)| {
            let pattern = pattern
                .as_ref()
                .map(|p| crate::glob::Pattern::new(p))
                .transpose()?;
            let mut list = adapter.list(caller, grant, walk)?;
            sort_and_filter(&mut list.entries, tools.policy, caller, &|name| {
                pattern.as_ref().is_none_or(|p| p.matches(name))
            });
            Ok::<_, Error>(list)
        })
        .collect::<Result<Vec<_>, _>>()?;
    if let Some(activity) = tools.activity {
        activity.listing(
            caller,
            &listings,
            &requests
                .iter()
                .map(|(_, _, _, pattern)| pattern.clone())
                .collect::<Vec<_>>(),
        );
    }
    if as_paths {
        let mut out = Vec::new();
        for (request, listing) in requests.iter().zip(listings) {
            flat_paths(&request.0, &listing.entries, &mut out);
        }
        return Ok(Window::Value(out.into()));
    }
    let is_window = options.max_pages.is_some();
    let window_limit = if is_window {
        limit.zip(max_pages).map(|(a, b)| a.saturating_mul(b))
    } else {
        limit
    };
    let (texts, cursors): (Vec<_>, Vec<_>) = listings
        .iter()
        .zip(offsets)
        .map(|(list, offset)| section(&tools.path_label(&list.path), list, offset, window_limit))
        .unzip();
    let mut text = texts.join("\n\n");
    let cursor = if batch {
        let offsets = cursors
            .iter()
            .map(|at| at.map(crate::shell::wide))
            .collect();
        Some(PageReplyNextOffset::List(offsets))
    } else {
        let first = cursors.first().copied().flatten();
        first.map(|at| PageReplyNextOffset::Number(crate::shell::wide(at)))
    };
    let all = Replay::new("ls", vec![paths.clone()], opts.clone());
    let active: Vec<_> = specs
        .into_iter()
        .zip(cursors)
        .filter_map(|(spec, at)| Some((spec, at?)))
        .collect();
    if is_window {
        if let Some(n) = max_pages
            && let Some((_, first)) = active.first()
        {
            let start = if batch {
                String::new()
            } else {
                format!("resume at offset {first}, ")
            };
            text.push_str(&format!("\n… stopped after {n} pages — more entries remain. {start}increase max_pages or remove the limit."));
        }
        return Ok(Window::text(text));
    }
    let next = if active.is_empty() {
        None
    } else if batch {
        let (specs, offsets): (Vec<_>, Vec<_>) = active.into_iter().unzip();
        opts.insert("offset".into(), json!(offsets));
        Some(Replay::new("ls", vec![Value::Array(specs)], opts))
    } else {
        opts.insert("offset".into(), json!(cursor));
        Some(Replay::new("ls", vec![paths], opts))
    };
    Ok(Window::Page(Box::new(Page {
        text,
        cursor,
        next,
        all,
        data: BTreeMap::new(),
    })))
}

/// Listing and search data are facts from the host. A tool cannot use a listing
/// or a match to bypass a live policy check.
pub trait Search {
    fn list(
        &self,
        caller: &Caller,
        root: &PathGrant,
        options: &WalkOptions,
    ) -> Result<Listing, Error>;
    fn candidates(
        &self,
        caller: &Caller,
        roots: &[PathGrant],
        options: &crate::GrepSpec,
    ) -> Result<crate::Candidates, Error>;
    /// The binary files that the last call of `candidates` left out.
    fn binary(&self, _options: &crate::GrepSpec) -> Vec<crate::Candidate> {
        Vec::new()
    }
    /// The model opened or attached this file. A host can rank it higher.
    fn accessed(&self, _path: &str) {}
    /// A tool wrote this file. A host index must show the change to the next search.
    fn changed(&self, _path: &str) {}
}
