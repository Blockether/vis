use crate::{Access, Caller, Error, PathGrant, Policy};
use serde_json::Value;
use std::{borrow::Cow, collections::BTreeMap, ops::Range};
use vis_guest::runtime::services::{
    Answer, Extent,
    files::{Ls, WalkOptions},
};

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

fn entry_name(entry: &Entry) -> Cow<'_, str> {
    let name = &entry.name;
    if name.is_empty()
        || name.starts_with(['"', '+'])
        || name.contains(|c: char| c.is_whitespace() || ('\u{1c}'..='\u{1f}').contains(&c))
    {
        Value::from(name.as_str()).to_string().into()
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

/// Write the entries of one folder. Gives the offset of the first entry that is left out.
fn section(
    path: &str,
    list: &Listing,
    offset: usize,
    limit: Option<usize>,
    text: &mut String,
) -> Option<usize> {
    text.push_str(path);
    if list.entries.is_empty() {
        text.push_str("  empty");
        return None;
    }
    let mut rows = rows(&list.entries);
    let total = rows.len();
    let dirs = list.entries.iter().filter(|e| e.directory).count();
    let files = list.entries.len() - dirs;
    if offset >= total {
        text.push_str(&format!(
            "  {dirs}d {files}f  · offset {offset} is past the last entry ({total})"
        ));
        return None;
    }
    let hi = limit.map_or(total, |n| offset.saturating_add(n).min(total));
    let next = (hi < total).then_some(hi);
    if next.is_some() || offset != 0 {
        text.push_str(&format!(
            "  {dirs}d {files}f  {}-{hi} of {total}",
            offset + 1
        ));
    }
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
    tree_lines(&rows, 0..list.entries.len(), 0, &(offset..hi), text);
    next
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

pub(crate) fn ls(tools: &crate::Tools<'_>, caller: &Caller, call: &Ls) -> Result<Answer, Error> {
    let grants = call
        .places
        .iter()
        .map(|place| {
            let grant = tools.policy.path(caller, Access::List, &place.path);
            grant.map_err(|error| Error::tool(format!("ls blocked: {error}")))
        })
        .collect::<Result<Vec<_>, _>>()?;
    let adapter = tools
        .search
        .ok_or_else(|| Error::tool("Directory listing is not available on this host."))?;
    let listings = call
        .places
        .iter()
        .zip(&grants)
        .map(|(place, grant)| {
            let pattern = place.pattern.as_deref();
            let pattern = pattern.map(crate::glob::Pattern::new).transpose()?;
            let mut list = adapter.list(caller, grant, &place.walk)?;
            sort_and_filter(&mut list.entries, tools.policy, caller, &|name| {
                pattern.as_ref().is_none_or(|p| p.matches(name))
            });
            Ok(list)
        })
        .collect::<Result<Vec<_>, Error>>()?;
    if let Some(activity) = tools.activity {
        activity.call(caller, crate::activity_rows::listing(&listings));
    }
    if call.is_paths {
        let mut out = Vec::new();
        for (place, listing) in call.places.iter().zip(&listings) {
            flat_paths(&place.path, &listing.entries, &mut out);
        }
        return Ok(Answer::Paths(out));
    }
    let pages = call.extent.pages();
    let limit = call.limit.filter(|_| call.extent != Extent::Whole);
    let limit = limit.map(|limit| limit.saturating_mul(pages));
    let mut text = String::new();
    let mut resume = None;
    for (list, place) in listings.iter().zip(&call.places) {
        if !text.is_empty() {
            text.push_str("\n\n");
        }
        let next = section(
            &tools.path_label(&list.path),
            list,
            place.offset,
            limit,
            &mut text,
        );
        resume = resume.or(next);
    }
    if let (Extent::Pages(_), Some(first)) = (call.extent, resume) {
        let start = if call.is_list {
            String::new()
        } else {
            format!("resume at offset {first}, ")
        };
        text.push_str(&format!("\n… stopped after {pages} pages — more entries remain. {start}increase max_pages or remove the limit."));
    }
    Ok(Answer::Text(text))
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
