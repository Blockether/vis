//! Render the user manual: `cargo run --bin vis-manual -- <out-dir>`.
//!
//! Inputs: the Markdown pages, `site.json` and `assets/` in `resources/vis-docs`,
//! and the manual pages of installed runtime packages (`--packages`).
//! Output: one HTML page for each page, alias files, `assets/` with
//! `assets/search.json`, and a `SOURCE` file with the manual source ID.
//! The gateway serves these files under `/docs`.
//!
//! With `--public`, the output is the static part of the public docs site
//! (`apps/vis-docs`): relative links, linked styles and scripts, the Extension
//! Center links, `index.html` and `openapi.json`. It has no alias files and no
//! `SOURCE` file. `--source-json <file>` writes the page list that `build.mjs` reads.

#![cfg_attr(
    not(test),
    deny(
        clippy::unwrap_used,
        clippy::expect_used,
        clippy::panic,
        clippy::unreachable,
        clippy::string_slice
    )
)]

use std::cell::RefCell;
use std::collections::{BTreeMap, BTreeSet};
use std::fmt::Write as _;
use std::fs;
use std::path::{Component, Path, PathBuf};
use std::process::Command;

use serde_json::Value;

use vis_dev::openapi;

use crate::manual_md::{RawHtml, rewrite_links as rewrite_md_links, to_html_with};

const PAGE_LIMIT: u64 = 128 * 1024;
const PACKAGE_LIMIT: u64 = 2 * 1024 * 1024;
const RUNTIME_SECTION: &str = "Runtime manuals";

type Result<T> = std::result::Result<T, String>;

#[derive(Debug, Clone)]
struct Toc {
    level: u8,
    id: String,
    text: String,
}

#[derive(Debug, Clone)]
struct Page {
    slug: String,
    title: String,
    label: Option<String>,
    section: Option<String>,
    group: Option<String>,
    blurb: String,
    intro: bool,
    md: String,
    html: String,
    toc: Vec<Toc>,
    runtime: bool,
}

#[derive(Debug)]
struct Site {
    info: Value,
    title: String,
    repo: Option<String>,
    pages: Vec<Page>,
    aliases: BTreeMap<String, String>,
}

struct Options {
    out: PathBuf,
    docs: PathBuf,
    packages: Option<PathBuf>,
    source: Option<String>,
    public: bool,
    source_json: Option<PathBuf>,
}

/// Where the pages are served.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Mode {
    /// The gateway serves the pages under `/docs`.
    Gateway,
    /// The public docs site serves the pages at the site root.
    Public,
}

impl Mode {
    fn asset(self, rel: &str) -> String {
        match self {
            Self::Gateway => format!("/docs/assets/{rel}"),
            Self::Public => format!("assets/{rel}"),
        }
    }

    fn href(self, slug: &str) -> String {
        match self {
            Self::Gateway => format!("/docs/{slug}"),
            Self::Public => format!("{slug}.html"),
        }
    }
}

mod manual_md;

fn main() -> std::io::Result<()> {
    vis_dev::run(|root, args| run(root, args).map_err(std::io::Error::other))
}

/// Run the `manual` task.
fn run(root: &Path, args: &[&str]) -> Result<()> {
    let options = parse_args(root, args)?;
    let site = collect(&options.docs, options.packages.as_deref())?;
    if options.public {
        write_public(root, &options.out, &options.docs, &site)?;
    } else {
        let source = match options.source {
            Some(source) => source,
            None => manual_id(root)?,
        };
        write_site(&options.out, &options.docs, &site, &source)?;
    }
    if let Some(path) = &options.source_json {
        write_file(path, source_json(&site).as_bytes())?;
    }
    println!(
        "Manual: {} pages in {}",
        site.pages.len(),
        options.out.display()
    );
    Ok(())
}

fn parse_args(root: &Path, args: &[&str]) -> Result<Options> {
    let mut out = None;
    let mut docs = root.join("resources/vis-docs");
    let mut packages = None;
    let mut source = None;
    let mut public = false;
    let mut source_json = None;
    let mut rest = args.iter();
    while let Some(arg) = rest.next() {
        let mut value = || {
            rest.next()
                .map(|value| (*value).to_owned())
                .ok_or_else(|| format!("{arg} needs a value"))
        };
        match *arg {
            "--docs" => docs = PathBuf::from(value()?),
            "--packages" => packages = Some(PathBuf::from(value()?)),
            "--source" => source = Some(value()?),
            "--source-json" => source_json = Some(PathBuf::from(value()?)),
            "--public" => public = true,
            other if !other.starts_with("--") && out.is_none() => out = Some(PathBuf::from(other)),
            other => return Err(format!("Unknown manual argument: {other}")),
        }
    }
    let out = out.ok_or_else(|| {
        "usage: vis-manual <out-dir> [--docs <dir>] [--packages <dir>] [--source <id>] \
         [--public] [--source-json <file>]"
            .to_owned()
    })?;
    Ok(Options {
        out,
        docs,
        packages,
        source,
        public,
        source_json,
    })
}

fn manual_id(root: &Path) -> Result<String> {
    let output = Command::new(root.join("tools/release/manual-id"))
        .current_dir(root)
        .output()
        .map_err(|error| format!("Cannot run tools/release/manual-id: {error}"))?;
    if !output.status.success() {
        return Err("tools/release/manual-id failed".to_owned());
    }
    Ok(String::from_utf8_lossy(&output.stdout).trim().to_owned())
}

fn read_text(path: &Path) -> Result<String> {
    fs::read_to_string(path).map_err(|error| format!("Cannot read {}: {error}", path.display()))
}

fn string(value: &Value, key: &str) -> Option<String> {
    value.get(key).and_then(Value::as_str).map(str::to_owned)
}

// Text helpers that match the page contract of the manual.

/// Escape `&`, `<` and `>`. Page chrome does not escape quotes.
fn esc(text: &str) -> String {
    text.replace('&', "&amp;")
        .replace('<', "&lt;")
        .replace('>', "&gt;")
}

fn strip_tags(text: &str) -> String {
    let mut out = String::with_capacity(text.len());
    let mut rest = text;
    while let Some(open) = rest.find('<') {
        let (before, tail) = rest.split_at(open);
        out.push_str(before);
        // A tag needs at least one character before its closing `>`.
        match tail.get(1..).and_then(|after| after.find('>')) {
            Some(close) if close > 0 => rest = tail.get(close.saturating_add(2)..).unwrap_or(""),
            _ => {
                out.push('<');
                rest = tail.get(1..).unwrap_or("");
            }
        }
    }
    out.push_str(rest);
    let out = out
        .replace("&amp;", "&")
        .replace("&lt;", "<")
        .replace("&gt;", ">");
    trim_space(&out).to_owned()
}

/// Trim whitespace in the same way as the page contract: ASCII spaces and controls,
/// and the Unicode separators that are not no-break spaces.
fn trim_space(text: &str) -> &str {
    text.trim_matches(|c: char| {
        c.is_whitespace() && !matches!(c, '\u{a0}' | '\u{2007}' | '\u{202f}')
    })
}

fn is_regex_space(c: char) -> bool {
    matches!(c, ' ' | '\t' | '\n' | '\u{b}' | '\u{c}' | '\r')
}

fn collapse_space(text: &str) -> String {
    let mut out = String::with_capacity(text.len());
    let mut space = false;
    for c in text.chars() {
        if is_regex_space(c) {
            if !space {
                out.push(' ');
            }
            space = true;
        } else {
            out.push(c);
            space = false;
        }
    }
    out
}

fn slugify(text: &str) -> String {
    let lower = strip_tags(text).to_lowercase();
    let mut out = String::with_capacity(lower.len());
    let mut dash = false;
    for c in lower.chars() {
        if c.is_ascii_lowercase() || c.is_ascii_digit() {
            out.push(c);
            dash = false;
        } else if !dash {
            out.push('-');
            dash = true;
        }
    }
    out.trim_matches('-').to_owned()
}

fn is_line_end(c: char) -> bool {
    matches!(c, '\n' | '\r' | '\u{85}' | '\u{2028}' | '\u{2029}')
}

/// Find `<h2>`/`<h3>` headings with one-line content: `(start, end, level, inner)`.
fn headings(html: &str, with_id: bool) -> Vec<(usize, usize, u8, String, String)> {
    let mut found = Vec::new();
    let mut from = 0;
    while let Some(offset) = html.get(from..).and_then(|rest| rest.find("<h")) {
        let start = from.saturating_add(offset);
        from = start.saturating_add(2);
        let Some(level) = html.get(from..from.saturating_add(1)) else {
            break;
        };
        let level = match level {
            "2" => 2,
            "3" => 3,
            _ => continue,
        };
        let after = from.saturating_add(1);
        let (id, inner_start) = if with_id {
            let Some(rest) = html.get(after..) else {
                break;
            };
            let Some(tail) = rest.strip_prefix(" id=\"") else {
                continue;
            };
            let Some(close) = tail.find('"') else {
                continue;
            };
            let id = tail.get(..close).unwrap_or_default();
            if id.is_empty() {
                continue;
            }
            let Some(next) = tail.get(close..) else {
                continue;
            };
            if !next.starts_with("\">") {
                continue;
            }
            (
                id.to_owned(),
                after
                    .saturating_add(" id=\"".len())
                    .saturating_add(close)
                    .saturating_add(2),
            )
        } else {
            if html.get(after..after.saturating_add(1)) != Some(">") {
                continue;
            }
            (String::new(), after.saturating_add(1))
        };
        let Some(body) = html.get(inner_start..) else {
            break;
        };
        // The content stops at the first closing heading tag on the same line.
        let mut end = None;
        for (index, c) in body.char_indices() {
            if is_line_end(c) {
                break;
            }
            if c == '<' {
                let tag = body.get(index..index.saturating_add(5));
                if tag == Some("</h2>") || tag == Some("</h3>") {
                    end = Some(index);
                    break;
                }
            }
        }
        let Some(end) = end else {
            continue;
        };
        let inner = body.get(..end).unwrap_or_default().to_owned();
        let stop = inner_start.saturating_add(end).saturating_add(5);
        found.push((start, stop, level, id, inner));
        from = stop;
    }
    found
}

/// Give each `##` and `###` heading an anchor. Return the page and its table of contents.
fn anchors_toc(html: &str) -> (String, Vec<Toc>) {
    let mut out = String::with_capacity(html.len().saturating_add(1024));
    let mut toc = Vec::new();
    let mut last = 0;
    for (start, stop, level, _, inner) in headings(html, false) {
        out.push_str(html.get(last..start).unwrap_or_default());
        let id = slugify(&inner);
        let _ = write!(
            out,
            "<h{level} id=\"{id}\"><a class=\"anchor\" href=\"#{id}\">{inner}</a></h{level}>"
        );
        toc.push(Toc {
            level,
            id,
            text: strip_tags(&inner),
        });
        last = stop;
    }
    out.push_str(html.get(last..).unwrap_or_default());
    (out, toc)
}

fn first_h1(markdown: &str) -> Option<String> {
    markdown
        .lines()
        .find_map(|line| line.strip_prefix("# ").map(|title| title.trim().to_owned()))
}

// Collect the pages.

fn collect(docs: &Path, packages: Option<&Path>) -> Result<Site> {
    let site_json: Value = serde_json::from_str(&read_text(&docs.join("site.json"))?)
        .map_err(|error| format!("Malformed site.json: {error}"))?;
    let info = site_json
        .get("site")
        .ok_or_else(|| "site.json has no site".to_owned())?;
    let nav = site_json
        .get("nav")
        .and_then(Value::as_array)
        .ok_or_else(|| "site.json has no nav".to_owned())?;
    let mut pages = Vec::new();
    for module in nav {
        let section = string(module, "section");
        let intro = module
            .get("is-intro")
            .and_then(Value::as_bool)
            .unwrap_or(false);
        let groups: Vec<(Option<String>, &Value)> = match module.get("groups") {
            Some(Value::Array(groups)) => groups
                .iter()
                .map(|group| (string(group, "group"), group))
                .collect(),
            _ => vec![(None, module)],
        };
        for (group, holder) in groups {
            let rows = holder
                .get("pages")
                .and_then(Value::as_array)
                .ok_or_else(|| "A site.json module or group has no pages".to_owned())?;
            for row in rows {
                let slug = string(row, "page")
                    .ok_or_else(|| "A site.json page has no page name".to_owned())?;
                let markdown = read_text(&docs.join(format!("{slug}.md")))?;
                let (html, toc) =
                    anchors_toc(&to_html_with(&markdown, RawHtml::Keep, &str::to_owned));
                let title = string(row, "title")
                    .or_else(|| first_h1(&markdown))
                    .unwrap_or_else(|| slug.clone());
                pages.push(Page {
                    slug,
                    title,
                    label: string(row, "label"),
                    section: section.clone(),
                    group: group.clone(),
                    blurb: string(row, "blurb").unwrap_or_default(),
                    intro,
                    md: markdown,
                    html,
                    toc,
                    runtime: false,
                });
            }
        }
    }
    let named: BTreeSet<&str> = pages.iter().map(|page| page.slug.as_str()).collect();
    let mut unnavigated = Vec::new();
    for entry in fs::read_dir(docs).map_err(|error| format!("Cannot read docs: {error}"))? {
        let entry = entry.map_err(|error| format!("Cannot read docs: {error}"))?;
        let name = entry.file_name().to_string_lossy().into_owned();
        if let Some(slug) = name.strip_suffix(".md")
            && !named.contains(slug)
        {
            unnavigated.push(slug.to_owned());
        }
    }
    if !unnavigated.is_empty() {
        unnavigated.sort();
        return Err(format!(
            "site.json does not navigate to these pages: {}",
            unnavigated.join(", ")
        ));
    }
    let core: BTreeMap<String, BTreeSet<String>> = pages
        .iter()
        .map(|page| {
            (
                page.slug.clone(),
                page.toc.iter().map(|row| row.id.clone()).collect(),
            )
        })
        .collect();
    let mut aliases = BTreeMap::new();
    if let Some(packages) = packages {
        let (runtime, runtime_aliases) = runtime_pages(packages, &core)?;
        pages.extend(runtime);
        aliases = runtime_aliases;
    }
    Ok(Site {
        info: info.clone(),
        title: string(info, "title").unwrap_or_default(),
        repo: string(info, "repo"),
        pages,
        aliases,
    })
}

// Runtime package manuals.

fn package_dirs(packages: &Path) -> Result<Vec<PathBuf>> {
    let mut dirs = Vec::new();
    let read = |dir: &Path| -> Result<Vec<PathBuf>> {
        let mut entries: Vec<PathBuf> = fs::read_dir(dir)
            .map_err(|error| format!("Cannot read {}: {error}", dir.display()))?
            .filter_map(|entry| entry.ok().map(|entry| entry.path()))
            .filter(|path| path.is_dir())
            .collect();
        entries.sort();
        Ok(entries)
    };
    for id_dir in read(packages)? {
        if id_dir.join("vis-runtime.json").is_file() {
            dirs.push(id_dir);
            continue;
        }
        for version in read(&id_dir)? {
            if version.join("vis-runtime.json").is_file() {
                dirs.push(version);
            }
        }
    }
    Ok(dirs)
}

#[expect(
    clippy::filetype_is_file,
    reason = "accept only regular files, not links or devices"
)]
fn read_page(root: &Path, relative: &str, limit: u64) -> Result<String> {
    let path = Path::new(relative);
    if path
        .components()
        .any(|part| !matches!(part, Component::Normal(_)))
    {
        return Err("Keep each manual file inside the package.".to_owned());
    }
    let file = root.join(path);
    let meta = fs::symlink_metadata(&file)
        .map_err(|error| format!("Cannot read {}: {error}", file.display()))?;
    if !meta.file_type().is_file() {
        return Err("Use regular Markdown files, not links.".to_owned());
    }
    if meta.len() > limit {
        return Err(
            "Keep each page at or below 128 KiB and the manual at or below 2 MiB.".to_owned(),
        );
    }
    read_text(&file)
}

struct RuntimeRow {
    handle: String,
    slug: String,
    title: String,
    blurb: String,
    label: Option<String>,
    aliases: Vec<String>,
    markdown: String,
    anchors: BTreeSet<String>,
}

fn link_target(dest: &str) -> Option<(Option<&str>, Option<&str>)> {
    let (name, frag) = match dest.split_once('#') {
        Some((name, frag)) => (name, Some(frag)),
        None => (dest, None),
    };
    let name = if name.is_empty() {
        None
    } else {
        let slug = name.strip_suffix(".md")?;
        let mut chars = slug.chars();
        let first = chars.next()?;
        let valid = first.is_ascii_lowercase()
            && slug.len() <= 63
            && chars.all(|c| c.is_ascii_lowercase() || c.is_ascii_digit() || c == '-');
        if !valid {
            return None;
        }
        Some(slug)
    };
    if let Some(frag) = frag
        && (frag.is_empty()
            || !frag
                .chars()
                .all(|c| c.is_ascii_lowercase() || c.is_ascii_digit() || c == '-'))
    {
        return None;
    }
    Some((name, frag))
}

fn https_link(dest: &str) -> bool {
    dest.strip_prefix("https://").is_some_and(|rest| {
        let host = rest.split(['/', '?', '#']).next().unwrap_or_default();
        !host.is_empty() && !host.contains('@')
    })
}

type RuntimePages = (Vec<Page>, BTreeMap<String, String>);

fn runtime_pages(
    packages: &Path,
    core: &BTreeMap<String, BTreeSet<String>>,
) -> Result<RuntimePages> {
    let mut pages = Vec::new();
    let mut alias_rows: Vec<(String, String)> = Vec::new();
    for dir in package_dirs(packages)? {
        let descriptor: Value = serde_json::from_str(&read_text(&dir.join("vis-runtime.json"))?)
            .map_err(|error| format!("Malformed package descriptor: {error}"))?;
        let Some(rows) = descriptor
            .get("docs")
            .and_then(|docs| docs.get("pages"))
            .and_then(Value::as_array)
        else {
            continue;
        };
        let id = string(&descriptor, "id").unwrap_or_default();
        let version = string(&descriptor, "version").unwrap_or_default();
        let display = string(&descriptor, "display_name").unwrap_or_else(|| id.clone());
        let group = format!("{display} ({id} {version})");
        let mut left = PACKAGE_LIMIT;
        let mut local = Vec::new();
        for row in rows {
            let slug = string(row, "slug").ok_or("A manual page has no slug")?;
            let path = string(row, "path").ok_or("A manual page has no path")?;
            let markdown = read_page(&dir, &path, PAGE_LIMIT.min(left))?;
            left = left.saturating_sub(u64::try_from(markdown.len()).unwrap_or(u64::MAX));
            let (_, toc) = anchors_toc(&to_html_with(&markdown, RawHtml::Escape, &str::to_owned));
            local.push(RuntimeRow {
                handle: format!("runtime.{id}.{slug}"),
                slug,
                title: string(row, "title").unwrap_or_default(),
                blurb: string(row, "blurb").unwrap_or_default(),
                label: string(row, "label"),
                aliases: row
                    .get("aliases")
                    .and_then(Value::as_array)
                    .map(|rows| {
                        rows.iter()
                            .filter_map(|alias| alias.as_str().map(str::to_owned))
                            .collect()
                    })
                    .unwrap_or_default(),
                markdown,
                anchors: toc.into_iter().map(|row| row.id).collect(),
            });
        }
        for row in &local {
            let problems = RefCell::new(Vec::new());
            let rewrite = |dest: &str| -> String {
                let Some((name, frag)) =
                    link_target(dest).filter(|(n, f)| n.is_some() || f.is_some())
                else {
                    if !https_link(dest) {
                        problems.borrow_mut().push(format!(
                            "Link to a manual page, an anchor, or an HTTPS address: {dest}"
                        ));
                    }
                    return dest.to_owned();
                };
                let target: Option<(String, &BTreeSet<String>)> = match name {
                    Some(name) => local
                        .iter()
                        .find(|other| other.slug == name)
                        .map(|other| (other.handle.clone(), &other.anchors))
                        .or_else(|| core.get(name).map(|anchors| (name.to_owned(), anchors))),
                    None => Some((row.handle.clone(), &row.anchors)),
                };
                match target {
                    Some((handle, anchors)) if frag.is_none_or(|frag| anchors.contains(frag)) => {
                        let mut out = String::new();
                        if name.is_some() {
                            out.push_str(&handle);
                            out.push_str(".md");
                        }
                        if let Some(frag) = frag {
                            out.push('#');
                            out.push_str(frag);
                        }
                        out
                    }
                    _ => {
                        // The runtime package owns this text. Keep the page and its link.
                        eprintln!(
                            "warning: {}: link to an unknown manual page or anchor: {dest}",
                            row.handle
                        );
                        dest.to_owned()
                    }
                }
            };
            let (html, toc) = anchors_toc(&to_html_with(&row.markdown, RawHtml::Escape, &rewrite));
            let md = rewrite_md_links(&row.markdown, &rewrite);
            let mut seen = BTreeSet::new();
            let mut problems = problems.into_inner();
            problems.retain(|problem| seen.insert(problem.clone()));
            if !problems.is_empty() {
                // A runtime package page with a link that is not HTTPS is left out.
                eprintln!("warning: left out {}: {}", row.handle, problems.join("; "));
                continue;
            }
            for alias in &row.aliases {
                alias_rows.push((alias.clone(), row.handle.clone()));
            }
            pages.push(Page {
                slug: row.handle.clone(),
                title: row.title.clone(),
                label: row.label.clone(),
                section: Some(RUNTIME_SECTION.to_owned()),
                group: Some(group.clone()),
                blurb: row.blurb.clone(),
                intro: false,
                md,
                html,
                toc,
                runtime: true,
            });
        }
    }
    let mut counts: BTreeMap<&str, usize> = BTreeMap::new();
    for (alias, _) in &alias_rows {
        let count = counts.entry(alias.as_str()).or_default();
        *count = count.saturating_add(1);
    }
    let aliases = alias_rows
        .iter()
        .filter(|(alias, _)| counts.get(alias.as_str()) == Some(&1) && !core.contains_key(alias))
        .cloned()
        .collect();
    Ok((pages, aliases))
}

// Page HTML.

/// Rewrite relative `*.md` links and `assets/` paths in a page body.
fn rewrite_links(html: &str, mode: Mode) -> String {
    let mut out = String::with_capacity(html.len());
    let mut rest = html;
    while let Some(at) = rest.find("href=\"") {
        let value_start = at.saturating_add(6);
        let (before, tail) = rest.split_at(value_start);
        out.push_str(before);
        let Some(close) = tail.find('"') else {
            rest = tail;
            continue;
        };
        let value = tail.get(..close).unwrap_or_default();
        out.push_str(&rewrite_md(value, mode).unwrap_or_else(|| value.to_owned()));
        rest = tail.get(close..).unwrap_or_default();
    }
    out.push_str(rest);
    rewrite_assets(&out, mode)
}

fn rewrite_md(value: &str, mode: Mode) -> Option<String> {
    let first = value.chars().next()?;
    if matches!(first, '#' | ':' | '/') {
        return None;
    }
    let mut from = 1;
    while let Some(offset) = value.get(from..).and_then(|rest| rest.find(".md")) {
        let at = from.saturating_add(offset);
        let slug = value.get(..at).unwrap_or_default();
        if slug.contains(':') {
            return None;
        }
        let tail = value.get(at.saturating_add(3)..).unwrap_or_default();
        if tail.is_empty() || tail.starts_with('#') {
            return Some(format!("{}{tail}", mode.href(slug)));
        }
        from = at.saturating_add(1);
    }
    None
}

fn rewrite_assets(html: &str, mode: Mode) -> String {
    let mut out = String::with_capacity(html.len());
    let mut rest = html;
    loop {
        let src = rest.find("src=\"assets/");
        let link = rest.find("href=\"assets/");
        let (at, prefix) = match (src, link) {
            (Some(s), Some(h)) if s < h => (s, "src=\""),
            (_, Some(h)) => (h, "href=\""),
            (Some(s), None) => (s, "src=\""),
            (None, None) => break,
        };
        let value_start = at
            .saturating_add(prefix.len())
            .saturating_add("assets/".len());
        let tail = rest.get(value_start..).unwrap_or_default();
        match tail.find('"') {
            Some(close) if close > 0 => {
                out.push_str(rest.get(..at).unwrap_or_default());
                out.push_str(prefix);
                out.push_str(&mode.asset(tail.get(..close).unwrap_or_default()));
                rest = tail.get(close..).unwrap_or_default();
            }
            _ => {
                out.push_str(rest.get(..value_start).unwrap_or_default());
                rest = tail;
            }
        }
    }
    out.push_str(rest);
    out
}

/// The Extension Center link: the section that it ends and its title.
fn extension_center(site: &Site) -> Option<(&str, &str)> {
    let center = site.info.get("extension-center")?;
    Some((
        center.get("section")?.as_str()?,
        center.get("title")?.as_str()?,
    ))
}

fn quickstart_links(out: &mut String, page: &Page, mode: Mode, links: &Value) {
    let href = mode.href(&page.slug);
    for heading in &page.toc {
        if let Some(label) = string(links, &heading.id) {
            out.push_str(&format!(
                "<a data-step href=\"{href}#{}\">{}</a>",
                heading.id,
                esc(&label)
            ));
        }
    }
}

fn page_link(out: &mut String, page: &Page, active: &str, mode: Mode) {
    let class = if page.slug == active {
        " class=\"active\""
    } else {
        ""
    };
    let _ = write!(
        out,
        "<a href=\"{}\"{class}>{}</a>",
        mode.href(&page.slug),
        esc(page.label.as_deref().unwrap_or(&page.title))
    );
}

fn nav_html(site: &Site, active: &str, mode: Mode) -> String {
    let mut sections: Vec<Option<&str>> = vec![None];
    for page in &site.pages {
        if let Some(section) = page.section.as_deref()
            && !sections.contains(&Some(section))
        {
            sections.push(Some(section));
        }
    }
    let mut out = String::from("<nav class=\"nav\">");
    let mut more = false;
    for section in sections {
        let pages: Vec<&Page> = site
            .pages
            .iter()
            .filter(|page| page.section.as_deref() == section)
            .collect();
        if pages.is_empty() {
            continue;
        }
        if !more && !pages.iter().any(|page| page.intro) && site.pages.iter().any(|page| page.intro)
        {
            more = true;
            let open = if site
                .pages
                .iter()
                .any(|page| !page.intro && page.slug == active)
            {
                " open"
            } else {
                ""
            };
            out.push_str("<details class=\"more-guides\"");
            out.push_str(open);
            out.push_str("><summary>More guides</summary>");
        }
        if let Some(section) = section {
            let _ = write!(out, "<div class=\"nav-sec\">{}</div>", esc(section));
        }
        let mut runs: Vec<Vec<&Page>> = Vec::new();
        for page in pages {
            match runs.last_mut() {
                Some(run) if run.first().map(|first| &first.group) == Some(&page.group) => {
                    run.push(page);
                }
                _ => runs.push(vec![page]),
            }
        }
        for run in runs {
            let group = run.first().and_then(|page| page.group.as_deref());
            if let Some(group) = group {
                let open = if run.iter().any(|page| page.slug == active) {
                    " open"
                } else {
                    ""
                };
                let _ = write!(
                    out,
                    "<details class=\"nav-grp\"{open}><summary>{}</summary>",
                    esc(group)
                );
            }
            for page in run {
                if page.slug == "quickstart"
                    && let Some(links) = site.info.get("quickstart-links")
                {
                    quickstart_links(&mut out, page, mode, links);
                    continue;
                }
                page_link(&mut out, page, active, mode);
            }
            if group.is_some() {
                out.push_str("</details>");
            }
        }
        // The catalog exists only on the public site. Its link ends the
        // section that `extension-center` names.
        if mode == Mode::Public
            && let Some((center, title)) = extension_center(site)
            && section == Some(center)
        {
            let _ = write!(out, "<a href=\"/extensions/\">{}</a>", esc(title));
        }
    }
    if more {
        out.push_str("</details>");
    }
    out.push_str("</nav>");
    out
}

fn toc_html(toc: &[Toc]) -> String {
    if toc.is_empty() {
        return "<div></div>".to_owned();
    }
    let mut out = String::from("<aside class=\"toc\"><div class=\"lbl\">On this page</div>");
    for row in toc {
        let _ = write!(
            out,
            "<a class=\"lvl-{}\" href=\"#{}\">{}</a>",
            row.level,
            row.id,
            esc(&row.text)
        );
    }
    out.push_str("</aside>");
    out
}

struct Chrome {
    mode: Mode,
    css: String,
    script: String,
}

const SEARCH_ICON: &str = "<svg width=\"20\" height=\"20\" viewBox=\"0 0 24 24\" fill=\"none\" stroke=\"currentColor\" \
stroke-width=\"2\" stroke-linecap=\"round\" stroke-linejoin=\"round\" aria-hidden=\"true\">\
<circle cx=\"11\" cy=\"11\" r=\"8\"/><path d=\"m21 21-4.3-4.3\"/></svg>";

const CENTER_ICON: &str = r#"<svg width="22" height="22" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" aria-hidden="true"><path d="M2 7 12 2l10 5v10l-10 5-10-5ZM2 7l10 5 10-5M12 12v10"/><path class="cut" fill="currentColor" stroke="none" d="m6 5 3-1.5 10 5V14l-3 1.5V10Z"/></svg>"#;

const GITHUB_ICON: &str = "<svg width=\"20\" height=\"20\" viewBox=\"0 0 16 16\" fill=\"currentColor\" aria-hidden=\"true\">\
<path d=\"M8 0C3.58 0 0 3.58 0 8c0 3.54 2.29 6.53 5.47 7.59.4.07.55-.17.55-.38 0-.19-.01-.82-.01-1.49-2.01.37-2.53-.49-2.69-.94-.09-.23-.48-.94-.82-1.13-.28-.15-.68-.52-.01-.53.63-.01 1.08.58 1.23.82.72 1.21 1.87.87 2.33.66.07-.52.28-.87.51-1.07-1.78-.2-3.64-.89-3.64-3.95 0-.87.31-1.59.82-2.15-.08-.2-.36-1.02.08-2.12 0 0 .67-.21 2.2.82.64-.18 1.32-.27 2-.27.68 0 1.36.09 2 .27 1.53-1.04 2.2-.82 2.2-.82.44 1.1.16 1.92.08 2.12.51.56.82 1.27.82 2.15 0 3.07-1.87 3.75-3.65 3.95.29.25.54.73.54 1.48 0 1.07-.01 1.93-.01 2.2 0 .21.15.46.55.38A8.013 8.013 0 0 0 16 8c0-4.42-3.58-8-8-8z\"/>\
</svg>";

fn page_html(site: &Site, chrome: &Chrome, page: &Page) -> String {
    let mode = chrome.mode;
    let asset = |rel: &str| mode.asset(rel);
    let href = |slug: &str| mode.href(slug);
    let site_title = esc(&site.title);
    let mut out = String::with_capacity(
        page.html
            .len()
            .saturating_add(chrome.css.len())
            .saturating_add(64 * 1024),
    );
    out.push_str("<!doctype html><html lang=\"en\"><head><meta charset=\"utf-8\">");
    out.push_str("<meta name=\"viewport\" content=\"width=device-width,initial-scale=1");
    out.push_str(",maximum-scale=1,user-scalable=no,viewport-fit=cover\">");
    let _ = write!(out, "<title>{} · {site_title}</title>", esc(&page.title));
    let mut blurb = esc(&page.blurb);
    if page.runtime {
        blurb = blurb.replace('"', "&quot;");
    }
    let _ = write!(out, "<meta name=\"description\" content=\"{blurb}\">");
    let _ = write!(
        out,
        "<link rel=\"preload\" href=\"{}\" as=\"font\" type=\"font/woff2\" crossorigin>",
        asset("fonts/jetbrains-mono.woff2")
    );
    match mode {
        Mode::Gateway => {
            let _ = write!(
                out,
                "<link rel=\"icon\" href=\"{}\"><style>{}</style>",
                asset("favicon.png?cut"),
                chrome.css
            );
        }
        Mode::Public => out.push_str("<link rel=\"stylesheet\" href=\"assets/theme.css\">"),
    }
    out.push_str("</head><body>");
    out.push_str("<input type=\"checkbox\" id=\"navtoggle\" class=\"navtoggle\" aria-label=\"Toggle navigation\">");
    out.push_str("<header class=\"top\">");
    out.push_str("<label for=\"navtoggle\" class=\"hamburger\" title=\"Menu\"><span></span><span></span><span></span></label>");
    let _ = write!(
        out,
        "<a class=\"brand\" href=\"{}\" title=\"{site_title}\" aria-label=\"{site_title}\"><picture><source media=\"(prefers-color-scheme: dark)\" srcset=\"{}\"><img class=\"logo\" src=\"{}\" alt=\"{site_title}\"></picture></a>",
        href("index"),
        asset("logo-dark.png"),
        asset("logo.png")
    );
    if mode == Mode::Public
        && let Some((_, title)) = extension_center(site)
    {
        let label = esc(title);
        let _ = write!(
            out,
            "<a class=\"center-link\" href=\"/extensions/\" title=\"{label}\" aria-label=\"{label}\">{CENTER_ICON}</a>"
        );
    }
    out.push_str("<input type=\"checkbox\" id=\"searchtoggle\" class=\"searchtoggle\" aria-label=\"Toggle search\">");
    out.push_str(
        "<label for=\"searchtoggle\" class=\"search-open\" title=\"Search\" aria-label=\"Search\">",
    );
    out.push_str(SEARCH_ICON);
    out.push_str("</label>");
    let _ = write!(
        out,
        "<search class=\"search\" data-index=\"{}\">",
        asset("search.json")
    );
    out.push_str("<input type=\"search\" placeholder=\"Search docs\"");
    out.push_str(
        " aria-label=\"Search the documentation\" autocomplete=\"off\" spellcheck=\"false\">",
    );
    out.push_str("<div class=\"search-results\" hidden></div>");
    out.push_str("</search>");
    if let Some(repo) = &site.repo {
        let _ = write!(
            out,
            "<a class=\"gh\" href=\"{}\" title=\"GitHub\" aria-label=\"GitHub\" target=\"_blank\" rel=\"noopener\">{GITHUB_ICON}</a>",
            esc(repo)
        );
    }
    out.push_str("</header>");
    out.push_str("<label for=\"navtoggle\" class=\"scrim\"></label>");
    out.push_str("<div class=\"shell\"><aside class=\"side\">");
    out.push_str(&nav_html(site, &page.slug, mode));
    out.push_str("</aside>");
    out.push_str("<main class=\"main\"><article class=\"content\">");
    if page.slug == "index" {
        let _ = write!(out, "<h1>{}</h1>", esc(&page.title));
    }
    out.push_str(&rewrite_links(&page.html, mode));
    out.push_str("<div class=\"foot\">");
    out.push_str("<a class=\"bk\" href=\"https://blockether.com\" title=\"Blockether\">");
    let _ = write!(
        out,
        "<img class=\"bk-mark\" src=\"{}\" alt=\"Blockether\"></a>",
        asset("blockether.png")
    );
    out.push_str("<span class=\"spacer\"></span>");
    if let (false, Some(repo)) = (page.runtime, &site.repo) {
        let _ = write!(out, "<a href=\"{}\">Edit on GitHub ↗</a>", esc(repo));
    }
    out.push_str("</div>");
    out.push_str("</article></main>");
    out.push_str(&toc_html(&page.toc));
    out.push_str("</div>");
    match mode {
        Mode::Gateway => {
            let _ = write!(out, "<script>{}</script>", chrome.script);
        }
        Mode::Public => out.push_str(
            "<script src=\"assets/prism.min.js\" defer></script><script src=\"assets/docs.js\" defer></script>",
        ),
    }
    let _ = write!(
        out,
        "<script type=\"module\" src=\"{}\"></script>",
        asset("select-init.js")
    );
    let _ = write!(
        out,
        "<script type=\"module\" src=\"{}\"></script>",
        asset("search-init.js")
    );
    out.push_str("</body></html>");
    out
}

// Search index.

fn search_text(html: &str) -> String {
    let spaced = html.replace("><", "> <");
    let stripped = strip_tags(&spaced);
    trim_space(&collapse_space(&stripped)).to_owned()
}

fn search_rows(site: &Site, mode: Mode) -> Vec<[(&'static str, String); 5]> {
    let mut rows = Vec::new();
    for page in &site.pages {
        let marks = headings(&page.html, true);
        let mut starts = vec![0];
        starts.extend(marks.iter().map(|mark| mark.0));
        let section = page.section.clone().unwrap_or_default();
        for (index, start) in starts.iter().enumerate() {
            let end = starts
                .get(index.saturating_add(1))
                .copied()
                .unwrap_or(page.html.len());
            let mark = index.checked_sub(1).and_then(|at| marks.get(at));
            let text = search_text(page.html.get(*start..end).unwrap_or_default());
            let mut target = mode.href(&page.slug);
            let heading = match mark {
                Some((_, _, _, id, inner)) => {
                    target.push('#');
                    target.push_str(id);
                    strip_tags(inner)
                }
                None => String::new(),
            };
            rows.push([
                ("title", page.title.clone()),
                ("section", section.clone()),
                ("heading", heading),
                ("href", target),
                ("text", text),
            ]);
        }
    }
    rows
}

/// Write a JSON string: escape `/` and every character outside printable ASCII.
fn json_string(text: &str, out: &mut String) {
    out.push('"');
    for c in text.chars() {
        match c {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            '/' => out.push_str("\\/"),
            '\u{8}' => out.push_str("\\b"),
            '\u{c}' => out.push_str("\\f"),
            '\n' => out.push_str("\\n"),
            '\r' => out.push_str("\\r"),
            '\t' => out.push_str("\\t"),
            ' '..='~' => out.push(c),
            _ => {
                let mut units = [0u16; 2];
                for unit in c.encode_utf16(&mut units) {
                    let _ = write!(out, "\\u{unit:04x}");
                }
            }
        }
    }
    out.push('"');
}

fn search_json(site: &Site, mode: Mode) -> String {
    let mut out = String::from("{\"pages\":[");
    for (index, row) in search_rows(site, mode).iter().enumerate() {
        if index > 0 {
            out.push(',');
        }
        out.push('{');
        for (field, (key, value)) in row.iter().enumerate() {
            if field > 0 {
                out.push(',');
            }
            json_string(key, &mut out);
            out.push(':');
            json_string(value, &mut out);
        }
        out.push('}');
    }
    out.push_str("]}");
    out
}

/// The Markdown of each page for `apropos` and `doc` in a session. The name is
/// the page slug, or `runtime.<id>.<slug>` for a runtime manual page.
fn guides_json(site: &Site) -> String {
    let pages: Vec<Value> = site
        .pages
        .iter()
        .map(|page| {
            serde_json::json!({
                "name": page.slug,
                "title": page.title,
                "section": page.section.clone().unwrap_or_default(),
                "md": page.md,
            })
        })
        .collect();
    serde_json::json!({ "pages": pages }).to_string()
}

// Output.

fn write_file(path: &Path, bytes: &[u8]) -> Result<()> {
    if let Some(parent) = path.parent() {
        fs::create_dir_all(parent)
            .map_err(|error| format!("Cannot create {}: {error}", parent.display()))?;
    }
    fs::write(path, bytes).map_err(|error| format!("Cannot write {}: {error}", path.display()))
}

#[expect(
    clippy::filetype_is_file,
    reason = "accept only regular files, not links or devices"
)]
fn copy_tree(from: &Path, to: &Path) -> Result<()> {
    for entry in
        fs::read_dir(from).map_err(|error| format!("Cannot read {}: {error}", from.display()))?
    {
        let entry = entry.map_err(|error| format!("Cannot read {}: {error}", from.display()))?;
        let kind = entry
            .file_type()
            .map_err(|error| format!("Cannot read {}: {error}", from.display()))?;
        let target = to.join(entry.file_name());
        if kind.is_dir() {
            copy_tree(&entry.path(), &target)?;
        } else if kind.is_file() {
            let bytes = fs::read(entry.path())
                .map_err(|error| format!("Cannot read {}: {error}", entry.path().display()))?;
            write_file(&target, &bytes)?;
        } else {
            return Err(format!(
                "Use regular asset files: {}",
                entry.path().display()
            ));
        }
    }
    Ok(())
}

fn write_site(out: &Path, docs: &Path, site: &Site, source: &str) -> Result<()> {
    if site.pages.is_empty() {
        return Err("No manual pages found.".to_owned());
    }
    let assets = docs.join("assets");
    let theme = read_text(&assets.join("theme.css"))?;
    let mode = Mode::Gateway;
    let chrome = Chrome {
        mode,
        css: theme.replace("./fonts/", &mode.asset("fonts/")),
        script: format!(
            "{}\n{}",
            read_text(&assets.join("prism.min.js"))?,
            read_text(&assets.join("docs.js"))?
        ),
    };
    copy_tree(&assets, &out.join("assets"))?;
    write_file(
        &out.join("assets/search.json"),
        search_json(site, mode).as_bytes(),
    )?;
    write_file(
        &out.join("assets/guides.json"),
        guides_json(site).as_bytes(),
    )?;
    for page in &site.pages {
        write_file(
            &out.join(format!("{}.html", page.slug)),
            page_html(site, &chrome, page).as_bytes(),
        )?;
    }
    for (alias, slug) in &site.aliases {
        write_file(
            &out.join(format!("{alias}.html")),
            mode.href(slug).as_bytes(),
        )?;
    }
    write_file(&out.join("SOURCE"), format!("{source}\n").as_bytes())
}

/// Write the static manual of the public docs site.
fn write_public(root: &Path, out: &Path, docs: &Path, site: &Site) -> Result<()> {
    if site.pages.is_empty() {
        return Err("No manual pages found.".to_owned());
    }
    let chrome = Chrome {
        mode: Mode::Public,
        css: String::new(),
        script: String::new(),
    };
    copy_tree(&docs.join("assets"), &out.join("assets"))?;
    write_file(
        &out.join("assets/search.json"),
        search_json(site, Mode::Public).as_bytes(),
    )?;
    // The public site has no gateway, so it publishes the gateway contract itself.
    let openapi = openapi::generate(root, &openapi::read_schema(root, "gateway"));
    write_file(&out.join("openapi.json"), openapi.as_bytes())?;
    for page in &site.pages {
        write_file(
            &out.join(format!("{}.html", page.slug)),
            page_html(site, &chrome, page).as_bytes(),
        )?;
    }
    if !site.pages.iter().any(|page| page.slug == "index")
        && let Some(home) = site.pages.first()
    {
        write_file(
            &out.join("index.html"),
            page_html(site, &chrome, home).as_bytes(),
        )?;
    }
    Ok(())
}

/// The page list for `build.mjs`: `{site, pages, aliases}`.
fn source_json(site: &Site) -> String {
    let pages: Vec<Value> = site
        .pages
        .iter()
        .map(|page| {
            let toc: Vec<Value> = page
                .toc
                .iter()
                .map(|row| serde_json::json!({"level": row.level, "id": row.id, "text": row.text}))
                .collect();
            let mut row = serde_json::json!({
                "slug": page.slug,
                "title": page.title,
                "label": page.label,
                "section": page.section,
                "group": page.group,
                "intro?": page.intro,
                "blurb": page.blurb,
                "md": page.md,
                "html": page.html,
                "toc": toc,
            });
            if page.runtime
                && let Some(fields) = row.as_object_mut()
            {
                fields.insert("runtime?".into(), Value::Bool(true));
            }
            row
        })
        .collect();
    let mut document = serde_json::json!({"site": site.info, "pages": pages});
    if !site.aliases.is_empty()
        && let Some(fields) = document.as_object_mut()
    {
        fields.insert("aliases".into(), serde_json::json!(site.aliases));
    }
    document.to_string()
}

#[cfg(test)]
mod tests {
    use super::*;

    fn page(slug: &str, markdown: &str) -> Page {
        let (html, toc) = anchors_toc(&to_html_with(markdown, RawHtml::Keep, &str::to_owned));
        Page {
            slug: slug.to_owned(),
            title: "Tasks".to_owned(),
            label: None,
            section: Some("Guides".to_owned()),
            group: None,
            blurb: String::new(),
            intro: false,
            md: markdown.to_owned(),
            html,
            toc,
            runtime: false,
        }
    }

    #[test]
    fn headings_get_anchors_and_a_table_of_contents() {
        let page = page(
            "tasks",
            "# Tasks\n\nLead.\n\n## When to use\n\nText.\n\n### A `b` & c\n",
        );
        assert_eq!(
            page.html,
            "<h1>Tasks</h1>\n<p>Lead.</p>\n\
             <h2 id=\"when-to-use\"><a class=\"anchor\" href=\"#when-to-use\">When to use</a></h2>\n\
             <p>Text.</p>\n\
             <h3 id=\"a-b-c\"><a class=\"anchor\" href=\"#a-b-c\">A <code>b</code> &amp; c</a></h3>\n"
        );
        let ids: Vec<_> = page
            .toc
            .iter()
            .map(|row| (row.level, row.id.as_str(), row.text.as_str()))
            .collect();
        assert_eq!(
            ids,
            [(2, "when-to-use", "When to use"), (3, "a-b-c", "A b & c")]
        );
    }

    #[test]
    fn guides_carry_the_markdown_of_each_page() {
        let site = Site {
            info: Value::Null,
            title: "Vis".to_owned(),
            repo: None,
            pages: vec![page("tasks", "# Tasks\n\nLead.\n")],
            aliases: BTreeMap::new(),
        };
        assert_eq!(
            serde_json::from_str::<Value>(&guides_json(&site)).unwrap(),
            serde_json::json!({"pages":[
                {"name":"tasks","title":"Tasks","section":"Guides","md":"# Tasks\n\nLead.\n"}
            ]})
        );
    }

    #[test]
    fn search_has_one_row_for_each_section() {
        let site = Site {
            info: Value::Null,
            title: "Vis".to_owned(),
            repo: None,
            pages: vec![page(
                "tasks",
                "# Tasks\n\nLead / one.\n\n## When to use\n\nCafé.\n",
            )],
            aliases: BTreeMap::new(),
        };
        assert_eq!(
            search_json(&site, Mode::Gateway),
            "{\"pages\":[\
             {\"title\":\"Tasks\",\"section\":\"Guides\",\"heading\":\"\",\"href\":\"\\/docs\\/tasks\",\"text\":\"Tasks Lead \\/ one.\"},\
             {\"title\":\"Tasks\",\"section\":\"Guides\",\"heading\":\"When to use\",\"href\":\"\\/docs\\/tasks#when-to-use\",\"text\":\"When to use Caf\\u00e9.\"}]}"
        );
    }

    #[test]
    fn page_links_move_under_docs() {
        for (html, mode, expected) in [
            (
                "<a href=\"skills.md#x\">s</a><img src=\"assets/a.png\"><a href=\"https://x.md\">",
                Mode::Gateway,
                "<a href=\"/docs/skills#x\">s</a><img src=\"/docs/assets/a.png\"><a href=\"https://x.md\">",
            ),
            (
                "<a href=\"skills.md#x\">s</a><img src=\"assets/a.png\"><a href=\"/openapi.json\">",
                Mode::Public,
                "<a href=\"skills.html#x\">s</a><img src=\"assets/a.png\"><a href=\"/openapi.json\">",
            ),
        ] {
            assert_eq!(rewrite_links(html, mode), expected, "{html}");
        }
    }

    #[test]
    fn public_pages_link_assets_and_the_extension_center() {
        let site = Site {
            info: serde_json::json!({"extension-center": {"section": "Guides", "title": "Extension Center"}}),
            title: "Vis".to_owned(),
            repo: None,
            pages: vec![page("tasks", "# Tasks\n\nSee [x](tasks.md#a).\n")],
            aliases: BTreeMap::new(),
        };
        let chrome = Chrome {
            mode: Mode::Public,
            css: String::new(),
            script: String::new(),
        };
        let html = page_html(&site, &chrome, &site.pages[0]);
        assert!(html.contains("<link rel=\"stylesheet\" href=\"assets/theme.css\">"));
        assert!(html.contains("<a class=\"center-link\" href=\"/extensions/\""));
        assert!(html.contains("<a href=\"tasks.html\" class=\"active\">Tasks</a><a href=\"/extensions/\">Extension Center</a></nav>"));
        assert!(html.contains("<a href=\"tasks.html#a\">x</a>"));
        assert!(html.contains("<script src=\"assets/prism.min.js\" defer></script>"));
        assert!(!html.contains("<style>") && !html.contains("<script>"));
        let source: Value = serde_json::from_str(&source_json(&site)).expect("source JSON");
        let row = &source["pages"][0];
        assert_eq!(
            source["site"]["extension-center"]["title"],
            "Extension Center"
        );
        assert_eq!(row["slug"], "tasks");
        assert_eq!(row["md"], "# Tasks\n\nSee [x](tasks.md#a).\n");
        assert_eq!(row["intro?"], false);
        assert!(source.get("aliases").is_none());
    }

    #[test]
    fn runtime_links_accept_pages_anchors_and_https_only() {
        assert_eq!(
            link_target("sessions.md#when-to-use"),
            Some((Some("sessions"), Some("when-to-use")))
        );
        assert_eq!(link_target("#see-also"), Some((None, Some("see-also"))));
        assert_eq!(link_target("../x.md"), None);
        assert!(https_link("https://example.com/a"));
        assert!(!https_link("http://example.com"));
    }
}
