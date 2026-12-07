//! Count code lines and branches per crate in non-test code, and refuse a count that goes up.
//!
//! A code line is a line that is not blank, not a comment and not in test code.
//! A branch is one of: `if`, a plain `else`, a `match` arm, `?`, `let ... else`,
//! `while`, `for`, `loop`, `&&` and `||`. Code in macro calls is not parsed.
//! Test code is an item with `#[test]` or a `cfg` that names `test`, a file of such a
//! module, and the `tests`, `benches` and `examples` directories.
//! `tools/complexity.json` keeps the counts per crate.

use serde_json::{Value, json};
use std::fmt::Write as _;
use std::io::Write as _;
use std::{
    collections::{BTreeMap, BTreeSet},
    fs, io,
    ops::RangeInclusive,
    path::{Path, PathBuf},
};
use syn::{spanned::Spanned as _, visit::Visit};

const BASELINE: &str = "tools/complexity.json";
const SKIPPED_DIRS: &[&str] = &["target", "tests", "benches", "examples"];

#[derive(Debug, Default, Clone, Copy, PartialEq, Eq)]
pub(crate) struct Count {
    files: usize,
    loc: usize,
    branches: usize,
}

type Report = BTreeMap<String, Count>;

/// `complexity [--lower | --json]`.
pub(crate) fn check(root: &Path, args: &[&str]) -> io::Result<()> {
    let present = scan(root)?;
    let mut out = io::stdout().lock();
    match args {
        ["--json"] => writeln!(out, "{}", serde_json::to_string_pretty(&to_json(&present))?),
        ["--lower"] => {
            let mut bytes = serde_json::to_vec_pretty(&to_json(&present))?;
            bytes.push(b'\n');
            fs::write(root.join(BASELINE), bytes)?;
            write!(out, "{}", table(&present))
        }
        [] => {
            let allowed = from_json(&serde_json::from_slice(&fs::read(root.join(BASELINE))?)?);
            let (up, down) = compare(&allowed, &present);
            write!(out, "{}", table(&present))?;
            if !up.is_empty() {
                return Err(io::Error::other(format!(
                    "Complexity went up. Remove code, or, for a needed feature, raise the row in {BASELINE} and give the reason in the commit body:\n{}",
                    up.join("\n")
                )));
            }
            if down.is_empty() {
                return Ok(());
            }
            writeln!(
                out,
                "Complexity went down. Lower the baseline: cargo run -p xtask -- complexity --lower\n{}",
                down.join("\n")
            )
        }
        _ => Err(io::Error::other(
            "usage: xtask complexity [--lower | --json]",
        )),
    }
}

fn to_json(report: &Report) -> Value {
    report
        .iter()
        .map(|(name, c)| {
            let row = json!({"files": c.files, "loc": c.loc, "branches": c.branches});
            (name.clone(), row)
        })
        .collect::<serde_json::Map<_, _>>()
        .into()
}

fn from_json(value: &Value) -> Report {
    let field = |row: &Value, key: &str| {
        row.get(key)
            .and_then(Value::as_u64)
            .and_then(|n| usize::try_from(n).ok())
            .unwrap_or_default()
    };
    value
        .as_object()
        .into_iter()
        .flatten()
        .map(|(name, row)| {
            let count = Count {
                files: field(row, "files"),
                loc: field(row, "loc"),
                branches: field(row, "branches"),
            };
            (name.clone(), count)
        })
        .collect()
}

fn table(report: &Report) -> String {
    let mut total = Count::default();
    let mut text = String::new();
    let rows = report.iter().map(|(name, count)| (name.as_str(), *count));
    for (name, count) in rows.chain([("total", Count::default())]) {
        let count = if name == "total" { total } else { count };
        let _ = writeln!(
            text,
            "{:>7} loc {:>6} branches {:>4} files  {name}",
            count.loc, count.branches, count.files
        );
        total.loc = total.loc.saturating_add(count.loc);
        total.branches = total.branches.saturating_add(count.branches);
        total.files = total.files.saturating_add(count.files);
    }
    text
}

fn compare(allowed: &Report, present: &Report) -> (Vec<String>, Vec<String>) {
    let (mut up, mut down) = (Vec::new(), Vec::new());
    let names: BTreeSet<&String> = allowed.keys().chain(present.keys()).collect();
    for name in names {
        let was = allowed.get(name).copied().unwrap_or_default();
        let now = present.get(name).copied().unwrap_or_default();
        for (what, was, now) in [
            ("loc", was.loc, now.loc),
            ("branches", was.branches, now.branches),
        ] {
            let row = format!("  {name} {what}: {was} -> {now}");
            match now.cmp(&was) {
                std::cmp::Ordering::Greater => up.push(row),
                std::cmp::Ordering::Less => down.push(row),
                std::cmp::Ordering::Equal => {}
            }
        }
    }
    (up, down)
}

fn scan(root: &Path) -> io::Result<Report> {
    let mut manifests = Vec::new();
    for group in fs::read_dir(root.join("crates"))? {
        let group = group?.path();
        if group.join("Cargo.toml").is_file() {
            manifests.push(group);
            continue;
        }
        if !group.is_dir() {
            continue;
        }
        for krate in fs::read_dir(&group)? {
            let krate = krate?.path();
            if krate.join("Cargo.toml").is_file() {
                manifests.push(krate);
            }
        }
    }
    let mut report = Report::new();
    for dir in manifests {
        let manifest = fs::read_to_string(dir.join("Cargo.toml"))?;
        let name = package_name(&manifest)
            .ok_or_else(|| io::Error::other(format!("No package name in {}", dir.display())))?;
        report.insert(name, count_crate(&dir)?);
    }
    Ok(report)
}

fn package_name(manifest: &str) -> Option<String> {
    manifest
        .lines()
        .skip_while(|line| line.trim() != "[package]")
        .find_map(|line| {
            let value = line.trim().strip_prefix("name")?.trim_start();
            Some(value.strip_prefix('=')?.trim().trim_matches('"').to_owned())
        })
}

fn count_crate(dir: &Path) -> io::Result<Count> {
    let mut files = Vec::new();
    collect(dir, &mut files)?;
    files.sort();
    let mut parsed = Vec::new();
    for path in files {
        let text = fs::read_to_string(&path)?;
        // A file that is not a Rust file is data for `include!`: lines, no branches.
        let file = syn::parse_file(&text).unwrap_or_else(|_| syn::File {
            shebang: None,
            attrs: Vec::new(),
            items: Vec::new(),
        });
        parsed.push((path, text, file));
    }
    // A module of a test file is test code too: repeat until no file is added.
    let mut test_files: BTreeSet<PathBuf> = parsed
        .iter()
        .filter(|(_, _, file)| is_test(&file.attrs))
        .map(|(path, _, _)| path.clone())
        .collect();
    loop {
        let before = test_files.len();
        for (path, _, file) in &parsed {
            let all = test_files.contains(path);
            test_files.extend(test_module_files(path, file, all));
        }
        if test_files.len() == before {
            break;
        }
    }
    let mut count = Count::default();
    for (path, text, file) in &parsed {
        if test_files.contains(path) {
            continue;
        }
        let mut visitor = Branches::default();
        visitor.visit_file(file);
        count.files = count.files.saturating_add(1);
        count.loc = count
            .loc
            .saturating_add(code_lines(text, &visitor.test_lines));
        count.branches = count.branches.saturating_add(visitor.branches);
    }
    Ok(count)
}

fn collect(dir: &Path, files: &mut Vec<PathBuf>) -> io::Result<()> {
    for entry in fs::read_dir(dir)? {
        let path = entry?.path();
        let name = path
            .file_name()
            .and_then(|n| n.to_str())
            .unwrap_or_default();
        if path.is_dir() {
            if !SKIPPED_DIRS.contains(&name) && !path.join("Cargo.toml").is_file() {
                collect(&path, files)?;
            }
        } else if name.ends_with(".rs") {
            files.push(path);
        }
    }
    Ok(())
}

/// The files of the `#[cfg(test)] mod name;` declarations in `path`, or of each
/// declaration when `all` is set.
fn test_module_files(path: &Path, file: &syn::File, all: bool) -> Vec<PathBuf> {
    let parent = path.parent().unwrap_or(path);
    let stem = path
        .file_stem()
        .and_then(|s| s.to_str())
        .unwrap_or_default();
    let base = if matches!(stem, "mod" | "lib" | "main") {
        parent.to_path_buf()
    } else {
        parent.join(stem)
    };
    file.items
        .iter()
        .filter_map(|item| match item {
            syn::Item::Mod(module)
                if module.content.is_none() && (all || is_test(&module.attrs)) =>
            {
                let name = module.ident.to_string();
                let explicit = module.attrs.iter().find_map(|attr| match &attr.meta {
                    syn::Meta::NameValue(pair) if pair.path.is_ident("path") => match &pair.value {
                        syn::Expr::Lit(syn::ExprLit {
                            lit: syn::Lit::Str(text),
                            ..
                        }) => Some(parent.join(text.value())),
                        _ => None,
                    },
                    _ => None,
                });
                Some(explicit.map_or_else(
                    || {
                        vec![
                            base.join(format!("{name}.rs")),
                            base.join(&name).join("mod.rs"),
                        ]
                    },
                    |path| vec![path],
                ))
            }
            _ => None,
        })
        .flatten()
        .collect()
}

/// `#[test]`, or a `cfg` that names `test` (`cfg(test)`, `cfg(all(test, unix))`).
fn is_test(attrs: &[syn::Attribute]) -> bool {
    attrs.iter().any(|attr| {
        let path = attr.path();
        if path.is_ident("test") {
            return true;
        }
        if !path.is_ident("cfg") {
            return false;
        }
        let mut named = false;
        let _ = attr.parse_nested_meta(|meta| {
            named |= names_test(&meta);
            Ok(())
        });
        named
    })
}

fn names_test(meta: &syn::meta::ParseNestedMeta<'_>) -> bool {
    if meta.path.is_ident("test") {
        return true;
    }
    if meta.path.is_ident("not") {
        let _ = meta.parse_nested_meta(|_| Ok(()));
        return false;
    }
    let mut named = false;
    let _ = meta.parse_nested_meta(|inner| {
        named |= names_test(&inner);
        Ok(())
    });
    named
}

#[derive(Default)]
struct Branches {
    branches: usize,
    test_lines: Vec<RangeInclusive<usize>>,
}

impl Branches {
    fn add(&mut self, n: usize) {
        self.branches = self.branches.saturating_add(n);
    }

    /// Records the lines of a test item. Returns `true` when the item is test code.
    fn skip(&mut self, attrs: &[syn::Attribute], span: proc_macro2::Span) -> bool {
        if !is_test(attrs) {
            return false;
        }
        let from = attrs
            .first()
            .map_or_else(|| span.start().line, |attr| attr.span().start().line);
        self.test_lines.push(from..=span.end().line);
        true
    }
}

impl<'ast> Visit<'ast> for Branches {
    fn visit_item(&mut self, item: &'ast syn::Item) {
        let attrs = match item {
            syn::Item::Fn(item) => &item.attrs,
            syn::Item::Mod(item) => &item.attrs,
            syn::Item::Impl(item) => &item.attrs,
            syn::Item::Use(item) => &item.attrs,
            syn::Item::Const(item) => &item.attrs,
            syn::Item::Static(item) => &item.attrs,
            syn::Item::Struct(item) => &item.attrs,
            syn::Item::Enum(item) => &item.attrs,
            syn::Item::Trait(item) => &item.attrs,
            syn::Item::Macro(item) => &item.attrs,
            _ => return syn::visit::visit_item(self, item),
        };
        if !self.skip(attrs, item.span()) {
            syn::visit::visit_item(self, item);
        }
    }

    fn visit_impl_item_fn(&mut self, item: &'ast syn::ImplItemFn) {
        if !self.skip(&item.attrs, item.span()) {
            syn::visit::visit_impl_item_fn(self, item);
        }
    }

    fn visit_expr_if(&mut self, expr: &'ast syn::ExprIf) {
        let plain_else =
            matches!(&expr.else_branch, Some((_, e)) if !matches!(**e, syn::Expr::If(_)));
        self.add(1);
        self.add(usize::from(plain_else));
        syn::visit::visit_expr_if(self, expr);
    }

    fn visit_expr_match(&mut self, expr: &'ast syn::ExprMatch) {
        self.add(expr.arms.len());
        syn::visit::visit_expr_match(self, expr);
    }

    fn visit_expr_try(&mut self, expr: &'ast syn::ExprTry) {
        self.add(1);
        syn::visit::visit_expr_try(self, expr);
    }

    fn visit_local(&mut self, local: &'ast syn::Local) {
        if local
            .init
            .as_ref()
            .is_some_and(|init| init.diverge.is_some())
        {
            self.add(1);
        }
        syn::visit::visit_local(self, local);
    }

    fn visit_expr_while(&mut self, expr: &'ast syn::ExprWhile) {
        self.add(1);
        syn::visit::visit_expr_while(self, expr);
    }

    fn visit_expr_for_loop(&mut self, expr: &'ast syn::ExprForLoop) {
        self.add(1);
        syn::visit::visit_expr_for_loop(self, expr);
    }

    fn visit_expr_loop(&mut self, expr: &'ast syn::ExprLoop) {
        self.add(1);
        syn::visit::visit_expr_loop(self, expr);
    }

    fn visit_expr_binary(&mut self, expr: &'ast syn::ExprBinary) {
        if matches!(expr.op, syn::BinOp::And(_) | syn::BinOp::Or(_)) {
            self.add(1);
        }
        syn::visit::visit_expr_binary(self, expr);
    }
}

/// Lines that are not blank, not only a comment and not in `test_lines` (1-based).
fn code_lines(text: &str, test_lines: &[RangeInclusive<usize>]) -> usize {
    let mut in_block = false;
    let mut count = 0usize;
    for (index, line) in text.lines().enumerate() {
        let number = index.saturating_add(1);
        let line = line.trim();
        if in_block {
            if line.contains("*/") {
                in_block = false;
                let rest = line.split_once("*/").map_or("", |(_, rest)| rest).trim();
                if rest.is_empty() {
                    continue;
                }
            } else {
                continue;
            }
        } else if line.starts_with("/*") {
            in_block = !line.contains("*/");
            continue;
        }
        if line.is_empty()
            || line.starts_with("//")
            || test_lines.iter().any(|range| range.contains(&number))
        {
            continue;
        }
        count = count.saturating_add(1);
    }
    count
}

#[cfg(test)]
mod tests {
    use super::*;

    fn count(source: &str) -> (usize, usize) {
        let file = syn::parse_file(source).unwrap();
        let mut visitor = Branches::default();
        visitor.visit_file(&file);
        (code_lines(source, &visitor.test_lines), visitor.branches)
    }

    #[test]
    fn counts_each_branch_kind() {
        let source = "fn f(a: Option<u8>, b: bool) -> Option<u8> {\n    let Some(x) = a else { return None };\n    if b && x > 1 { 1 } else if b || x == 0 { 2 } else { 3 };\n    for _ in 0..x {}\n    while b {}\n    loop { break; }\n    match x { 0 => {}, _ => {} }\n    a?;\n    None\n}\n";
        // let-else 1, if 1 + else-if 1 + plain else 1, && 1, || 1, for 1, while 1,
        // loop 1, match arms 2, ? 1.
        assert_eq!(count(source), (10, 12));
    }

    #[test]
    fn skips_tests_comments_and_blank_lines() {
        let source = "// note\n/* block\n   end */\nfn f() -> u8 { 1 }\n\n#[cfg(test)]\nmod tests {\n    fn g(b: bool) { if b {} }\n}\n#[cfg(all(test, unix))]\nfn h(b: bool) { if b {} }\n#[cfg(not(test))]\nfn k(b: bool) { if b {} }\n";
        assert_eq!(count(source), (3, 1));
    }

    #[test]
    fn only_a_higher_count_fails() {
        let row = |loc, branches| Count {
            files: 1,
            loc,
            branches,
        };
        let allowed = Report::from([("a".into(), row(10, 5)), ("b".into(), row(4, 4))]);
        let present = Report::from([("a".into(), row(9, 6)), ("c".into(), row(1, 0))]);
        let (up, down) = compare(&allowed, &present);
        assert_eq!(up, ["  a branches: 5 -> 6", "  c loc: 0 -> 1"]);
        assert_eq!(
            down,
            [
                "  a loc: 10 -> 9",
                "  b loc: 4 -> 0",
                "  b branches: 4 -> 0"
            ]
        );
    }

    #[test]
    fn reads_the_package_name() {
        let manifest = "[package]\nname = \"vis-core\"\n[dependencies]\nname = \"x\"\n";
        assert_eq!(package_name(manifest).as_deref(), Some("vis-core"));
    }
}
