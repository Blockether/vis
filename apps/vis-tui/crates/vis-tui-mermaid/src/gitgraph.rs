use std::collections::{HashMap, HashSet};

use crate::{
    Drawing, Source,
    canvas::{Canvas, DOWN, LEFT, RIGHT, Row, Stroke, Tone, UP, re, seg_clip, series, width},
};

#[derive(Default)]
struct Commit<'a> {
    branch: &'a str,
    id: Option<&'a str>,
    tag: Option<&'a str>,
    kind: Option<&'a str>,
    message: Option<&'a str>,
    from: Option<&'a str>,
    pick: Option<&'a str>,
    parents: Vec<usize>,
}

fn attrs(line: &str) -> HashMap<&str, &str> {
    re!(r#"(id|tag|type|msg|parent|order):\s*(?:"([^"]*)"|(\S+))"#)
        .captures_iter(line)
        .map(|p| {
            (
                p.get(1).unwrap().as_str(),
                p.get(2).or_else(|| p.get(3)).unwrap().as_str(),
            )
        })
        .collect()
}

fn setting<'a>(settings: &'a str, key: &str) -> Option<&'a str> {
    re!(r#"['"]?(mainBranchName|showBranches|mainBranchOrder)['"]?\s*:\s*['"]?([^'",}\s]+)"#)
        .captures_iter(settings)
        .find(|parts| &parts[1] == key)
        .and_then(|parts| parts.get(2))
        .map(|m| m.as_str())
}

fn connect(canvas: &mut Canvas, fixed: usize, from: usize, to: usize, vertical: bool, tone: Tone) {
    let (a, b) = (from.min(to), from.max(to));
    if a == b {
        return;
    }
    let (before, after) = if vertical { (UP, DOWN) } else { (LEFT, RIGHT) };
    for i in a..=b {
        let bits = if i > a { before } else { 0 } | if i < b { after } else { 0 };
        let (r, c) = if vertical { (i, fixed) } else { (fixed, i) };
        canvas.line(r, c, bits, Stroke::Solid, tone);
    }
}

fn label(commit: &Commit<'_>, show_name: bool, tone: Tone) -> Row {
    let mut list = Vec::new();
    let mut push = |label, tone| {
        list.push((label, tone));
        list.push((" ".into(), Tone::None));
    };
    if show_name {
        push(commit.branch.into(), tone);
    }
    if let Some(from) = commit.from {
        push(format!("merge {from}"), Tone::Chrome);
    }
    if let Some(pick) = commit.pick {
        push(format!("cherry-pick {pick}"), Tone::Chrome);
    }
    if let Some(id) = commit.id {
        push(
            id.into(),
            if commit
                .kind
                .is_some_and(|s| s.eq_ignore_ascii_case("reverse"))
            {
                Tone::Red
            } else {
                Tone::Text
            },
        );
    } else if let Some(msg) = commit.message {
        push(msg.into(), Tone::Text);
    }
    if let Some(tag) = commit.tag {
        push(format!("[{tag}]"), Tone::Yellow);
    }
    list
}

pub(crate) fn draw(source: &Source<'_>, cols: usize) -> Drawing {
    let main = setting(&source.settings, "mainBranchName").unwrap_or("main");
    let show_branches = setting(&source.settings, "showBranches") != Some("false");
    let up = re!(r"(?i)\bBT\b").is_match(source.args);
    let mut branches = vec![(
        main,
        setting(&source.settings, "mainBranchOrder")
            .and_then(|s| s.parse::<f64>().ok())
            .unwrap_or(0.0),
    )];
    let mut heads = HashMap::from([(main, None)]);
    let mut current = main;
    let mut commits: Vec<Commit<'_>> = Vec::new();
    for line in source.lines.iter().map(|line| line.trim()) {
        let attrs = attrs(line);
        let mut commit = Commit {
            branch: current,
            id: attrs.get("id").copied(),
            tag: attrs.get("tag").copied(),
            kind: attrs.get("type").copied(),
            parents: heads[current].into_iter().collect(),
            ..Commit::default()
        };
        if re!(r"^commit\b").is_match(line) {
            commit.message = attrs.get("msg").copied();
        } else if let Some(parts) =
            re!(r#"^(branch|checkout|switch|merge)\s+("[^"]+"|\S+)"#).captures(line)
        {
            let action = parts.get(1).unwrap().as_str();
            let name = parts.get(2).unwrap().as_str().trim_matches('"');
            match action {
                "branch" => {
                    let order = attrs
                        .get("order")
                        .and_then(|s| s.parse::<i64>().ok())
                        .map_or(1e9, |n| n as f64);
                    branches.push((name, order));
                    heads.insert(name, heads[current]);
                    current = name;
                    continue;
                }
                "checkout" | "switch" => {
                    if !heads.contains_key(name) {
                        return Err(format!(
                            "cannot read: {}",
                            crate::canvas::clip(&format!("no branch {name}"), 60)
                        ));
                    }
                    current = name;
                    continue;
                }
                "merge" => {
                    let parent = heads.get(name).ok_or_else(|| {
                        format!(
                            "cannot read: {}",
                            crate::canvas::clip(&format!("no branch {name}"), 60)
                        )
                    })?;
                    if let Some(i) = parent
                        && !commit.parents.contains(i)
                    {
                        commit.parents.push(*i);
                    }
                    commit.from = Some(name);
                }
                _ => continue,
            }
        } else if re!(r"^cherry-pick\b").is_match(line) {
            if !commits.iter().any(|c| c.id == commit.id) {
                let missing = commit.id.unwrap_or_default();
                return Err(format!(
                    "cannot read: {}",
                    crate::canvas::clip(&format!("no commit {missing}"), 60)
                ));
            }
            commit.pick = commit.id.take();
            commit.kind = None;
        } else {
            continue;
        }
        heads.insert(current, Some(commits.len()));
        commits.push(commit);
    }
    if commits.is_empty() {
        return Err("cannot read: no commits".into());
    }
    branches.sort_by(|(_, a), (_, b)| a.total_cmp(b));
    let lanes: HashMap<_, _> = branches
        .into_iter()
        .enumerate()
        .map(|(i, (name, _))| (name, i))
        .collect();
    let label_col = 2 * lanes.len() + 1;
    if label_col + 4 > cols {
        return Err("cannot read: too many branches".into());
    }
    let last = 2 * (commits.len() - 1);
    let row_of = |i| if up { last - 2 * i } else { 2 * i };
    let lane = |c: &Commit<'_>| lanes.get(c.branch).copied().unwrap_or(0);
    let mut canvas = Canvas::new(last + 1, cols);
    for (i, commit) in commits.iter().enumerate() {
        let row = row_of(i);
        let col = 2 * lane(commit);
        let tone = series(lane(commit));
        for (n, &parent) in commit.parents.iter().enumerate() {
            let parent_row = row_of(parent);
            let parent_col = 2 * lane(&commits[parent]);
            if col == parent_col {
                connect(&mut canvas, col, parent_row, row, true, tone);
            } else if n == 0 {
                connect(&mut canvas, parent_row, parent_col, col, false, tone);
                connect(&mut canvas, col, parent_row, row, true, tone);
            } else {
                let tone = series(lane(&commits[parent]));
                connect(&mut canvas, parent_col, parent_row, row, true, tone);
                connect(&mut canvas, row, parent_col, col, false, tone);
            }
        }
    }
    let mut seen = HashSet::new();
    for (i, commit) in commits.iter().enumerate() {
        let row = row_of(i);
        let tone = series(lane(commit));
        let reverse = commit
            .kind
            .is_some_and(|s| s.eq_ignore_ascii_case("reverse"));
        let glyph = if commit.from.is_some() {
            "◉"
        } else if commit.pick.is_some() {
            "⊙"
        } else if commit
            .kind
            .is_some_and(|s| s.eq_ignore_ascii_case("highlight"))
        {
            "■"
        } else if reverse {
            "✕"
        } else {
            "●"
        };
        canvas.put(
            row,
            2 * lane(commit),
            glyph,
            if reverse { Tone::Red } else { tone },
        );
        let first = seen.insert(commit.branch);
        let mut col = label_col;
        for (text, tone) in seg_clip(
            label(commit, show_branches && first, tone),
            cols - label_col,
        ) {
            canvas.put(row, col, &text, tone);
            col += width(&text);
        }
    }
    Ok((canvas.rows(), None))
}
