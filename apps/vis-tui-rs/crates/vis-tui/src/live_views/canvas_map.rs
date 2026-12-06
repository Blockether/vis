//! Card hierarchy and viewport math shared by live views and apps.
use super::{
    layout::{self, Control, DEFAULT_FG, HINT, KEY, Row},
    model::{flag, items, text},
    paint::{B, NO},
    schema,
};
use serde_json::Value;
use std::collections::{BTreeMap, BTreeSet};

/// Card reading order and indentation, without links through cyclic parents.
pub fn card_order(node: &Value) -> Vec<(&Value, usize)> {
    let cards = items(&node["cards"]);
    let frames: BTreeSet<_> = cards
        .iter()
        .filter(|c| c["kind"] == "frame")
        .map(|c| text(&c["id"]))
        .collect();
    let mut parents: BTreeMap<_, _> = cards
        .iter()
        .filter_map(|c| {
            let p = text(&c["parent"]);
            frames.contains(p).then_some((text(&c["id"]), p))
        })
        .collect();
    let cycles: Vec<_> = parents
        .keys()
        .filter(|&&id| {
            let mut seen = BTreeSet::new();
            let mut p = id;
            while let Some(&next) = parents.get(p) {
                if next == id {
                    return true;
                }
                if !seen.insert(next) {
                    break;
                }
                p = next;
            }
            false
        })
        .copied()
        .collect();
    for id in cycles {
        parents.remove(id);
    }
    let bound = schema::definition("canvas_card")["properties"]["parent"]["x-vis-max-depth"]
        .as_u64()
        .expect("canvas parent depth") as usize;
    let mut groups: BTreeMap<Option<&str>, Vec<&Value>> = BTreeMap::new();
    for card in cards {
        let p = parents.get(text(&card["id"])).copied();
        let mut n = p;
        let mut depth = 0;
        while let Some(id) = n {
            depth += 1;
            n = parents.get(id).copied();
        }
        groups
            .entry(p.filter(|_| depth <= bound))
            .or_default()
            .push(card);
    }
    fn walk<'a>(
        parent: Option<&'a str>,
        depth: usize,
        groups: &mut BTreeMap<Option<&'a str>, Vec<&'a Value>>,
        out: &mut Vec<(&'a Value, usize)>,
    ) {
        if let Some(cards) = groups.remove(&parent) {
            for c in cards {
                out.push((c, depth));
                walk(c["id"].as_str(), depth + 1, groups, out);
            }
        }
    }
    let mut out = vec![];
    walk(None, 0, &mut groups, &mut out);
    out
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Camera {
    pub x: i32,
    pub y: i32,
}
impl Camera {
    pub fn clamp(self, canvas: (i32, i32), viewport: (i32, i32)) -> Self {
        Self {
            x: self.x.clamp(0, canvas.0.saturating_sub(viewport.0).max(0)),
            y: self.y.clamp(0, canvas.1.saturating_sub(viewport.1).max(0)),
        }
    }
}

pub fn rows(node: &Value, id: &str, cols: usize) -> Vec<Row> {
    let mut out = vec![];
    for (card, depth) in card_order(node) {
        let key = text(&card["id"]);
        let selected = items(&node["selected_ids"])
            .first()
            .is_some_and(|s| s == key);
        let indent = 2 * depth;
        let title = layout::flat(&card["title"]);
        let m = if selected {
            "▾ "
        } else if card["kind"] == "frame" {
            "□ "
        } else {
            "  "
        };
        let mut r = layout::plain(
            id,
            format!("{m}{}", if title.is_empty() { key } else { &title }),
            if selected { KEY } else { DEFAULT_FG },
            if selected { B } else { NO },
        )
        .with_item(key);
        r.indent = indent;
        if flag(&node["is_selectable"]) {
            r.control = Some(Control::Select {
                node: id.into(),
                item: key.into(),
            });
        }
        out.push(r);
        if selected {
            for runs in layout::markdown_lines(
                text(&card["text"]),
                cols.saturating_sub(indent + 2),
                HINT,
                NO,
            ) {
                out.push(
                    Row {
                        indent: indent + 2,
                        segments: runs,
                        ..layout::plain(id, "", DEFAULT_FG, NO)
                    }
                    .with_item(key),
                );
            }
        }
    }
    out
}
