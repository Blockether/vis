//! Orthogonal map links. Their paths take part in the board's extent.

use std::collections::BTreeMap;
use vis_tui_width::{ellipsize, width};

use super::{Camera, Card, flat};
use crate::apps::model::{SCHEMA, items, text};
use serde_json::Value;

type Point = (i32, i32);

pub(super) struct Edge<'a> {
    pub from: &'a str,
    pub to: &'a str,
    pub right: i32,
    pub bottom: i32,
    pub label: Option<(i32, i32, String)>,
    points: Vec<Point>,
    line: [&'static str; 2],
    start: Option<&'static str>,
    end: Option<&'static str>,
}

fn direction(a: Point, b: Point) -> usize {
    if a.0 < b.0 {
        0
    } else if a.1 < b.1 {
        1
    } else if a.0 > b.0 {
        2
    } else {
        3
    }
}

fn corner(a: Point, m: Point, b: Point) -> &'static str {
    match (1 << direction(m, a)) | (1 << direction(m, b)) {
        3 => "┌",
        6 => "┐",
        9 => "└",
        12 => "┘",
        5 => "─",
        10 => "│",
        _ => "┼",
    }
}

fn mark(edge: &Value, key: &str, dir: usize) -> Option<&'static str> {
    let style = edge[key]
        .as_str()
        .or_else(|| SCHEMA["$defs"]["canvas_edge"]["properties"][key]["default"].as_str());
    match style.unwrap_or("none") {
        "arrow" => Some(["→", "↓", "←", "↑"][dir]),
        "triangle" => Some(["▶", "▼", "◀", "▲"][dir]),
        "circle" => Some("○"),
        "diamond" => Some("◇"),
        "bar" => Some(if dir.is_multiple_of(2) { "│" } else { "─" }),
        _ => None,
    }
}

fn route(from: &Card<'_>, to: &Card<'_>, down: bool) -> Vec<Point> {
    let (a, b) = (from.center(), to.center());
    let (start, end) = if down {
        if a.1 < b.1 {
            ((a.0, from.y + from.h), (b.0, to.y - 1))
        } else {
            ((a.0, from.y - 1), (b.0, to.y + to.h))
        }
    } else if a.0 < b.0 {
        ((from.x + from.w, a.1), (to.x - 1, b.1))
    } else {
        ((from.x - 1, a.1), (to.x + to.w, b.1))
    };
    let ((x, y), (tx, ty)) = (start, end);
    let mut pts = if down {
        let lane = if y == ty {
            (y - 1).max(0)
        } else {
            (y + ty) / 2
        };
        vec![start, (x, lane), (tx, lane), end]
    } else {
        let lane = if x == tx {
            (x - 1).max(0)
        } else {
            (x + tx) / 2
        };
        vec![start, (lane, y), (lane, ty), end]
    };
    pts.dedup();
    pts
}

pub(super) fn edges<'a>(cards: &[Card<'a>], down: bool) -> Vec<Edge<'a>> {
    let by_id: BTreeMap<_, _> = cards.iter().map(|c| (text(c.value, "id"), c)).collect();
    let mut result = Vec::new();
    for to in cards {
        let id = text(to.value, "id");
        for def in items(to.value, "edges") {
            let from = text(def, "from");
            if from == id || def["line"] == "none" {
                continue;
            }
            let Some(card) = by_id.get(from) else {
                continue;
            };
            let points = route(card, to, down);
            if points.len() <= 1 {
                continue;
            }
            let last = points.len() - 1;
            let start = mark(def, "start_mark", direction(points[1], points[0]));
            let end = mark(def, "end_mark", direction(points[last - 1], points[last]));
            let label = def["label"].as_str().map(|label| {
                let a = points
                    .windows(2)
                    .find(|p| p[0].1 == p[1].1 && (p[0].0 - p[1].0).abs() > 3)
                    .unwrap_or(&points[..2]);
                (
                    1 + a[0].0.min(a[1].0),
                    (a[0].1 - 1).max(0),
                    ellipsize(&flat(label), 12).into_owned(),
                )
            });
            let line = match text(def, "line") {
                "dashed" => ["╌", "╎"],
                "dotted" => ["┄", "┆"],
                "double" => ["═", "║"],
                "thick" => ["━", "┃"],
                _ => ["─", "│"],
            };
            let (mut right, mut bottom) = points.iter().fold((1, 1), |(x, y), (a, b)| {
                (x.max(a.saturating_add(1)), y.max(b.saturating_add(1)))
            });
            if let Some((x, y, label)) = &label {
                right = right.max(x.saturating_add(width(label) as i32));
                bottom = bottom.max(y.saturating_add(1));
            }
            result.push(Edge {
                from,
                to: id,
                right,
                bottom,
                label,
                points,
                line,
                start,
                end,
            });
        }
    }
    result
}

impl Edge<'_> {
    pub fn paint(
        &self,
        camera: Camera,
        (w, h): (i32, i32),
        role: &'static str,
        draw: &mut impl FnMut(i32, i32, &str, &'static str),
    ) {
        for p in self.points.windows(2) {
            let ((x, y), (tx, ty)) = (p[0], p[1]);
            if y == ty && (camera.y..camera.y + h).contains(&y) {
                let left = x.min(tx).max(camera.x);
                let right = x.max(tx).min(camera.x + w - 1);
                if left <= right {
                    draw(
                        left,
                        y,
                        &self.line[0].repeat((right - left + 1) as usize),
                        role,
                    );
                }
            } else if x == tx && (camera.x..camera.x + w).contains(&x) {
                for r in y.min(ty).max(camera.y)..=y.max(ty).min(camera.y + h - 1) {
                    draw(x, r, self.line[1], role);
                }
            }
        }
        for p in self.points.windows(3) {
            draw(p[1].0, p[1].1, corner(p[0], p[1], p[2]), role);
        }
        if let Some(s) = self.start {
            draw(self.points[0].0, self.points[0].1, s, role);
        }
        if let Some(s) = self.end
            && let Some(&(x, y)) = self.points.last()
        {
            draw(x, y, s, role);
        }
    }
}
