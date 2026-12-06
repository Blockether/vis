//! Cell-scale map layout and camera for app canvases.

use crossterm::event::{KeyModifiers, MouseButton, MouseEvent, MouseEventKind};
use ratatui::layout::{Position, Rect};
use ratatui::style::Modifier;
use serde_json::Value;
use std::collections::{BTreeMap, BTreeSet, VecDeque};
use vis_tui_width::{ellipsize, pad_right, width, word_wrap};

use super::{
    MapState,
    model::{flag, items, text},
};
use crate::live_views::{
    canvas_map::{self, Camera},
    paint::Surface,
};

#[derive(Clone, Copy, PartialEq, Eq)]
enum Level {
    Overview,
    Far,
    Normal,
    Near,
}
impl Level {
    fn name(self) -> &'static str {
        match self {
            Self::Overview => "Overview",
            Self::Far => "Far",
            Self::Normal => "Normal",
            Self::Near => "Near",
        }
    }
}

#[derive(Clone)]
struct Card<'a> {
    value: &'a Value,
    title: String,
    lines: Vec<String>,
    children: Vec<Card<'a>>,
    x: i32,
    y: i32,
    w: i32,
    h: i32,
}

impl Card<'_> {
    fn id(&self) -> &str {
        text(self.value, "id")
    }
    fn center(&self) -> (i32, i32) {
        (self.x + self.w / 2, self.y + self.h / 2)
    }
    fn frame(&self) -> bool {
        self.value["kind"] == "frame"
    }
}

struct Plan<'a> {
    cards: Vec<Card<'a>>,
    w: i32,
    h: i32,
    level: Level,
    edges: Vec<Edge<'a>>,
}

fn extent(cards: &[Card<'_>]) -> (i32, i32) {
    cards.iter().fold((0, 0), |(w, h), c| {
        (
            w.max(c.x.saturating_add(c.w)),
            h.max(c.y.saturating_add(c.h)),
        )
    })
}

fn flat(s: &str) -> String {
    s.replace(['\r', '\n', '\t'], " ")
}

fn draft<'a>(value: &'a Value, level: Level, children: Vec<Card<'a>>) -> Card<'a> {
    let (cw, ch) = extent(&children);
    let frame = value["kind"] == "frame";
    let w = match level {
        Level::Far | Level::Overview => 12,
        Level::Normal => 26,
        Level::Near => 46,
    };
    let w = if frame { w.max(cw + 6) } else { w };
    let mut lines = Vec::new();
    if matches!(level, Level::Normal | Level::Near) {
        let source = [value["meta"].as_str()]
            .into_iter()
            .flatten()
            .chain(text(value, "text").trim_end_matches('\n').split('\n'))
            .chain(
                [
                    value["picture"]["alt"].as_str(),
                    value["media"]["alt"].as_str(),
                    value["caption"].as_str(),
                ]
                .into_iter()
                .flatten(),
            );
        let cap = if level == Level::Near { 2000 } else { 2 };
        lines.extend(
            source
                .flat_map(|s| word_wrap(&flat(s), (w - 4) as usize))
                .take(cap),
        );
    }
    let h = if frame {
        3 + ch
    } else if level == Level::Far {
        1
    } else {
        3 + lines.len() as i32
    };
    Card {
        value,
        title: flat(text(value, "title")),
        lines,
        children,
        x: 0,
        y: 0,
        w,
        h,
    }
}

fn ranks(cards: &[Card<'_>], links: &BTreeMap<&str, Vec<&str>>) -> Vec<i32> {
    let ids: BTreeMap<_, _> = cards.iter().enumerate().map(|(i, c)| (c.id(), i)).collect();
    let dependencies: Vec<BTreeSet<usize>> = cards
        .iter()
        .enumerate()
        .map(|(i, c)| {
            links
                .get(c.id())
                .into_iter()
                .flatten()
                .filter_map(|src| ids.get(src).copied().filter(|j| *j != i))
                .collect()
        })
        .collect();
    let mut outgoing = vec![vec![]; cards.len()];
    let mut counts: Vec<_> = dependencies.iter().map(BTreeSet::len).collect();
    for (i, sources) in dependencies.iter().enumerate() {
        for &src in sources {
            outgoing[src].push(i);
        }
    }
    let mut ready: VecDeque<_> = counts
        .iter()
        .enumerate()
        .filter_map(|(i, n)| (*n == 0).then_some(i))
        .collect();
    let mut pending: BTreeSet<_> = (0..cards.len()).collect();
    let mut ranks = vec![None; cards.len()];
    while let Some(i) = ready.pop_front().or_else(|| pending.first().copied()) {
        if !pending.remove(&i) {
            continue;
        }
        ranks[i] = Some(
            cards[i].value["column"]
                .as_i64()
                .map(|x| x.clamp(i64::from(i32::MIN), i64::from(i32::MAX)) as i32)
                .unwrap_or_else(|| {
                    dependencies[i]
                        .iter()
                        .filter_map(|&dep| ranks[dep])
                        .filter_map(|r: i32| r.checked_add(1))
                        .max()
                        .unwrap_or(0)
                }),
        );
        for &next in &outgoing[i] {
            counts[next] = counts[next].saturating_sub(1);
            if counts[next] == 0 && pending.contains(&next) {
                ready.push_back(next);
            }
        }
    }
    ranks.into_iter().map(Option::unwrap_or_default).collect()
}

fn pack<'a>(cards: Vec<Card<'a>>, down: bool, links: &BTreeMap<&str, Vec<&str>>) -> Vec<Card<'a>> {
    let mut groups = BTreeMap::<i32, Vec<Card<'_>>>::new();
    let ranks = ranks(&cards, links);
    for (card, key) in cards.into_iter().zip(ranks) {
        groups.entry(key).or_default().push(card);
    }
    let mut result = Vec::new();
    let mut cross = 0i32;
    for (_, mut cards) in groups {
        cards.sort_by_key(|card| card.value["row"].as_i64().unwrap_or_default());
        let mut pos = 0i32;
        let mut depth = 0i32;
        for card in &mut cards {
            if down {
                card.x = pos;
                card.y = cross;
                pos = pos.saturating_add(card.w + 6);
                depth = depth.max(card.h);
            } else {
                card.x = cross;
                card.y = pos;
                pos = pos.saturating_add(card.h + 3);
                depth = depth.max(card.w);
            }
        }
        cross = cross.saturating_add(depth + if down { 4 } else { 8 });
        result.extend(cards);
    }
    result
}

fn flatten<'a>(cards: Vec<Card<'a>>, x: i32, y: i32, out: &mut Vec<Card<'a>>) {
    for mut c in cards {
        c.x = c.x.saturating_add(x);
        c.y = c.y.saturating_add(y);
        let (x, y) = (c.x + 3, c.y + 2);
        let children = std::mem::take(&mut c.children);
        out.push(c);
        flatten(children, x, y, out);
    }
}

fn subtree<'a>(
    cards: &[(&'a Value, usize)],
    i: &mut usize,
    depth: usize,
    level: Level,
    down: bool,
    links: &BTreeMap<&str, Vec<&str>>,
) -> Vec<Card<'a>> {
    let mut out = Vec::new();
    while let Some(&(card, d)) = cards.get(*i) {
        if depth != d {
            break;
        }
        *i += 1;
        let children = subtree(cards, i, depth + 1, level, down, links);
        out.push(draft(card, level, children));
    }
    pack(out, down, links)
}

fn sibling_links<'a>(order: &[(&'a Value, usize)]) -> BTreeMap<&'a str, Vec<&'a str>> {
    let mut paths = BTreeMap::new();
    let mut links = BTreeMap::<_, Vec<_>>::new();
    let mut lineage = Vec::new();
    for (card, depth) in order {
        lineage.truncate(*depth);
        lineage.push(text(card, "id"));
        paths.insert(text(card, "id"), lineage.clone());
    }
    for (card, _) in order {
        let target = &paths[text(card, "id")];
        for edge in items(card, "edges") {
            if let Some(source) = paths.get(text(edge, "from"))
                && let Some((&src, &dst)) = source.iter().zip(target).find(|(a, b)| a != b)
            {
                links.entry(dst).or_default().push(src);
            }
        }
    }
    links
}

#[path = "map_edges.rs"]
mod edge;
use edge::Edge;

fn plan(node: &Value, zoom: i32, (vw, vh): (i32, i32)) -> Plan<'_> {
    let down = match text(node, "flow") {
        "down" => true,
        "right" => false,
        _ => vw < 64,
    };
    let level = match zoom {
        0 | 1 => Level::Far,
        2 => Level::Normal,
        _ => Level::Near,
    };
    let order = canvas_map::card_order(node);
    let mut cards = Vec::new();
    flatten(
        subtree(&order, &mut 0, 0, level, down, &sibling_links(&order)),
        1,
        1,
        &mut cards,
    );
    let edges = edge::edges(&cards, down);
    let (mut w, mut h) = extent(&cards);
    w = w.saturating_add(1);
    h = h.saturating_add(1);
    for e in &edges {
        w = w.max(e.right);
        h = h.max(e.bottom);
    }
    if zoom == 0 && (w > vw || h > vh) {
        for card in &mut cards {
            let (cx, cy) = card.center();
            let scale = |p: i32, n: i32, v: i32| {
                (f64::from(p) / f64::from((n - 1).max(1)) * f64::from((v - 1).max(0))).round()
                    as i32
            };
            (card.x, card.y, card.w, card.h) = (scale(cx, w, vw), scale(cy, h, vh), 1, 1);
        }
        return Plan {
            cards,
            w: vw,
            h: vh,
            level: Level::Overview,
            edges: Vec::new(),
        };
    }
    Plan {
        cards,
        w,
        h,
        level,
        edges,
    }
}

fn clamp_axis(pos: i32, size: i32, viewport: i32) -> i32 {
    let delta = size - viewport;
    if delta < 0 {
        delta / 2
    } else {
        pos.clamp(0, delta)
    }
}

impl Plan<'_> {
    fn clamp(&self, pos: Camera, (w, h): (i32, i32)) -> Camera {
        Camera {
            x: clamp_axis(pos.x, self.w, w),
            y: clamp_axis(pos.y, self.h, h),
        }
    }
    fn centered(&self, (w, h): (i32, i32), focus: &str) -> Camera {
        let c = self.cards.iter().find(|c| c.id() == focus);
        let (x, y) = if self.level == Level::Overview {
            (self.w / 2, self.h / 2)
        } else {
            c.map_or((self.w / 2, self.h / 2), Card::center)
        };
        self.clamp(
            Camera {
                x: x - w / 2,
                y: y - h / 2,
            },
            (w, h),
        )
    }
}

pub(super) fn initial(node: &Value, selected_item: Option<&str>, viewport: (i32, i32)) -> MapState {
    let owner_zoom = node["zoom"].as_f64().unwrap_or_default();
    let zoom = if owner_zoom == 0. {
        0
    } else if owner_zoom < 0.8 {
        1
    } else if owner_zoom > 1.5 {
        3
    } else {
        2
    };
    let cards = items(node, "cards");
    let wanted = node["focus"].as_str().or(selected_item).unwrap_or_default();
    let focus = cards
        .iter()
        .position(|c| text(c, "id") == wanted)
        .unwrap_or_default();
    let map = plan(node, zoom, viewport);
    MapState {
        zoom,
        focus,
        camera: map.centered(viewport, card_id(node, focus)),
        node_id: text(node, "id").into(),
        manual: false,
        drag: None,
    }
}

pub(super) fn card_id(node: &Value, focus: usize) -> &str {
    items(node, "cards")
        .get(focus)
        .map_or("", |c| text(c, "id"))
}

pub(super) fn size(layout: &super::Geometry) -> (i32, i32) {
    (
        i32::from(layout.layout.inner()).max(1),
        (layout.list_height.saturating_sub(1) as i32).max(1),
    )
}

pub(super) fn move_camera(
    map: &mut MapState,
    node: &Value,
    viewport: (i32, i32),
    delta: (i32, i32),
) {
    let p = plan(node, map.zoom, viewport);
    let next = p.clamp(
        Camera {
            x: map.camera.x.saturating_add(delta.0),
            y: map.camera.y.saturating_add(delta.1),
        },
        viewport,
    );
    map.manual |= map.camera != next;
    map.camera = next;
}

pub(super) fn zoom(map: &mut MapState, node: &Value, viewport: (i32, i32), level: i32) {
    if map.zoom != level {
        map.zoom = level;
        map.camera = plan(node, level, viewport).centered(viewport, card_id(node, map.focus));
        map.manual = true;
    }
}

#[derive(Clone, Copy, Debug)]
pub(super) struct Drag {
    start: Camera,
    point: (i32, i32),
    moved: bool,
}

fn scale_cell(value: i32, from: i32, to: i32) -> i32 {
    (f64::from((to - 1).max(0)) * f64::from(value) / f64::from((from - 1).max(1)) + 0.5).floor()
        as i32
}

fn zoom_at(
    map: &mut MapState,
    node: &Value,
    viewport: (i32, i32),
    level: i32,
    (px, py): (i32, i32),
) {
    if map.zoom == level {
        return;
    }
    let old = plan(node, map.zoom, viewport);
    let new = plan(node, level, viewport);
    let camera = old.clamp(map.camera, viewport);
    let (x, y) = (camera.x + px, camera.y + py);
    let box_at = old
        .cards
        .iter()
        .rev()
        .find(|c| c.x <= x && x < c.x + c.w && c.y <= y && y < c.y + c.h)
        .and_then(|a| new.cards.iter().find(|b| b.id() == a.id()).map(|b| (a, b)));
    let (wx, wy) = box_at.map_or_else(
        || (scale_cell(x, old.w, new.w), scale_cell(y, old.h, new.h)),
        |(a, b)| {
            (
                b.x + scale_cell(x - a.x, a.w, b.w),
                b.y + scale_cell(y - a.y, a.h, b.h),
            )
        },
    );
    map.zoom = level;
    map.camera = new.clamp(
        Camera {
            x: wx - px,
            y: wy - py,
        },
        viewport,
    );
    map.manual = true;
}

/// The map owns a drag until release, even if the pointer leaves the map.
pub(super) fn pointer(
    map: &mut MapState,
    node: &Value,
    area: Rect,
    mouse: MouseEvent,
    count: i32,
) -> bool {
    if map.drag.is_none() && !area.contains(Position::new(mouse.column, mouse.row)) {
        return false;
    }
    let point = (
        i32::from(mouse.column) - i32::from(area.x),
        i32::from(mouse.row) - i32::from(area.y),
    );
    let viewport = (i32::from(area.width), i32::from(area.height));
    let locked = flag(node, "is_locked");
    match mouse.kind {
        MouseEventKind::Down(MouseButton::Left) => {
            map.drag = Some(Drag {
                start: map.camera,
                point,
                moved: false,
            });
        }
        MouseEventKind::Drag(MouseButton::Left) if !locked => {
            if let Some(drag) = &mut map.drag {
                let next = Camera {
                    x: drag.start.x + drag.point.0 - point.0,
                    y: drag.start.y + drag.point.1 - point.1,
                };
                map.camera = plan(node, map.zoom, viewport).clamp(next, viewport);
                map.manual = true;
                drag.moved = true;
            }
        }
        MouseEventKind::Up(_) => {
            if map.drag.take().is_some_and(|drag| !drag.moved) {
                click(map, node, viewport, point);
            }
        }
        MouseEventKind::ScrollUp | MouseEventKind::ScrollDown if !locked => {
            let step = if mouse.kind == MouseEventKind::ScrollUp {
                -1
            } else {
                1
            };
            if mouse.modifiers.contains(KeyModifiers::CONTROL) {
                zoom_at(map, node, viewport, (map.zoom - step).clamp(0, 3), point);
            } else if mouse.modifiers.contains(KeyModifiers::SHIFT) {
                move_camera(
                    map,
                    node,
                    viewport,
                    (step * count * (viewport.0 / 8).max(1), 0),
                );
            } else {
                move_camera(
                    map,
                    node,
                    viewport,
                    (0, step * count * (viewport.1 / 6).max(1)),
                );
            }
        }
        MouseEventKind::ScrollLeft | MouseEventKind::ScrollRight if !locked => {
            let step = if mouse.kind == MouseEventKind::ScrollLeft {
                -1
            } else {
                1
            };
            move_camera(
                map,
                node,
                viewport,
                (step * count * (viewport.0 / 8).max(1), 0),
            );
        }
        _ => {}
    }
    true
}

fn visible(c: &Card<'_>, at: Camera, (w, h): (i32, i32)) -> bool {
    c.x < at.x + w && at.x < c.x + c.w && c.y < at.y + h && at.y < c.y + c.h
}

pub(super) fn cycle(map: &mut MapState, node: &Value, (w, h): (i32, i32), backwards: bool) {
    let p = plan(node, map.zoom, (w, h));
    let current = p.clamp(map.camera, (w, h));
    let locked = flag(node, "is_locked");
    let list: Vec<_> = items(node, "cards")
        .iter()
        .enumerate()
        .filter_map(|(i, c)| {
            (!locked
                || p.cards
                    .iter()
                    .any(|b| b.id() == text(c, "id") && visible(b, current, (w, h))))
            .then_some(i)
        })
        .collect();
    if list.is_empty() {
        return;
    }
    let i = list
        .iter()
        .position(|&i| i == map.focus)
        .unwrap_or(if backwards { 0 } else { list.len() - 1 });
    let index = list[(i + if backwards { list.len() - 1 } else { 1 }) % list.len()];
    focus_card(map, node, (w, h), &p, index);
}

fn focus_card(map: &mut MapState, node: &Value, (w, h): (i32, i32), p: &Plan<'_>, index: usize) {
    let Some(c) = p.cards.iter().find(|c| c.id() == card_id(node, index)) else {
        return;
    };
    let pos = p.clamp(map.camera, (w, h));
    if flag(node, "is_locked") {
        if visible(c, pos, (w, h)) {
            map.focus = index;
        }
        return;
    }
    let axis = |pos: i32, a: i32, extent: i32, viewport: i32| {
        if extent > viewport {
            a + extent / 2 - viewport / 2
        } else {
            a.min(pos.max(a + extent - viewport))
        }
    };
    let next = p.clamp(
        Camera {
            x: axis(pos.x, c.x, c.w, w),
            y: axis(pos.y, c.y, c.h, h),
        },
        (w, h),
    );
    map.manual |= next != pos;
    map.camera = next;
    map.focus = index;
}

pub(super) fn click(map: &mut MapState, node: &Value, viewport: (i32, i32), at: (i32, i32)) {
    let p = plan(node, map.zoom, viewport);
    let camera = p.clamp(map.camera, viewport);
    let (x, y) = (camera.x + at.0, camera.y + at.1);
    if let Some(card) = p
        .cards
        .iter()
        .rev()
        .find(|c| c.x <= x && x < c.x + c.w && c.y <= y && y < c.y + c.h)
        && let Some(index) = items(node, "cards")
            .iter()
            .position(|c| text(c, "id") == card.id())
    {
        focus_card(map, node, viewport, &p, index);
    }
}

fn border(c: &Card<'_>) -> [&'static str; 6] {
    match text(c.value, "border") {
        "none" => [" "; 6],
        "double" => ["╔", "╗", "╚", "╝", "═", "║"],
        "thick" => ["┏", "┓", "┗", "┛", "━", "┃"],
        "dashed" => ["┌", "┐", "└", "┘", "╌", "╎"],
        "dotted" => ["┌", "┐", "└", "┘", "┄", "┆"],
        _ if c.frame() => ["╔", "╗", "╚", "╝", "═", "║"],
        _ => match text(c.value, "shape") {
            "diamond" => ["╱", "╲", "╲", "╱", "─", "│"],
            "pill" | "ellipse" | "rounded" | "cylinder" => ["╭", "╮", "╰", "╯", "─", "│"],
            _ => ["┌", "┐", "└", "┘", "─", "│"],
        },
    }
}

pub(super) fn paint(p: &mut Surface<'_>, node: &Value, map: &MapState, clip: Rect) -> String {
    let viewport = (i32::from(clip.width).max(1), i32::from(clip.height).max(1));
    let plan = plan(node, map.zoom, viewport);
    let camera = plan.clamp(map.camera, viewport);
    let id = card_id(node, map.focus);
    let selected: BTreeSet<_> = items(node, "selected_ids")
        .iter()
        .filter_map(Value::as_str)
        .collect();
    let prior = p.clip;
    p.clip = clip.intersection(prior);
    let reg = Modifier::empty();
    let mut draw = |x: i32, y: i32, s: &str, role| {
        let (x, y) = (x - camera.x, y - camera.y);
        if !(0..viewport.1).contains(&y) || x >= viewport.0 || x + width(s) as i32 <= 0 {
            return;
        }
        let mut pos = x;
        for ch in s.chars() {
            let mut utf = [0; 4];
            let token = ch.encode_utf8(&mut utf);
            let w = width(token) as i32;
            if pos >= 0 && pos + w <= viewport.0 {
                p.write(
                    usize::from(clip.x) + pos as usize,
                    usize::from(clip.y) + y as usize,
                    token,
                    (role, "dialog-bg", reg),
                );
            }
            pos += w;
        }
    };
    for e in &plan.edges {
        let role = if e.from == id || e.to == id {
            "dialog-hint-key"
        } else {
            "dialog-hint"
        };
        e.paint(camera, viewport, role, &mut draw);
    }
    for c in &plan.cards {
        if !visible(c, camera, viewport) {
            continue;
        }
        let role = if c.id() == id || selected.contains(c.id()) {
            "dialog-hint-key"
        } else {
            "dialog-fg"
        };
        if plan.level == Level::Overview {
            draw(c.x, c.y, if c.id() == id { "◆" } else { "•" }, role);
        } else if c.h == 1 {
            let w = (c.w - 2) as usize;
            draw(
                c.x,
                c.y,
                &format!("[{}]", pad_right(&ellipsize(&c.title, w), w)),
                role,
            );
        } else {
            let [tl, tr, bl, br, hz, vt] = border(c);
            let w = (c.w - 4) as usize;
            if c.frame() {
                let title = ellipsize(&c.title, w);
                draw(
                    c.x,
                    c.y,
                    &format!(
                        "{tl} {title} {}{tr}",
                        hz.repeat(w.saturating_sub(width(&title)))
                    ),
                    role,
                );
                for y in c.y + 1..c.y + c.h - 1 {
                    draw(c.x, y, vt, role);
                    draw(c.x + c.w - 1, y, vt, role);
                }
            } else {
                draw(c.x, c.y, &format!("{tl}{}{tr}", hz.repeat(w + 2)), role);
                for (i, body) in std::iter::once(&c.title).chain(&c.lines).enumerate() {
                    draw(
                        c.x,
                        c.y + 1 + i as i32,
                        &format!("{vt} {} {vt}", pad_right(&ellipsize(body, w), w)),
                        role,
                    );
                }
            }
            draw(
                c.x,
                c.y + c.h - 1,
                &format!("{bl}{}{br}", hz.repeat(w + 2)),
                role,
            );
        }
    }
    for e in &plan.edges {
        if let Some((x, y, label)) = &e.label {
            draw(
                *x,
                *y,
                label,
                if e.from == id || e.to == id {
                    "dialog-hint-key"
                } else {
                    "dialog-hint"
                },
            );
        }
    }
    for c in &plan.cards {
        if selected.contains(c.id()) {
            draw(
                c.x + i32::from(c.h > 1),
                c.y + i32::from(c.h > 1 && !c.frame()),
                if c.h == 1 && c.id() == id && plan.level == Level::Overview {
                    "◈"
                } else {
                    "●"
                },
                "dialog-hint-key",
            );
        }
    }
    p.clip = prior;
    let mut status = plan.level.name().to_owned();
    let locked = flag(node, "is_locked");
    if locked {
        status.push_str(" · Locked");
    }
    if let Some(c) = plan.cards.iter().find(|c| c.id() == id) {
        status.push_str(&format!(
            " · {}",
            ellipsize(&c.title, usize::from(clip.width).saturating_sub(24).max(2))
        ));
    }
    if map.manual && !locked {
        status.push_str(" · End: reset");
    }
    if clip.width > 66 {
        status.push_str(&format!(
            " · {},{} / {}×{}",
            camera.x.max(0),
            camera.y.max(0),
            plan.w,
            plan.h
        ));
    }
    status
}
