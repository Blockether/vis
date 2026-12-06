//! Toast geometry, colors, and pointer targets.

use super::{
    notifications::{Level, Notice, Page},
    paint::{BOLD, LINK, Paint, ink, legible},
};
use ratatui::{buffer::Buffer, layout::Rect};
use vis_tui_theme::{Palette, mix_color};
use vis_tui_width::{ellipsize, width, word_wrap};

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum LinkTarget {
    Path(String),
    Url(String),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ToastAction {
    Dismiss,
    Next,
    Link(LinkTarget),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Hit {
    pub bounds: Rect,
    pub id: String,
    pub action: ToastAction,
}

#[derive(Clone, Debug, PartialEq, Eq)]
struct Link {
    line: usize,
    col: usize,
    width: usize,
    target: LinkTarget,
}

#[derive(Clone, Debug, PartialEq)]
pub struct Card {
    pub id: String,
    pub level: Level,
    pub heading: Option<String>,
    pub title: Option<String>,
    pub lines: Vec<String>,
    pub pager: Option<String>,
    pub fraction: Option<f64>,
    pub bounds: Rect,
    links: Vec<Link>,
}

type Span = (usize, usize, LinkTarget);

fn scheme(s: &str) -> Option<usize> {
    ["http://", "https://", "file:///"]
        .into_iter()
        .find(|p| s.get(..p.len()).is_some_and(|s| s.eq_ignore_ascii_case(p)))
        .map(str::len)
}

fn trim_url(mut s: &str) -> &str {
    while let Some(c) = s.chars().next_back() {
        let open = match c {
            ')' => Some('('),
            ']' => Some('['),
            '}' => Some('{'),
            _ => None,
        };
        if ".,:;!?\'\"*_~".contains(c)
            || open.is_some_and(|o| s.matches(c).count() > s.matches(o).count())
        {
            s = &s[..s.len() - c.len_utf8()];
        } else {
            break;
        }
    }
    s
}

fn spans(notice: &Notice) -> Vec<Span> {
    let mut out: Vec<Span> = Vec::new();
    let mut add = |a, b, target| {
        if !out.iter().any(|&(s, e, _)| a < e && s < b) {
            out.push((a, b, target));
        }
    };
    for link in &notice.links {
        if !link.text.is_empty()
            && let Some(at) = notice.text.find(&link.text)
        {
            add(
                at,
                at + link.text.len(),
                LinkTarget::Path(link.path.clone()),
            );
        }
    }
    let mut from = 0;
    for (at, _) in notice.text.char_indices() {
        if at < from
            || at != 0
                && (notice.text.as_bytes()[at - 1].is_ascii_alphanumeric()
                    || notice.text.as_bytes()[at - 1] == b'_')
        {
            continue;
        }
        let rest = &notice.text[at..];
        let Some(prefix) = scheme(rest) else { continue };
        let len = rest
            .find(|c: char| c.is_whitespace() || c == '\u{feff}' || "<>\"`".contains(c))
            .unwrap_or(rest.len());
        let url = trim_url(&rest[..len]);
        if url.len() > prefix {
            add(at, at + url.len(), LinkTarget::Url(url.to_owned()));
            // The matcher takes one non-word as look-behind in the reference.
            from = at + len + 1;
        }
    }
    out.sort_by_key(|span| span.0);
    out
}

fn link_segments(notice: &Notice, raw: &[String], shown: &[String]) -> Vec<Link> {
    let spans = spans(notice);
    let mut from = 0;
    let mut links = Vec::new();
    for (i, (line, visible)) in raw.iter().zip(shown).enumerate() {
        let Some(index) = notice.text[from..].find(line) else {
            continue;
        };
        let start = from + index;
        from = start + line.len();
        for (s, e, target) in &spans {
            let a = (*s).max(start);
            let b = (*e).min(from);
            if a < b {
                let col = width(&line[..a - start]);
                let w = width(&line[a - start..b - start]).min(width(visible).saturating_sub(col));
                if w != 0 {
                    links.push(Link {
                        line: i,
                        col,
                        width: w,
                        target: target.clone(),
                    });
                }
            }
        }
    }
    links
}

pub fn layout(page: Page<'_>, area: Rect) -> Option<Card> {
    let max = usize::from(area.width).min(56);
    if max < 28 {
        return None;
    }
    let notice = page.notice;
    let pager = (page.total > 1).then(|| format!("{}/{}", page.index + 1, page.total));
    let heading = match (&notice.title, &notice.source) {
        (Some(t), Some(s)) => Some(format!("{t} · {s}")),
        (a, b) => a.as_ref().or(b.as_ref()).cloned(),
    }
    .map(|s| ellipsize(&s, max - 6).into_owned())
    .filter(|s| !s.is_empty());
    let chrome = 4 + if heading.is_some() { 2 } else { 0 } + usize::from(pager.is_some());
    let room = usize::from(area.height).saturating_sub(chrome);
    if room == 0 {
        return None;
    }
    let limit = room.min(4);
    let raw: Vec<_> = word_wrap(&notice.text, max - 4)
        .into_iter()
        .filter(|l| !l.is_empty())
        .collect();
    let mut lines: Vec<_> = raw.iter().take(limit).cloned().collect();
    if raw.len() > limit {
        lines[limit - 1] = ellipsize(&format!("{} …", lines[limit - 1]), max - 4).into_owned();
    }
    let width = [
        28,
        heading.as_deref().map_or(0, |h| 6 + width(h)),
        pager.as_deref().map_or(0, |p| 4 + width(p)),
        4 + lines.iter().map(|l| width(l)).max().unwrap_or(0),
    ]
    .into_iter()
    .max()
    .unwrap_or(28)
    .min(max);
    let fraction = page
        .remaining_ms
        .zip(notice.ttl_ms)
        .filter(|(_, ttl)| *ttl > 0)
        .map(|(left, ttl)| (left as f64 / ttl as f64).min(1.0));
    Some(Card {
        id: notice.id.clone(),
        level: notice.level,
        title: notice.title.clone(),
        heading,
        pager,
        fraction,
        bounds: Rect::new(area.x, area.y, width as u16, (chrome + lines.len()) as u16),
        links: link_segments(notice, &raw, &lines),
        lines,
    })
}

pub fn cards(
    global: Option<Page<'_>>,
    session: Option<Page<'_>>,
    screen: Rect,
    transcript: Rect,
) -> [Option<Card>; 2] {
    let global = global.and_then(|page| {
        layout(
            page,
            Rect::new(
                screen.x.saturating_add(2),
                screen.y,
                screen.width.saturating_sub(4),
                screen.height,
            ),
        )
    });
    let left = transcript.x.saturating_add(2);
    let top = global
        .as_ref()
        .filter(|card| left < card.bounds.right())
        .map_or(transcript.y, |g| {
            transcript.y.max(g.bounds.bottom().saturating_add(1))
        });
    let rows = transcript.bottom().saturating_sub(top).saturating_sub(1);
    let session = session.and_then(|page| {
        layout(
            page,
            Rect::new(left, top, transcript.width.saturating_sub(4), rows),
        )
    });
    [global, session]
}

impl Card {
    fn text_row(&self) -> u16 {
        self.bounds.y + 2 + if self.heading.is_some() { 2 } else { 0 }
    }

    pub fn hit_regions(&self) -> Vec<Hit> {
        let right = self.bounds.right() - 1;
        let hit = |bounds, action| Hit {
            bounds,
            id: self.id.clone(),
            action,
        };
        let mut out = vec![hit(
            Rect::new(right - 3, self.bounds.y + 1, 3, 1),
            ToastAction::Dismiss,
        )];
        if let Some(pager) = &self.pager {
            let cols = width(pager) as u16;
            out.push(hit(
                Rect::new(right - 1 - cols, self.bounds.bottom() - 2, cols, 1),
                ToastAction::Next,
            ));
        }
        out.extend(self.links.iter().map(|link| {
            hit(
                Rect::new(
                    self.bounds.x + 2 + link.col as u16,
                    self.text_row() + link.line as u16,
                    link.width as u16,
                    1,
                ),
                ToastAction::Link(link.target.clone()),
            )
        }));
        out
    }
}

pub fn paint(card: &Card, buffer: &mut Buffer, palette: &dyn Palette) {
    let mut p = Paint {
        buffer,
        area: card.bounds,
        palette,
    };
    let cols = i32::from(card.bounds.width);
    let rows = i32::from(card.bounds.height);
    let inner = cols as usize - 2;
    let bg = mix_color(p.color("dialog-bg"), p.color("text-fg"), 0.09);
    let edge_role = match card.level {
        Level::Info => "link-chrome-fg",
        Level::Success => "status-ok",
        Level::Warn => "footer-warning-fg",
        Level::Error => "status-bad",
    };
    let edge = ink(legible(palette, p.color(edge_role), bg), bg);
    let base = ink(p.color("dialog-fg"), bg);
    let muted = ink(legible(palette, p.color("footer-fg-muted"), bg), bg);
    p.fill(0, 0, cols, rows, base);
    let rule = "─".repeat(inner);
    p.text(0, 0, &format!("╭{rule}╮"), edge);
    for y in 1..rows - 1 {
        p.text(0, y, "│", edge);
        p.text(cols - 1, y, "│", edge);
    }
    p.text(0, rows - 1, &format!("╰{rule}╯"), edge);
    if let Some(fraction) = card.fraction {
        p.text(
            1,
            rows - 1,
            &"▀".repeat((fraction * inner as f64).ceil() as usize),
            edge,
        );
    }
    if let Some(heading) = &card.heading {
        p.text(2, 2, heading, muted);
        if let Some(title) = &card.title {
            let end = heading
                .char_indices()
                .nth(title.chars().count())
                .map_or(heading.len(), |(i, _)| i);
            p.text(2, 2, &heading[..end], base.add_modifier(BOLD));
        }
        p.text(2, 3, &"▔".repeat(width(heading)), muted);
    }
    p.text(cols - 3, 1, "✕", base.add_modifier(BOLD));
    let text_y = i32::from(card.text_row() - card.bounds.y);
    for (i, line) in card.lines.iter().enumerate() {
        p.text(2, text_y + i as i32, line, base);
    }
    let link_ink = legible(palette, p.color("link-chrome-fg"), bg);
    for link in &card.links {
        let start = card.bounds.x + 2 + link.col as u16;
        let y = card.text_row() + link.line as u16;
        for x in start..start + link.width as u16 {
            if let Some(cell) = p.buffer.cell_mut((x, y)) {
                cell.set_fg(link_ink);
                cell.modifier.insert(LINK);
            }
        }
    }
    if let Some(pager) = &card.pager {
        p.text(cols - 2 - width(pager) as i32, rows - 2, pager, muted);
    }
}
