//! Transcript team card, on the message surface.

use super::{
    dock::{Action, Hit},
    model::{self, Agent, LeaderTurn, Row, TeamClock},
    paint::{BOLD, Paint, ink},
};
use ratatui::{
    buffer::Buffer,
    layout::Rect,
    style::{Color, Style},
};
use vis_tui_theme::Palette;
use vis_tui_width::{ellipsize, width};

pub fn node_id(turn: &str) -> String {
    format!("agent-team:{turn}")
}

pub struct Card<'a> {
    pub rows: Vec<Row<'a>>,
    pub clock: Option<&'a TeamClock>,
    pub expanded: bool,
}

impl<'a> Card<'a> {
    pub fn from_turn(
        turn: &str,
        agents: &'a [Agent],
        leader: Option<&'a LeaderTurn>,
        clock: Option<&'a TeamClock>,
        expanded: bool,
    ) -> Option<Self> {
        let mut rows = model::turn_rows(turn, agents);
        if rows.is_empty() {
            return None;
        }
        if let Some(leader) = leader
            .and_then(LeaderTurn::row)
            .filter(|r| !r.note.is_empty())
        {
            rows.insert(0, leader);
        }
        Some(Self {
            rows,
            clock,
            expanded,
        })
    }

    pub fn height(&self) -> usize {
        if !self.expanded {
            3
        } else {
            7 + self.rows.len() + usize::from(self.rows.first().is_some_and(Row::leader))
        }
    }
}

pub fn render(
    area: Rect,
    buffer: &mut Buffer,
    card: &Card<'_>,
    now: i64,
    background: Color,
    palette: &dyn Palette,
) -> Vec<Hit> {
    let mut p = Paint {
        area,
        buffer,
        palette,
    };
    if area.height < 2 {
        return Vec::new();
    }
    let base = ink(p.color("code-block-fg"), background);
    let muted = ink(p.color("dialog-hint"), background);
    let cols = i32::from(area.width);
    p.fill(0, 1, cols, 1, base);
    let mut paint = |x, text: &str, style| clipped(&mut p, x, 1, text, style);
    paint(0, if card.expanded { "▾" } else { "▸" }, muted);
    paint(2, "TEAM", base.add_modifier(BOLD));
    let agents: Vec<_> = card.rows.iter().filter(|row| !row.leader()).collect();
    let mut x = 8;
    for agent in agents.iter().take(3) {
        let color = super::dock::tone_color(palette, agent.tone(), background);
        paint(x, "●", ink(color, background));
        x += 2;
    }
    if agents.len() > 3 {
        let more = format!("+{} more", agents.len() - 3);
        paint(x + 1, &more, muted);
        x += 1 + width(&more) as i32;
    }
    if let Some(time) = card
        .clock
        .filter(|c| c.busy_started_at.is_none())
        .and_then(|c| model::duration(c.elapsed(0)))
    {
        paint(if agents.is_empty() { 8 } else { x + 2 }, &time, muted);
    }
    let mut hits = vec![Hit {
        bounds: Rect::new(area.x, area.y + 1, area.width, 1),
        action: Action::Toggle,
    }];
    if card.expanded {
        Table::new(usize::from(area.width), &card.rows, now).paint(&mut p, &mut hits, background);
    }
    hits
}

fn clipped(p: &mut Paint<'_>, x: i32, y: i32, text: &str, style: Style) {
    let room = i32::from(p.area.width) - x;
    if room > 0 {
        p.text(x, y, &ellipsize(text, room as usize), style);
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Key {
    Number,
    Role,
    Agent,
    Detail,
    Status,
    Time,
}
impl Key {
    const fn title(self) -> &'static str {
        match self {
            Self::Number => "#",
            Self::Role => "Role",
            Self::Agent => "Agent",
            Self::Detail => "Detail",
            Self::Status => "Status",
            Self::Time => "Time",
        }
    }
}

#[derive(Clone, Copy)]
struct Column(Key, usize);
fn table_width(cols: &[Column]) -> usize {
    1 + cols.iter().map(|Column(_, w)| w + 3).sum::<usize>()
}

fn columns(room: usize, rows: &[Row<'_>]) -> Vec<Column> {
    use Key::*;
    let number = rows
        .iter()
        .any(|r| r.key.is_some())
        .then_some(Column(Number, 1));
    let mut c: Vec<_> = number.into_iter().collect();
    let role = Column(Role, model::role_width().max(4));
    let title_w = rows
        .iter()
        .map(|r| width(&r.label))
        .max()
        .unwrap_or(0)
        .max(5)
        .min(model::title_width());
    let status = Column(
        Status,
        rows.iter()
            .map(|r| width(&r.word))
            .max()
            .unwrap_or(0)
            .max(6),
    );
    let time = Column(
        Time,
        if rows.iter().any(Row::leader) {
            width("59m 59s (waited 59m 59s)")
        } else {
            7
        },
    );
    for with_role in [true, false] {
        let mut cols = c.clone();
        if with_role {
            cols.push(role);
        }
        cols.extend([Column(Agent, title_w), status, time]);
        let detail = room.saturating_sub(table_width(&cols) + 3);
        if detail >= 12 {
            cols.insert(cols.len() - 2, Column(Detail, detail));
            return cols;
        }
    }
    for extra in [vec![status, time], vec![status]] {
        let title = room.saturating_sub(table_width(&c) + table_width(&extra) + 2);
        if title >= title_w.min(10) {
            c.push(Column(Agent, title));
            c.extend(extra);
            return c;
        }
    }
    let title = room.saturating_sub(table_width(&c) + status.1 + 6).max(4);
    c.extend([Column(Agent, title), status]);
    c
}

struct Table<'a> {
    cols: Vec<Column>,
    rows: &'a [Row<'a>],
    now: i64,
}

impl<'a> Table<'a> {
    fn new(room: usize, rows: &'a [Row<'a>], now: i64) -> Self {
        Self {
            cols: columns(room, rows),
            rows,
            now,
        }
    }

    fn paint(&self, p: &mut Paint<'_>, hits: &mut Vec<Hit>, bg: Color) {
        let base = ink(p.color("code-block-fg"), bg);
        let chrome = ink(p.color("code-border-fg"), bg);
        let span = table_width(&self.cols).min(usize::from(p.area.width)) as i32;
        let leader = self.rows.first().is_some_and(Row::leader);
        let mut x = 0;
        let merge_at = self.cols.windows(2).find_map(|pair| {
            x += pair[0].1 + 3;
            (pair[0].0 == Key::Agent && pair[1].0 == Key::Detail).then_some(x)
        });
        let rule = |left, mid, right, cut| {
            let mut out = String::new();
            out.push(left);
            let mut x = 0;
            for (i, col) in self.cols.iter().enumerate() {
                out.push_str(&"─".repeat(col.1 + 2));
                x += col.1 + 3;
                out.push(if i + 1 == self.cols.len() {
                    right
                } else if let Some((at, mark)) = cut
                    && x == at
                {
                    mark
                } else {
                    mid
                });
            }
            out
        };
        let mid = |p: &mut Paint<'_>, y, cut| {
            p.fill(0, y, span, 1, base);
            clipped(p, 0, y, &rule('├', '┼', '┤', cut), chrome);
        };
        p.fill(0, 2, span, 1, base);
        clipped(p, 0, 2, &rule('┌', '┬', '┐', None), chrome);
        self.row(p, 3, None, &self.cols, bg);
        mid(p, 4, merge_at.filter(|_| leader).map(|x| (x, '┴')));
        let mut y = 5;
        for row in self.rows {
            let mut cols = self.cols.clone();
            if row.leader()
                && let Some(i) = cols.iter().position(|c| c.0 == Key::Agent)
            {
                cols[i].0 = Key::Detail;
                if cols.get(i + 1).is_some_and(|c| c.0 == Key::Detail) {
                    cols[i].1 += cols.remove(i + 1).1 + 3;
                }
            }
            p.fill(0, y, span, 1, base);
            self.row(p, y, Some(row), &cols, bg);
            if let Some(sid) = row.session_to_open()
                && y < i32::from(p.area.height)
            {
                hits.push(Hit {
                    bounds: Rect::new(p.area.x, p.area.y + y as u16, p.area.width, 1),
                    action: Action::Agent(sid.into()),
                });
            }
            y += 1;
            if row.leader() {
                mid(p, y, merge_at.map(|x| (x, '┬')));
                y += 1;
            }
        }
        p.fill(0, y, span, 1, base);
        clipped(p, 0, y, &rule('└', '┴', '┘', None), chrome);
    }

    fn row(&self, p: &mut Paint<'_>, y: i32, row: Option<&Row<'_>>, cols: &[Column], bg: Color) {
        let chrome = ink(p.color("code-border-fg"), bg);
        p.fill(
            0,
            y,
            table_width(&self.cols).min(usize::from(p.area.width)) as i32,
            1,
            ink(p.color("code-block-fg"), bg),
        );
        clipped(p, 0, y, "│", chrome);
        let mut x = 0;
        for &Column(key, w) in cols {
            let (text, c, bold) = if let Some(row) = row {
                let pal = p.palette;
                let color = match key {
                    Key::Role => super::dock::role_color(pal, row.role_key, bg),
                    Key::Status => super::dock::tone_color(pal, row.tone(), bg),
                    Key::Number => p.color("dialog-hint-key"),
                    Key::Agent => p.color("code-block-fg"),
                    _ => p.color("dialog-hint"),
                };
                let text = match key {
                    Key::Number => row.key.map_or_else(String::new, |n| n.to_string()),
                    Key::Time => row.time(self.now, false),
                    Key::Role => row.role.clone(),
                    Key::Agent => row.label.clone(),
                    Key::Status => row.word.clone(),
                    Key::Detail => row.note.clone(),
                };
                (
                    text,
                    color,
                    matches!(key, Key::Number | Key::Agent | Key::Status),
                )
            } else {
                (key.title().to_owned(), p.color("code-block-fg"), true)
            };
            let text = ellipsize(&text, w);
            let offset = if key == Key::Time && row.is_some() {
                w - width(&text)
            } else {
                0
            };
            x += w as i32 + 3;
            clipped(p, x, y, "│", chrome);
            let style = if bold {
                ink(c, bg).add_modifier(BOLD)
            } else {
                ink(c, bg)
            };
            let at = x - w as i32 - 1 + offset as i32;
            if key == Key::Detail && row.is_some() {
                p.marked(at, y, &text, style, ink(p.color("code-block-fg"), bg));
            } else {
                clipped(p, at, y, &text, style);
            }
        }
    }
}
