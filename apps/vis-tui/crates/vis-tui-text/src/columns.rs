//! Width and row plans for live views and Ask forms.

pub const GUTTER: usize = 2;
pub const MIN_CELL_WIDTH: usize = 24;

pub fn cell_width(width: Option<usize>, n: usize) -> Option<usize> {
    width.map(|w| ((w + 2) / n.max(1)).saturating_sub(2 + GUTTER).max(4))
}

pub fn row_fits(width: Option<usize>, n: usize) -> bool {
    n > 0 && cell_width(width, n).is_none_or(|w| w >= MIN_CELL_WIDTH)
}

pub fn natural_width(width: Option<usize>, rows: impl IntoIterator<Item = usize>) -> usize {
    rows.into_iter()
        .max()
        .unwrap_or(0)
        .max(1)
        .min(width.unwrap_or(usize::MAX).max(1))
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct Slot {
    pub x: usize,
    pub width: usize,
}

pub fn slots(inner: usize, n: usize) -> Vec<Slot> {
    let n = n.max(1);
    let width = (inner / n).max(1);
    (0..n)
        .map(|i| Slot {
            x: i * width,
            width: if i + 1 == n {
                inner.saturating_sub(i * width).max(1)
            } else {
                width
            },
        })
        .collect()
}

pub fn width_slots(inner: usize, widths: &[usize]) -> Vec<Slot> {
    let mut x = 0;
    widths
        .iter()
        .enumerate()
        .map(|(i, w)| {
            let room = inner.saturating_sub(x);
            let width = if i + 1 == widths.len() {
                room
            } else {
                (w + 2 + GUTTER).min(room)
            };
            let slot = Slot { x, width };
            x += width;
            slot
        })
        .collect()
}

pub fn row_slots(
    inner: usize,
    n: usize,
    explicit: Option<&[Slot]>,
    widths: Option<&[usize]>,
) -> Vec<Slot> {
    if let Some(explicit) = explicit {
        explicit
            .iter()
            .map(|s| Slot {
                width: s.width.min(inner.saturating_sub(s.x)),
                ..*s
            })
            .collect()
    } else if let Some(widths) = widths {
        width_slots(inner, widths)
    } else {
        slots(inner, n)
    }
}

#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub enum Gap {
    None,
    Xs,
    Sm,
    #[default]
    Md,
    Lg,
}

impl Gap {
    pub fn cells(self) -> usize {
        match self {
            Self::None => 0,
            Self::Xs => 1,
            Self::Sm => 2,
            Self::Md => 3,
            Self::Lg => 4,
        }
    }
}

#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub enum MinWidth {
    Xs,
    Sm,
    #[default]
    Md,
    Lg,
}

impl MinWidth {
    pub fn cells(self) -> usize {
        match self {
            Self::Xs => 16,
            Self::Sm => 24,
            Self::Md => 32,
            Self::Lg => 40,
        }
    }
}

#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub enum Align {
    Start,
    Center,
    End,
    #[default]
    Stretch,
}

#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub enum Justify {
    #[default]
    Start,
    Center,
    End,
    Between,
}

#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub enum Layout {
    #[default]
    Stack,
    FlexColumn {
        align: Align,
    },
    FlexRow {
        wraps: bool,
        align: Align,
        justify: Justify,
    },
    Grid {
        columns: Option<usize>,
        min: MinWidth,
    },
}

#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub struct Part<T> {
    pub rows: Vec<T>,
    /// A stretch row goes before the last row, not after it.
    pub stretch: Option<T>,
}

pub struct Child<N> {
    pub node: N,
    pub grows: bool,
    /// Buttons, menus, toggles, and badges must not be squeezed.
    pub keeps_width: bool,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum Row<T> {
    Single(T),
    Columns {
        slots: Vec<Slot>,
        cells: Vec<Option<T>>,
    },
    Overflow,
    Blank,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Plan<T> {
    pub rows: Vec<Row<T>>,
    pub parts: Vec<Part<T>>,
}

fn row_line(
    width: usize,
    gap: usize,
    justify: Justify,
    natural: &[usize],
    grows: &[bool],
) -> Vec<Slot> {
    let n = natural.len();
    let gaps = n.saturating_sub(1);
    let gap = gap.min(width.saturating_sub(n) / gaps.max(1));
    let room = width - gap * gaps;
    let total: usize = natural.iter().sum();
    let free = room.saturating_sub(total);
    let growths = grows.iter().filter(|&&grow| grow).count();
    let between = growths == 0 && justify == Justify::Between && gaps > 0;
    let mut x = if growths > 0 {
        0
    } else {
        match justify {
            Justify::Center => free / 2,
            Justify::End => free,
            _ => 0,
        }
    };
    let mut before = 0;
    let mut grown = 0;
    natural
        .iter()
        .zip(grows)
        .enumerate()
        .map(|(i, (&w, &grow))| {
            let after = before + w;
            let share = if grow {
                grown += 1;
                free * grown / growths - free * (grown - 1) / growths
            } else {
                0
            };
            let spacing = if between && i < gaps {
                free * (i + 1) / gaps - free * i / gaps
            } else {
                0
            };
            let cell = if total > room {
                room * after / total - room * before / total
            } else {
                w + share
            };
            let slot = Slot { x, width: cell };
            x += cell + gap + spacing;
            before = after;
            slot
        })
        .collect()
}

fn pack_lines(width: usize, gap: usize, natural: &[usize]) -> Vec<std::ops::Range<usize>> {
    let mut lines = Vec::new();
    let mut start = 0;
    let mut used = 0;
    for (i, &w) in natural.iter().enumerate() {
        if i > start && used + gap + w > width {
            lines.push(start..i);
            start = i;
        }
        used = if i == start { w } else { used + gap + w };
    }
    if start < natural.len() {
        lines.push(start..natural.len());
    }
    lines
}

fn join<N, T: Clone>(
    places: Vec<Slot>,
    children: &[Child<N>],
    align: Align,
    plan: &mut impl FnMut(&N, usize) -> Part<T>,
) -> Plan<T> {
    let parts: Vec<_> = places
        .iter()
        .enumerate()
        .map(|(i, slot)| {
            if let Some(child) = children.get(i).filter(|_| slot.width >= 4) {
                plan(&child.node, slot.width - 3)
            } else {
                Part {
                    rows: vec![],
                    stretch: None,
                }
            }
        })
        .collect();
    let height = parts.iter().map(|p| p.rows.len()).max().unwrap_or(0);
    let rows = (0..height)
        .map(|line| Row::Columns {
            slots: places.clone(),
            cells: parts
                .iter()
                .map(|p| {
                    let free = height - p.rows.len();
                    match align {
                        Align::Center => line.checked_sub(free / 2).and_then(|i| p.rows.get(i)),
                        Align::End => line.checked_sub(free).and_then(|i| p.rows.get(i)),
                        Align::Stretch if p.stretch.is_some() && !p.rows.is_empty() => {
                            let last = p.rows.len() - 1;
                            if line < last {
                                p.rows.get(line)
                            } else if line < last + free {
                                p.stretch.as_ref()
                            } else {
                                p.rows.last()
                            }
                        }
                        _ => p.rows.get(line),
                    }
                    .cloned()
                })
                .collect(),
        })
        .collect();
    Plan { rows, parts }
}

fn single<T: Clone>(part: Part<T>) -> Plan<T> {
    Plan {
        rows: part.rows.iter().cloned().map(Row::Single).collect(),
        parts: vec![part],
    }
}

/// The text width excludes the three cells of inset used by a laid-out child.
/// The result has blank gap rows between non-empty groups.
pub fn layout<N, T: Clone>(
    mode: Layout,
    text_width: Option<usize>,
    gap: Gap,
    children: &[Child<N>],
    mut plan: impl FnMut(&N, usize) -> Part<T>,
    mut measure: impl FnMut(usize, &Part<T>) -> usize,
) -> Plan<T> {
    let text = text_width.unwrap_or(1000).max(1);
    let width = text + 3;
    let gap = gap.cells();
    let mut out = Plan {
        rows: Vec::new(),
        parts: Vec::new(),
    };
    let mut append = |piece: Plan<T>| {
        if !piece.rows.is_empty() && !out.rows.is_empty() {
            out.rows.extend((0..gap).map(|_| Row::Blank));
        }
        out.rows.extend(piece.rows);
        out.parts.extend(piece.parts);
    };
    match mode {
        Layout::Grid { columns, min } => {
            let n = ((width + gap) / (min.cells() + gap))
                .min(columns.unwrap_or(usize::MAX))
                .max(1);
            if n == 1 {
                for child in children {
                    append(single(plan(&child.node, text)));
                }
            } else {
                let room = width - gap * (n - 1);
                let places: Vec<_> = (0..n)
                    .map(|i| {
                        let left = room * i / n;
                        Slot {
                            x: left + gap * i,
                            width: room * (i + 1) / n - left,
                        }
                    })
                    .collect();
                for group in children.chunks(n) {
                    append(join(places.clone(), group, Align::Start, &mut plan));
                }
            }
        }
        Layout::FlexRow {
            wraps,
            align,
            justify,
        } => {
            let natural: Vec<_> = children
                .iter()
                .map(|c| (3 + measure(text, &plan(&c.node, text))).min(width))
                .collect();
            let grows: Vec<_> = children.iter().map(|c| c.grows).collect();
            let slots = row_line(width, gap, justify, &natural, &grows);
            let clipped = slots
                .iter()
                .zip(children)
                .zip(&natural)
                .any(|((s, child), &want)| s.width < 4 || (child.keeps_width && s.width < want));
            let groups = if wraps || clipped {
                pack_lines(width, gap, &natural)
            } else if children.is_empty() {
                vec![]
            } else {
                std::iter::once(0..children.len()).collect()
            };
            let n = groups.len();
            for (i, group) in groups.into_iter().enumerate() {
                let places = row_line(
                    width,
                    gap,
                    justify,
                    &natural[group.clone()],
                    &grows[group.clone()],
                );
                let mut piece = join(places, &children[group], align, &mut plan);
                if !wraps && i + 1 < n {
                    piece.rows.push(Row::Overflow);
                }
                append(piece);
            }
        }
        _ => {
            for child in children {
                let part = plan(&child.node, text);
                if let Layout::FlexColumn { align } = mode
                    && align != Align::Stretch
                {
                    let w = (3 + measure(text, &part)).min(width);
                    let free = width - w;
                    let x = match align {
                        Align::Center => free / 2,
                        Align::End => free,
                        _ => 0,
                    };
                    append(join(
                        vec![Slot { x, width: w }],
                        std::slice::from_ref(child),
                        Align::Start,
                        &mut plan,
                    ));
                } else {
                    append(single(part));
                }
            }
        }
    }
    out
}

/// Zip column rows without a slot plan. The caller derives label and focus
/// flags from each row's own metadata.
pub fn zip<T>(columns: &[Vec<T>]) -> Vec<Vec<Option<&T>>> {
    (0..columns.iter().map(Vec::len).max().unwrap_or(0))
        .map(|line| columns.iter().map(|rows| rows.get(line)).collect())
        .collect()
}
