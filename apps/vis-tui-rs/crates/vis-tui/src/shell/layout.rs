use ratatui::layout::{Position, Rect};

#[derive(Clone, Copy, Debug, Default)]
pub struct Heights {
    pub header: u16,
    pub dock: u16,
    pub queue: u16,
    pub attachments: u16,
    pub composer: u16,
    pub footer: u16,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Slot {
    Header,
    HeaderGap,
    Transcript,
    Dock,
    Queue,
    Echo,
    Attachments,
    Composer,
    Footer,
    Sidebar,
    Panel,
    Overlay,
}

pub const ORDER: [Slot; 9] = [
    Slot::Header,
    Slot::HeaderGap,
    Slot::Transcript,
    Slot::Dock,
    Slot::Queue,
    Slot::Echo,
    Slot::Attachments,
    Slot::Composer,
    Slot::Footer,
];

#[derive(Clone, Debug, Default)]
pub struct Layout {
    sections: [Rect; 9],
    pub sidebar: Rect,
    pub panel: Rect,
    pub overlay: Rect,
}

impl Layout {
    pub fn area(&self, slot: Slot) -> Rect {
        match slot {
            Slot::Sidebar => self.sidebar,
            Slot::Panel => self.panel,
            Slot::Overlay => self.overlay,
            _ => self.sections[slot as usize],
        }
    }

    pub fn at(&self, p: Position) -> Option<Slot> {
        [
            Slot::Panel,
            Slot::Sidebar,
            Slot::Composer,
            Slot::Attachments,
            Slot::Dock,
            Slot::Transcript,
            Slot::Header,
            Slot::Footer,
        ]
        .into_iter()
        .find(|&slot| self.area(slot).contains(p))
    }
}

pub fn frame(area: Rect, h: Heights) -> Layout {
    let mut heights = [
        h.header,
        1,
        0,
        h.dock,
        h.queue,
        1,
        h.attachments,
        h.composer,
        h.footer,
    ];
    let total: u32 = heights.iter().map(|h| u32::from(*h)).sum();
    heights[2] = u32::from(area.height).saturating_sub(total) as u16;
    let mut y = area.y;
    let sections = heights.map(|height| {
        let height = height.min(area.bottom().saturating_sub(y));
        let section = Rect::new(area.x, y, area.width, height);
        y = y.saturating_add(height);
        section
    });
    Layout {
        sections,
        overlay: area,
        ..Layout::default()
    }
}

pub fn zen_column(area: Rect) -> Rect {
    let ratio = (1.0 + f64::sqrt(5.0)) / 2.0;
    let width = ((f64::from(area.width) / ratio).round() as u16)
        .max(60)
        .min(area.width);
    Rect::new(
        area.x.saturating_add((area.width - width) / 2),
        area.y,
        width,
        area.height,
    )
}

pub fn split_width(area: Rect, sidebar: u16, panel: u16) -> (Rect, Rect, Rect) {
    let sidebar = sidebar.min(area.width);
    let panel = panel.min(area.width - sidebar);
    let chat = area.width - sidebar - panel;
    (
        Rect::new(area.x, area.y, sidebar, area.height),
        Rect::new(area.x.saturating_add(sidebar), area.y, chat, area.height),
        Rect::new(
            area.right().saturating_sub(panel),
            area.y,
            panel,
            area.height,
        ),
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn chrome_owns_fixed_rows_and_transcript_grows() {
        let h = Heights {
            header: 3,
            dock: 2,
            queue: 0,
            attachments: 3,
            composer: 3,
            footer: 2,
        };
        let base = frame(Rect::new(0, 0, 80, 24), h);
        let bigger = frame(Rect::new(5, 0, 120, 40), h);
        assert_eq!(base.area(Slot::Transcript), Rect::new(0, 4, 80, 9));
        assert_eq!(bigger.area(Slot::Transcript), Rect::new(5, 4, 120, 25));
        assert_eq!(
            bigger.area(Slot::Echo).bottom(),
            bigger.area(Slot::Attachments).y
        );
        assert_eq!(
            bigger.area(Slot::Attachments).bottom(),
            bigger.area(Slot::Composer).y
        );
        assert_eq!(bigger.area(Slot::Footer).bottom(), 40);
        assert_eq!(
            frame(Rect::new(0, 0, 5, 2), h)
                .area(Slot::Transcript)
                .height,
            0
        );
    }
}
