//! Committed scroll intent stays separate from the animated row.

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
enum Debt {
    #[default]
    None,
    Rows(usize),
    All,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Scroll {
    offset: Option<usize>,
    position: Option<usize>,
    owed: Debt,
}

impl Scroll {
    pub fn following(self) -> bool {
        self.offset.is_none()
    }
    pub fn waiting(self) -> bool {
        self.owed != Debt::None
    }
    pub fn parked(self) -> Option<usize> {
        self.offset
    }
    pub fn desired(self, bottom: usize) -> usize {
        self.offset.unwrap_or(bottom).min(bottom)
    }
    pub fn displayed(self, bottom: usize) -> usize {
        self.position.unwrap_or_else(|| self.desired(bottom))
    }
    pub fn animating(self, bottom: usize) -> bool {
        self.displayed(bottom) != self.desired(bottom)
    }
    pub fn show_latest(self, bottom: usize) -> bool {
        !self.following() && self.displayed(bottom) < bottom
    }
    pub fn settle(&mut self) {
        if self.following() {
            self.position = None;
        }
    }
    pub fn resize(&mut self) {
        self.position = None;
        self.owed = Debt::None;
    }
    pub fn no_older(&mut self) {
        self.owed = Debt::None;
    }
    pub fn top(&mut self, older: bool) {
        *self = Self {
            offset: Some(0),
            owed: if older { Debt::All } else { Debt::None },
            ..Self::default()
        };
    }
    /// Freeze the painted position before a disclosure changes the row count.
    pub fn park(&mut self, bottom: usize) {
        *self = Self {
            offset: Some(self.displayed(bottom)),
            ..Self::default()
        };
    }
    pub fn jump_to(&mut self, row: usize, bottom: usize) {
        *self = Self {
            offset: (row < bottom).then_some(row),
            ..Self::default()
        };
    }
    pub fn latest(&mut self, bottom: usize) {
        *self = Self {
            position: Some(self.displayed(bottom)),
            ..Self::default()
        };
    }
    pub fn up(&mut self, amount: usize, bottom: usize, debt_limit: usize) {
        let base = self.offset.unwrap_or(bottom);
        let owed = match (debt_limit, self.owed) {
            (0, _) => Debt::None,
            (_, Debt::All) => Debt::All,
            (limit, owed) => {
                let prev = if let Debt::Rows(n) = owed { n } else { 0 };
                match prev.saturating_add(amount.saturating_sub(base)).min(limit) {
                    0 => Debt::None,
                    n => Debt::Rows(n),
                }
            }
        };
        *self = Self {
            offset: Some(base.saturating_sub(amount)),
            position: Some(self.displayed(bottom)),
            owed,
        };
    }
    pub fn down(&mut self, amount: usize, bottom: usize) {
        let want = self.offset.unwrap_or(bottom).saturating_add(amount);
        *self = Self {
            offset: (want < bottom).then_some(want),
            position: Some(self.displayed(bottom)),
            owed: Debt::None,
        };
    }
    pub fn tick(&mut self, bottom: usize) {
        let target = self.desired(bottom);
        let current = self.displayed(bottom);
        let distance = current.abs_diff(target);
        if distance == 0 {
            self.position = None;
            return;
        }
        let step = distance.saturating_mul(35).div_ceil(100).max(1);
        self.position = Some(if current < target {
            current.saturating_add(step).min(target)
        } else {
            current.saturating_sub(step).max(target)
        });
    }
    pub fn refine(&mut self, position: usize, goal: Option<usize>) {
        if let Some(goal) = goal {
            self.offset = Some(goal);
        }
        if self.position.is_some() {
            self.position = Some(position);
        }
    }
    pub fn reanchor(&mut self, anchored: usize, delta: isize) {
        if let Some(at) = self.offset.as_mut() {
            *at = at.saturating_add_signed(delta);
        }
        self.position = Some(anchored);
    }
    pub fn prepend(&mut self, added: usize) {
        let Some(offset) = self.offset.filter(|_| added != 0) else {
            return;
        };
        let shifted = offset.saturating_add(added);
        let (paid, owed) = match self.owed {
            Debt::None => (0, Debt::None),
            Debt::All => (shifted, Debt::All),
            Debt::Rows(n) if n > shifted => (shifted, Debt::Rows(n - shifted)),
            Debt::Rows(n) => (n, Debt::None),
        };
        self.offset = Some(shifted - paid);
        self.position = if owed == Debt::All {
            None
        } else if let Some(pos) = self.position {
            Some(pos.saturating_add(added))
        } else {
            (paid > 0).then_some(shifted)
        };
        self.owed = owed;
    }
}

pub fn wheel_step(visible: usize) -> usize {
    (visible.saturating_add(2) / 4).clamp(1, 3)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn wheel_step_is_proportional_on_short_surfaces() {
        assert_eq!([0, 4, 6, 9, 10, 20].map(wheel_step), [1, 1, 2, 2, 3, 3]);
    }

    #[test]
    fn mixed_wheel_intent_uses_the_committed_target() {
        let mut s = Scroll::default();
        s.up(20, 100, 0);
        assert_eq!(s.displayed(100), 100);
        s.tick(100);
        assert_eq!(s.displayed(100), 93);
        s.down(5, 100);
        assert_eq!(s.desired(100), 85);
        assert_eq!(s.displayed(100), 93);
        s.resize();
        assert_eq!(s.displayed(100), 85);
    }

    #[test]
    fn older_pages_preserve_the_anchor_and_pay_the_owed_rows() {
        let mut s = Scroll::default();
        s.up(30, 10, 15);
        assert!(s.waiting());
        s.prepend(8);
        assert_eq!(s.desired(18), 0);
        assert_eq!(s.displayed(18), 18);
        assert!(s.waiting());
        s.prepend(20);
        assert_eq!(s.desired(38), 13);
        assert_eq!(s.displayed(38), 38);
        assert!(!s.waiting());
        s.top(true);
        s.prepend(80);
        assert_eq!(s.displayed(118), 0);
        assert!(s.waiting());
        s.no_older();
        assert!(!s.waiting());
    }

    #[test]
    fn only_a_parked_reader_gets_the_latest_chip() {
        let mut s = Scroll::default();
        assert_eq!(s.displayed(100), 100);
        s.up(1, 100, 0);
        s.tick(100);
        assert!(s.show_latest(100));
        s.latest(100);
        assert!(s.animating(100));
        assert!(!s.show_latest(100));
        s.settle();
        assert_eq!(s.displayed(200), 200);
        s.top(false);
        assert!(!s.show_latest(0));
    }
}
