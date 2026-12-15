use super::*;

const INVALID_INDEX: Error = Error::Invalid("Inconsistent fold index.");

#[derive(Default)]
pub(super) struct Replay {
    slots: Vec<Option<Value>>,
    counts: Vec<usize>,
    live: usize,
}

impl Replay {
    pub(super) fn apply(&mut self, removed: &[usize], added: Vec<Value>) -> Result<()> {
        validate(removed, self.live)?;
        let live = self
            .live
            .checked_sub(removed.len())
            .and_then(|n| n.checked_add(added.len()))
            .ok_or(Error::Invalid("Fold count overflow."))?;
        if !removed.is_empty() {
            self.index_pending()?;
            // Higher ranks can disappear without shifting lower ones.
            for &rank in removed.iter().rev() {
                self.remove(rank)?;
            }
        }
        self.live = live;
        self.slots.extend(added.into_iter().map(Some));
        Ok(())
    }

    // Extend the Fenwick tree only on demand. Each new slot is still live.
    fn index_pending(&mut self) -> Result<()> {
        for i in self.counts.len()..self.slots.len() {
            let start = i & i.checked_add(1).ok_or(INVALID_INDEX)?;
            let mut end = i;
            let mut count = 1_usize;
            while end > start {
                let prev = end.checked_sub(1).ok_or(INVALID_INDEX)?;
                let block = self.counts.get(prev).ok_or(INVALID_INDEX)?;
                count = count.checked_add(*block).ok_or(INVALID_INDEX)?;
                end &= prev;
            }
            self.counts.push(count);
        }
        Ok(())
    }

    fn remove(&mut self, mut rank: usize) -> Result<()> {
        let mut slot = 0_usize;
        let top = self.counts.len().checked_ilog2().ok_or(INVALID_INDEX)?;
        for bit in (0..=top).rev() {
            let end = slot | (1_usize << bit);
            let index = end.checked_sub(1).ok_or(INVALID_INDEX)?;
            let Some(count) = self.counts.get_mut(index) else {
                continue;
            };
            // Skip whole blocks or decrement the block containing the target.
            if let Some(rest) = rank.checked_sub(*count) {
                rank = rest;
                slot = end;
            } else {
                *count = count.checked_sub(1).ok_or(INVALID_INDEX)?;
            }
        }
        self.slots
            .get_mut(slot)
            .and_then(Option::take)
            .ok_or(INVALID_INDEX)?;
        Ok(())
    }

    pub(super) fn finish(self) -> Vec<Value> {
        self.slots.into_iter().flatten().collect()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn missing_slot_returns_an_error() {
        let mut replay = Replay {
            live: 1,
            ..Replay::default()
        };
        assert!(replay.apply(&[0], vec![]).is_err());
    }

    #[test]
    fn removals_cross_empty_blocks_after_refill() -> Result<()> {
        let mut replay = Replay::default();
        replay.apply(&[], (0..4).map(Value::from).collect())?;
        replay.apply(&[0, 1, 2, 3], (4..9).map(Value::from).collect())?;
        replay.apply(&[0, 3, 4], vec![])?;
        assert_eq!(replay.finish(), vec![Value::from(5), Value::from(6)]);
        Ok(())
    }

    #[test]
    fn invalid_ranks_leave_replay_unchanged() -> Result<()> {
        let mut replay = Replay::default();
        replay.apply(&[], vec![Value::Null, 1.into(), 2.into()])?;
        replay.apply(&[1], vec![])?;
        for removed in [[0, 2], [1, 0], [0, 0]] {
            assert!(replay.apply(&removed, vec![3.into()]).is_err());
        }
        assert_eq!(replay.finish(), vec![Value::Null, 2.into()]);
        Ok(())
    }

    #[test]
    fn random_batches_match_vec_removals() -> Result<()> {
        let mut seed = 17_u32;
        let mut draw = |bound: usize| {
            seed = seed.wrapping_mul(1_664_525).wrapping_add(1_013_904_223);
            usize::try_from(seed >> 8)
                .ok()
                .and_then(|n| n.checked_rem(bound))
                .unwrap_or_default()
        };
        let mut replay = Replay::default();
        let mut expected = Vec::new();
        for base in (0..12_288_usize).step_by(6) {
            let mut removed = Vec::new();
            if !expected.is_empty() {
                removed.extend((0..draw(5)).map(|_| draw(expected.len())));
                removed.sort_unstable();
                removed.dedup();
            }
            for &rank in removed.iter().rev() {
                expected.remove(rank);
            }
            let added: Vec<_> = (base..).take(draw(6)).map(Value::from).collect();
            expected.extend_from_slice(&added);
            replay.apply(&removed, added)?;
        }
        assert_eq!(replay.finish(), expected);
        Ok(())
    }
}
