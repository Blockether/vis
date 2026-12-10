use std::sync::{
    atomic::{AtomicBool, Ordering},
    mpsc::{self, Receiver},
};

use serde_json::Value;

use super::{Bubble, Layout, Measure};

// A reflow or tab close can drop its receiver without waiting. There is only
// one heavy layout in flight across all tabs, with no queue of stale work.
static BUSY: AtomicBool = AtomicBool::new(false);

struct Slot;

impl Drop for Slot {
    fn drop(&mut self) {
        BUSY.store(false, Ordering::Release);
    }
}

pub(super) struct Job {
    pub index: usize,
    pub result: Receiver<Measure>,
}

impl Job {
    pub fn start(index: usize, bubble: &Bubble, layout: Layout<'_>) -> Option<Self> {
        BUSY.compare_exchange(false, true, Ordering::Acquire, Ordering::Relaxed)
            .ok()?;
        let slot = Slot;
        let (send, result) = mpsc::sync_channel(1);
        let bubble = bubble.clone();
        let (cols, folds, answer_band, native) = (
            layout.cols,
            layout.folds.clone(),
            layout.answer_band,
            layout.native,
        );
        std::thread::Builder::new()
            .name("transcript-layout".into())
            .spawn(move || {
                let _slot = slot;
                let layout = Layout {
                    cols,
                    folds: &folds,
                    answer_band,
                    native,
                };
                let size = Measure::new(&layout.rows(&bubble));
                let _ = send.send(size);
            })
            .ok()?;
        Some(Self { index, result })
    }
}

// Charge both input bytes and node count. Stop early; a massive trace must
// not spend its warmup budget merely deciding which thread should measure it.
pub(super) fn heavy(bubble: &Bubble) -> bool {
    fn charge(value: &Value, left: &mut usize) -> bool {
        *left = left.saturating_sub(24);
        if *left == 0 {
            return true;
        }
        match value {
            Value::String(text) => {
                *left = left.saturating_sub(text.len());
                *left == 0
            }
            Value::Array(items) => items.iter().any(|item| charge(item, left)),
            Value::Object(items) => items.values().any(|item| charge(item, left)),
            _ => false,
        }
    }

    let mut left = (16_usize * 1024).saturating_sub(bubble.text.len());
    left == 0
        || charge(&bubble.error, &mut left)
        || bubble.iterations.iter().any(|item| charge(item, &mut left))
}
