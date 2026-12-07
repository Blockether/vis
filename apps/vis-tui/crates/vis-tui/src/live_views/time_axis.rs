//! Round elapsed-time marks shared by the live timeline and agent team.

const STEPS: [i64; 11] = [10, 15, 30, 60, 120, 300, 600, 900, 1800, 3600, 7200];

pub fn axis_marks(ms: i64) -> Vec<i64> {
    let ms = ms.max(0);
    let step = STEPS
        .into_iter()
        .map(|s| s * 1000)
        .find(|s| ms < s * 5)
        .unwrap_or_else(|| {
            let hour = 3_600_000;
            (1 + (ms - 1) / (4 * hour)) * hour
        });
    (0..=ms / step).map(|i| i * step).collect()
}

/// The label on a round mark, in minutes and seconds.
pub fn label(ms: i64) -> String {
    let seconds = ms.max(0) / 1000;
    format!("{}:{:02}", seconds / 60, seconds % 60)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn rounds_to_fewer_than_five_intervals() {
        assert_eq!(axis_marks(-1), [0]);
        assert_eq!(axis_marks(49_999), [0, 10_000, 20_000, 30_000, 40_000]);
        assert_eq!(axis_marks(50_000), [0, 15_000, 30_000, 45_000]);
        assert_eq!(
            axis_marks(40_000_000),
            [0, 10_800_000, 21_600_000, 32_400_000]
        );
        assert!(axis_marks(i64::MAX).len() <= 5);
    }
}
