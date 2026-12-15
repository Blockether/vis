//! Keep the learned token factors in `token-calibration.json` across restarts.
use crate::native::credentials::write_at;
use std::{fs::File, io::Read, path::Path};
use vis_engine::request_health::Calibration;

const FILE: &str = "token-calibration.json";
const MAX_BYTES: u64 = 64 * 1024;

/// The saved factors, or none when the file is missing, too large or invalid.
pub(crate) fn load(home: &Path) -> Calibration {
    let mut bytes = Vec::new();
    let read = File::open(home.join(FILE))
        .and_then(|file| file.take(MAX_BYTES + 1).read_to_end(&mut bytes));
    match read {
        Ok(n) if u64::try_from(n).is_ok_and(|n| n <= MAX_BYTES) => serde_json::from_slice(&bytes)
            .map(|value| Calibration::from_json(&value))
            .unwrap_or_default(),
        _ => Calibration::default(),
    }
}

/// Replace the file atomically. A failed write keeps the previous file.
pub(crate) fn save(home: &Path, calibration: &Calibration) {
    let bytes = calibration.to_json().to_string();
    if u64::try_from(bytes.len()).is_ok_and(|n| n <= MAX_BYTES) {
        // A failed save only loses learning since the last save.
        write_at(&home.join(FILE), bytes.as_bytes()).ok();
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_llm_providers::canonical::CanonicalRequest;

    #[test]
    fn learned_factors_survive_a_restart() {
        let home = std::env::temp_dir().join(format!("vis-calibration-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&home);
        assert_eq!(load(&home).tokens("a/b", 1000), 1600);
        let mut calibration = Calibration::default();
        calibration.observe("a/b", &CanonicalRequest::default(), 1000, 1000);
        save(&home, &calibration);
        assert_eq!(load(&home).tokens("a/b", 1000), 1000);
        std::fs::write(home.join(FILE), "not json").unwrap();
        assert_eq!(load(&home).tokens("a/b", 1000), 1600);
        let _ = std::fs::remove_dir_all(&home);
    }
}
