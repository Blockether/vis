//! Log maintenance: delete old log files by age and by the total size of the log tree.
//!
//! Diagnostic and execution logs live in separate trees. The gateway runs a
//! sweep after its store opens and then every six hours. `vis-agent doctor --purge` runs
//! the same sweep, and deletes the event files that older gateways left.

use std::{
    fs,
    path::{Path, PathBuf},
    time::{SystemTime, UNIX_EPOCH},
};

const DAY_MS: u64 = 86_400_000;
const MB: u64 = 1024 * 1024;
/// Keep files that changed in the last ten minutes. A process can still write them.
const ACTIVE_MS: u64 = 600_000;
pub(crate) const DEFAULT_DAYS: u64 = 14;
/// Full tool output is large and rarely read again. The transcript keeps its shortened text.
pub(crate) const OUTPUT_DAYS: u64 = 3;
pub(crate) const OUTPUT_DIR: &str = "tool-output";
/// The session events of older gateways. Nothing writes or reads them now. They can be the
/// last trace of a deleted session, so only `doctor --purge` deletes them.
const OLD_EVENTS: [&str; 3] = ["gateway/events", "gateway/live", "gateway/waiting"];

fn output_policy() -> Policy {
    Policy {
        days: number(std::env::var("VIS_OUTPUT_RETENTION_DAYS").ok(), OUTPUT_DAYS),
        max_bytes: 0,
    }
}

pub(crate) fn sweep_output(root: &Path, now: u64) {
    if fs::symlink_metadata(root).is_ok_and(|info| info.is_dir()) {
        sweep(root, output_policy(), now, false);
    }
}

pub(crate) fn output_expired(modified: SystemTime, now: u64) -> bool {
    let policy = output_policy();
    policy.days > 0 && millis(modified) < now.saturating_sub(policy.days.saturating_mul(DAY_MS))
}
pub(crate) const DEFAULT_MAX_MB: u64 = 1024;
/// The time between two sweeps of a running gateway.
pub(crate) const PERIOD_MS: u64 = 6 * 3_600_000;

/// The retention rules. Zero turns a rule off.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct Policy {
    pub days: u64,
    pub max_bytes: u64,
}

impl Default for Policy {
    fn default() -> Self {
        Self {
            days: DEFAULT_DAYS,
            max_bytes: DEFAULT_MAX_MB.saturating_mul(MB),
        }
    }
}

fn number(value: Option<String>, default: u64) -> u64 {
    value
        .and_then(|text| text.trim().parse::<u64>().ok())
        .unwrap_or(default)
}

impl Policy {
    /// `VIS_LOG_RETENTION_DAYS` and `VIS_LOG_MAX_MB`, or the defaults.
    pub(crate) fn from_env() -> Self {
        Self::read(|name| std::env::var(name).ok())
    }

    fn read(var: impl Fn(&str) -> Option<String>) -> Self {
        Self {
            days: number(var("VIS_LOG_RETENTION_DAYS"), DEFAULT_DAYS),
            max_bytes: number(var("VIS_LOG_MAX_MB"), DEFAULT_MAX_MB).saturating_mul(MB),
        }
    }
}

/// One log file that a sweep removed, or would remove in a dry run.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct Removed {
    pub path: PathBuf,
    pub bytes: u64,
    pub why: Why,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Why {
    Age,
    Size,
}

/// The result of one sweep.
#[derive(Debug, Default, PartialEq, Eq)]
pub(crate) struct Sweep {
    pub removed: Vec<Removed>,
    /// The bytes of the log tree after the sweep.
    pub kept_bytes: u64,
}

impl Sweep {
    pub(crate) fn freed(&self) -> u64 {
        self.removed
            .iter()
            .fold(0, |sum, row| sum.saturating_add(row.bytes))
    }
}

struct File {
    path: PathBuf,
    bytes: u64,
    modified: u64,
}

fn millis(time: SystemTime) -> u64 {
    time.duration_since(UNIX_EPOCH)
        .map_or(0, |d| u64::try_from(d.as_millis()).unwrap_or(u64::MAX))
}

pub(crate) fn now_ms() -> u64 {
    millis(SystemTime::now())
}

/// The regular files of the tree. A link is not followed and not removed.
fn files(root: &Path) -> Vec<File> {
    let mut out = Vec::new();
    let mut stack = vec![root.to_owned()];
    while let Some(dir) = stack.pop() {
        for row in fs::read_dir(&dir).into_iter().flatten().flatten() {
            let Ok(meta) = fs::symlink_metadata(row.path()) else {
                continue;
            };
            if meta.is_dir() {
                stack.push(row.path());
            } else if meta.is_file() {
                out.push(File {
                    path: row.path(),
                    bytes: meta.len(),
                    modified: meta.modified().map_or(0, millis),
                });
            }
        }
    }
    out
}

/// Remove the empty folders under the root, deepest first. The root stays.
fn prune(root: &Path) {
    let mut dirs = Vec::new();
    let mut stack = vec![root.to_owned()];
    while let Some(dir) = stack.pop() {
        for row in fs::read_dir(&dir).into_iter().flatten().flatten() {
            if fs::symlink_metadata(row.path()).is_ok_and(|m| m.is_dir()) {
                stack.push(row.path());
                dirs.push(row.path());
            }
        }
    }
    dirs.sort_by_key(|dir| std::cmp::Reverse(dir.components().count()));
    for dir in dirs {
        // Only an empty folder goes.
        let _ = fs::remove_dir(dir);
    }
}

/// Delete the log files older than the age limit, then the oldest files until the tree is
/// under the size limit. A file that changed in the last ten minutes stays, and so does the log
/// of a process that still runs.
pub(crate) fn sweep(root: &Path, policy: Policy, now: u64, dry_run: bool) -> Sweep {
    let mut all = files(root);
    all.sort_by(|a, b| {
        a.modified
            .cmp(&b.modified)
            .then_with(|| a.path.cmp(&b.path))
    });
    let mut total = all.iter().fold(0_u64, |sum, f| sum.saturating_add(f.bytes));
    let cutoff = now.saturating_sub(policy.days.saturating_mul(DAY_MS));
    let active = now.saturating_sub(ACTIVE_MS);
    let mut removed = Vec::new();
    for file in all {
        if file.modified >= active {
            continue;
        }
        let why = if policy.days > 0 && file.modified < cutoff {
            Why::Age
        } else if policy.max_bytes > 0 && total > policy.max_bytes {
            Why::Size
        } else {
            continue;
        };
        if vis_tools::native::is_log_in_use(&file.path) {
            continue;
        }
        if dry_run || fs::remove_file(&file.path).is_ok() {
            total = total.saturating_sub(file.bytes);
            removed.push(Removed {
                path: file.path,
                bytes: file.bytes,
                why,
            });
        }
    }
    if !dry_run {
        prune(root);
    }
    Sweep {
        removed,
        kept_bytes: total,
    }
}

/// Delete the event files of older gateways that did not change for `days`. Zero takes all.
/// For `doctor` only.
pub(crate) fn sweep_old_events(home: &Path, days: u64, now: u64, dry_run: bool) -> Sweep {
    let cutoff = now.saturating_sub(days.saturating_mul(DAY_MS));
    let mut out = Sweep::default();
    for root in OLD_EVENTS.map(|dir| home.join(dir)) {
        for file in files(&root) {
            let is_old = file.modified <= cutoff;
            if is_old && (dry_run || fs::remove_file(&file.path).is_ok()) {
                out.removed.push(Removed {
                    path: file.path,
                    bytes: file.bytes,
                    why: Why::Age,
                });
            } else {
                out.kept_bytes = out.kept_bytes.saturating_add(file.bytes);
            }
        }
        if !dry_run {
            prune(&root);
            // Only an empty folder goes.
            let _ = fs::remove_dir(root);
        }
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::time::Duration;

    fn write(path: &Path, bytes: usize, age_ms: u64, now: u64) {
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, vec![b'x'; bytes]).unwrap();
        let time = UNIX_EPOCH + Duration::from_millis(now - age_ms);
        fs::File::options()
            .write(true)
            .open(path)
            .unwrap()
            .set_modified(time)
            .unwrap();
    }

    fn temp() -> PathBuf {
        use vis_gateway_core::ports::Random;
        let root = std::env::temp_dir().join(format!(
            "vis-log-retention-{}",
            crate::server::NativeRandom.uuid().unwrap()
        ));
        fs::create_dir_all(&root).unwrap();
        root
    }

    #[test]
    fn policy_reads_the_variables_and_zero_turns_a_rule_off() {
        assert_eq!(Policy::read(|_| None), Policy::default());
        assert_eq!(Policy::default().max_bytes, 1024 * MB);
        let policy = Policy::read(|name| match name {
            "VIS_LOG_RETENTION_DAYS" => Some("0".into()),
            "VIS_LOG_MAX_MB" => Some(" 5 ".into()),
            _ => None,
        });
        assert_eq!(
            policy,
            Policy {
                days: 0,
                max_bytes: 5 * MB
            }
        );
        assert_eq!(Policy::read(|_| Some("many".into())), Policy::default());
    }

    #[test]
    fn sweep_removes_old_files_then_the_oldest_until_the_tree_fits() {
        let root = temp();
        let now = now_ms();
        let day = DAY_MS;
        let old = root.join("2026-11-01/shell/s1/1.log");
        let middle = root.join("2026-12-01/routing/s1.jsonl");
        let newer = root.join("2026-12-05/gateway-1.log");
        let active = root.join("2026-12-07/gateway-2.log");
        let top = root.join("tui/tui-1.log");
        write(&old, 100, 30 * day, now);
        write(&middle, 300, 6 * day, now);
        write(&newer, 300, 2 * day, now);
        write(&top, 50, day, now);
        write(&active, 600, 1000, now);
        let policy = Policy {
            days: 14,
            max_bytes: 1000,
        };
        let dry = sweep(&root, policy, now, true);
        assert!(old.exists() && middle.exists());
        let done = sweep(&root, policy, now, false);
        let again = sweep(&root, policy, now, false);
        let names: Vec<_> = done
            .removed
            .iter()
            .map(|r| (r.path.strip_prefix(&root).unwrap().to_owned(), r.why))
            .collect();
        let left = (old.exists(), middle.exists(), newer.exists(), top.exists());
        let emptied = root.join("2026-11-01").exists();
        let _ = fs::remove_dir_all(&root);
        assert_eq!(dry, done);
        assert_eq!(
            names,
            [
                (PathBuf::from("2026-11-01/shell/s1/1.log"), Why::Age),
                (PathBuf::from("2026-12-01/routing/s1.jsonl"), Why::Size),
            ]
        );
        assert_eq!(done.freed(), 400);
        assert_eq!(done.kept_bytes, 950);
        assert_eq!(left, (false, false, true, true));
        assert!(!emptied, "a dated folder without files goes");
        assert!(again.removed.is_empty());
    }

    // A server can run for days without a word. Its next line must still find the log.
    #[test]
    #[cfg(unix)]
    fn the_log_of_a_running_process_stays_at_any_age() {
        let root = temp();
        let now = now_ms() + 30 * DAY_MS;
        let (quiet, writer) =
            vis_tools::native::open_process_log(&root, &["day"], "quiet.log").unwrap();
        let ended = root.join("day/ended.log");
        write(&ended, 10, 0, now_ms());
        let copy = writer.try_clone().unwrap();
        drop(writer);
        sweep_output(&root, now);
        let while_running = (quiet.exists(), ended.exists());
        drop(copy);
        sweep_output(&root, now);
        let after = quiet.exists();
        let _ = fs::remove_dir_all(&root);
        assert_eq!((while_running, after), ((true, false), false));
    }

    #[test]
    fn full_output_goes_after_three_days() {
        let now = now_ms();
        let modified = |days: u64| UNIX_EPOCH + Duration::from_millis(now - days * DAY_MS - 1);
        assert_eq!(
            [2, 3].map(|days| output_expired(modified(days), now)),
            [false, true]
        );
    }

    #[test]
    fn the_event_files_of_older_gateways_go_by_age() {
        let home = temp();
        let now = now_ms();
        let events = home.join("gateway/events");
        write(&events.join("a.ndjson"), 5000, 15 * DAY_MS, now);
        write(&events.join("a.seq"), 5, 15 * DAY_MS, now);
        write(&home.join("gateway/live/a.json"), 5, 2 * DAY_MS, now);
        write(&home.join("gateway/registry/a.json"), 5, 15 * DAY_MS, now);
        let dry = sweep_old_events(&home, 14, now, true);
        assert!(events.exists());
        let done = sweep_old_events(&home, 14, now, false);
        let there =
            || ["events", "live", "registry"].map(|dir| home.join("gateway").join(dir).exists());
        let left = there();
        let all = sweep_old_events(&home, 0, now, false);
        let after_all = there();
        let _ = fs::remove_dir_all(&home);
        assert_eq!(dry, done);
        assert_eq!((done.freed(), done.kept_bytes), (5005, 5));
        assert_eq!(left, [false, true, true]);
        assert_eq!((all.freed(), after_all), (5, [false, false, true]));
    }

    #[test]
    fn an_active_file_stays_over_the_size_limit_and_zero_keeps_everything() {
        let root = temp();
        let now = now_ms();
        let active = root.join("2026-12-07/vis-1.log");
        let old = root.join("2025-01-01/vis-0.log");
        write(&active, 5000, 1000, now);
        write(&old, 10, 400 * DAY_MS, now);
        let off = sweep(
            &root,
            Policy {
                days: 0,
                max_bytes: 0,
            },
            now,
            false,
        );
        let tight = sweep(
            &root,
            Policy {
                days: 0,
                max_bytes: 100,
            },
            now,
            false,
        );
        let kept = (active.exists(), old.exists());
        let _ = fs::remove_dir_all(&root);
        assert!(off.removed.is_empty());
        assert_eq!(tight.removed.len(), 1);
        assert_eq!(tight.kept_bytes, 5000);
        assert_eq!(kept, (true, false));
    }
}
