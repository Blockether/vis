//! Report stale session journals and sandbox snapshots.

use super::{Level, Message, checks::format_bytes};
use std::{
    collections::{BTreeMap, BTreeSet},
    fs,
    path::{Path, PathBuf},
    time::{SystemTime, UNIX_EPOCH},
};
use vis_codec::id::is_uuid;
use vis_gateway_core::store::Store;

const DAY_MS: u64 = 86_400_000;
const DEFAULT_DAYS: u64 = 14;

fn millis(time: std::io::Result<SystemTime>) -> u64 {
    time.ok()
        .and_then(|time| time.duration_since(UNIX_EPOCH).ok())
        .map_or(0, |d| d.as_millis() as u64)
}

fn modified(path: &Path) -> u64 {
    millis(fs::symlink_metadata(path).and_then(|m| m.modified()))
}

#[cfg(unix)]
fn file_key(meta: &fs::Metadata) -> Option<(u64, u64)> {
    use std::os::unix::fs::MetadataExt;
    Some((meta.dev(), meta.ino()))
}

#[cfg(not(unix))]
fn file_key(_: &fs::Metadata) -> Option<(u64, u64)> {
    None
}

#[cfg(unix)]
fn links(meta: &fs::Metadata) -> u64 {
    use std::os::unix::fs::MetadataExt;
    meta.nlink()
}

#[cfg(not(unix))]
fn links(_: &fs::Metadata) -> u64 {
    1
}

/// Size and newest file time of a tree, without links. A hard link counts once in `seen`.
fn tree_stats(root: &Path, seen: &mut BTreeSet<(u64, u64)>) -> (u64, u64) {
    let (mut bytes, mut newest) = (0, 0);
    let mut stack = vec![root.to_owned()];
    while let Some(path) = stack.pop() {
        let Ok(meta) = fs::symlink_metadata(&path) else {
            continue;
        };
        if meta.is_dir() {
            if let Ok(rows) = fs::read_dir(&path) {
                stack.extend(rows.filter_map(Result::ok).map(|row| row.path()));
            }
        } else if meta.is_file() {
            if file_key(&meta).is_none_or(|key| seen.insert(key)) {
                bytes += meta.len();
            }
            newest = newest.max(millis(meta.modified()));
        }
    }
    (bytes, if newest > 0 { newest } else { modified(root) })
}

fn temp_leftover(name: &str) -> bool {
    name.starts_with('.') && name.contains(".tmp-")
}

/// The session ID of a snapshot entry: `<id>.py`, `<id>.spill` or `<id>.turns`.
fn snapshot_owner(path: &Path) -> Option<String> {
    let name = path.file_name()?.to_str()?;
    if temp_leftover(name) {
        return None;
    }
    if path.is_file() {
        return name.strip_suffix(".py").map(str::to_owned);
    }
    if path.is_dir() {
        return name
            .strip_suffix(".spill")
            .or_else(|| name.strip_suffix(".turns"))
            .map(str::to_owned);
    }
    None
}

fn temp_written(path: &Path) -> u64 {
    let name = path
        .file_name()
        .and_then(|n| n.to_str())
        .unwrap_or_default();
    name.split_once(".tmp-")
        .map(|(_, tail)| tail)
        .filter(|tail| tail.as_bytes().get(13) == Some(&b'-'))
        .and_then(|tail| tail.get(..13)?.parse().ok())
        .unwrap_or_else(|| modified(path))
}

fn freed(path: &Path) -> u64 {
    fs::symlink_metadata(path).map_or(0, |m| if links(&m) > 1 { 0 } else { m.len() })
}

fn temps_in(dir: &Path, out: &mut Vec<PathBuf>) {
    for row in fs::read_dir(dir)
        .into_iter()
        .flatten()
        .filter_map(Result::ok)
    {
        let path = row.path();
        let Ok(meta) = fs::symlink_metadata(&path) else {
            continue;
        };
        if meta.is_dir() {
            temps_in(&path, out);
        } else if meta.is_file()
            && path
                .file_name()
                .and_then(|n| n.to_str())
                .is_some_and(temp_leftover)
        {
            out.push(path);
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Kind {
    Journal,
    Sandbox,
    SandboxTemp,
}

/// One stale item that a purge can remove.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct Item {
    pub kind: Kind,
    pub root: PathBuf,
    pub label: String,
    pub paths: Vec<PathBuf>,
    pub age_days: u64,
    pub bytes: u64,
}

/// The stale items under the journal and sandbox folders.
pub(crate) struct Report {
    pub days: u64,
    pub journals_root: PathBuf,
    pub sandbox_root: PathBuf,
    pub journals: Vec<Item>,
    pub sandbox: Vec<Item>,
}

impl Report {
    pub(crate) fn items(&self) -> impl Iterator<Item = &Item> {
        self.journals.iter().chain(&self.sandbox)
    }
}

fn canonical(path: &Path) -> PathBuf {
    path.canonicalize().unwrap_or_else(|_| path.to_owned())
}

fn by_size(items: &mut [Item]) {
    items.sort_by_key(|item| std::cmp::Reverse(item.bytes));
}

fn journals(dir: &Path, cutoff: u64, now: u64) -> Vec<Item> {
    let mut items = Vec::new();
    for row in fs::read_dir(dir)
        .into_iter()
        .flatten()
        .filter_map(Result::ok)
    {
        let path = row.path();
        let written = modified(&path);
        if path.to_string_lossy().ends_with(".ndjson") && written < cutoff {
            items.push(Item {
                kind: Kind::Journal,
                root: canonical(&path),
                label: row.file_name().to_string_lossy().into_owned(),
                paths: vec![canonical(&path)],
                age_days: now.saturating_sub(written) / DAY_MS,
                bytes: fs::metadata(&path).map_or(0, |m| m.len()),
            });
        }
    }
    by_size(&mut items);
    items
}

async fn session_row(store: &crate::store::NativeStore, id: &str) -> bool {
    is_uuid(id) && !matches!(store.session_get(id.into()).await, Ok(None))
}

async fn sandbox(
    dir: &Path,
    store: Option<&crate::store::NativeStore>,
    cutoff: u64,
    now: u64,
) -> Vec<Item> {
    let mut entries: Vec<PathBuf> = fs::read_dir(dir)
        .into_iter()
        .flatten()
        .filter_map(|row| row.ok().map(|row| row.path()))
        .collect();
    entries.sort();
    let mut seen = BTreeSet::new();
    let mut items = Vec::new();
    let mut orphans = BTreeSet::new();
    if let Some(store) = store {
        let mut groups = BTreeMap::<String, Vec<PathBuf>>::new();
        for path in &entries {
            if let Some(owner) = snapshot_owner(path) {
                groups.entry(owner).or_default().push(path.clone());
            }
        }
        for (id, files) in groups {
            if session_row(store, &id).await {
                continue;
            }
            let stats: Vec<_> = files.iter().map(|f| tree_stats(f, &mut seen)).collect();
            let newest = stats.iter().map(|s| s.1).max().unwrap_or(0);
            if newest < cutoff {
                items.push(Item {
                    kind: Kind::Sandbox,
                    root: files.first().map(|f| canonical(f)).unwrap_or_default(),
                    label: id.clone(),
                    paths: files.iter().map(|f| canonical(f)).collect(),
                    age_days: now.saturating_sub(newest) / DAY_MS,
                    bytes: stats.iter().map(|s| s.0).sum(),
                });
                orphans.insert(id);
            }
        }
    }
    let mut temps: Vec<PathBuf> = entries
        .iter()
        .filter(|path| {
            path.is_file()
                && path
                    .file_name()
                    .and_then(|n| n.to_str())
                    .is_some_and(temp_leftover)
        })
        .cloned()
        .collect();
    for path in &entries {
        if path.is_dir() && snapshot_owner(path).is_some_and(|owner| !orphans.contains(&owner)) {
            temps_in(path, &mut temps);
        }
    }
    for path in temps {
        let written = temp_written(&path);
        if written < cutoff {
            items.push(Item {
                kind: Kind::SandboxTemp,
                root: canonical(&path),
                label: path
                    .strip_prefix(dir)
                    .unwrap_or(&path)
                    .to_string_lossy()
                    .into_owned(),
                paths: vec![canonical(&path)],
                age_days: now.saturating_sub(written) / DAY_MS,
                bytes: freed(&path),
            });
        }
    }
    by_size(&mut items);
    items
}

/// Open the session store, or `None` when it cannot open.
pub(crate) async fn open_store(home: &Path, db: &str) -> Option<crate::store::NativeStore> {
    let (store, opened, _worker) =
        crate::store::NativeStore::start(db.into(), home.to_owned()).ok()?;
    matches!(opened.await, Ok(Ok(_))).then_some(store)
}

/// Find the stale state. Without the session rows no snapshot can be proved orphaned.
pub(crate) async fn scan(
    home: &Path,
    store: Option<&crate::store::NativeStore>,
    days: Option<u64>,
) -> Report {
    let days = days.unwrap_or(DEFAULT_DAYS);
    let now = millis(Ok(SystemTime::now()));
    let cutoff = now.saturating_sub(days.saturating_mul(DAY_MS));
    let (journals_root, sandbox_root) = (home.join("gateway/events"), home.join("sandbox"));
    Report {
        days,
        journals: journals(&journals_root, cutoff, now),
        sandbox: sandbox(&sandbox_root, store, cutoff, now).await,
        journals_root: canonical(&journals_root),
        sandbox_root: canonical(&sandbox_root),
    }
}

fn under(parent: &Path, child: &Path) -> bool {
    parent != child && child.starts_with(parent)
}

fn delete_tree(path: &Path) -> u64 {
    let Ok(meta) = fs::symlink_metadata(path) else {
        return 0;
    };
    let mut removed = 0;
    if meta.is_dir() {
        for row in fs::read_dir(path)
            .into_iter()
            .flatten()
            .filter_map(Result::ok)
        {
            removed += delete_tree(&row.path());
        }
        removed += u64::from(fs::remove_dir(path).is_ok());
    } else {
        removed += u64::from(fs::remove_file(path).is_ok());
    }
    removed
}

/// Remove each item that sits inside its own folder. Returns each item with its result.
pub(crate) fn purge(report: &Report) -> Vec<(Item, bool)> {
    report
        .items()
        .map(|item| {
            let done = match item.kind {
                Kind::Journal => {
                    under(&report.journals_root, &item.root) && fs::remove_file(&item.root).is_ok()
                }
                Kind::Sandbox | Kind::SandboxTemp => {
                    !item.paths.is_empty()
                        && item
                            .paths
                            .iter()
                            .all(|path| under(&report.sandbox_root, path))
                        && item.paths.iter().all(|path| delete_tree(path) > 0)
                }
            };
            (item.clone(), done)
        })
        .collect()
}

/// One listing line of a purge.
pub(crate) fn line(item: &Item, purged: bool) -> String {
    let kind = match item.kind {
        Kind::Journal => "journal ",
        Kind::Sandbox => "sandbox ",
        Kind::SandboxTemp => "temp    ",
    };
    format!(
        "  {kind}{:<28}{:>9}  {}d{}\n      {}",
        item.label,
        format_bytes(item.bytes),
        item.age_days,
        if purged { "" } else { "  (kept)" },
        item.root.display()
    )
}

/// The text of `doctor --purge`, with or without `--dry-run`.
pub(crate) fn purge_text(report: &Report, done: &[(Item, bool)], dry_run: bool) -> String {
    if done.is_empty() {
        return format!(
            "Nothing untouched for over {} days — session journals and sandbox snapshots are already tidy.",
            report.days
        );
    }
    let bytes: u64 = if dry_run {
        done.iter().map(|(item, _)| item.bytes).sum()
    } else {
        done.iter()
            .filter(|(_, ok)| *ok)
            .map(|(item, _)| item.bytes)
            .sum()
    };
    let lines: Vec<String> = done.iter().map(|(item, ok)| line(item, *ok)).collect();
    format!(
        "{}{} {}, {} (untouched for over {} days):\n{}{}",
        if dry_run {
            "Would reclaim "
        } else {
            "Reclaimed "
        },
        done.len(),
        if done.len() == 1 { "item" } else { "items" },
        format_bytes(bytes),
        report.days,
        lines.join("\n"),
        if dry_run {
            "\n\nRe-run without --dry-run to reclaim."
        } else {
            ""
        }
    )
}

/// The log rules of `doctor`: the environment, with `--days` for the age.
pub(crate) fn log_policy(days: Option<u64>) -> crate::log_retention::Policy {
    let mut policy = crate::log_retention::Policy::from_env();
    if let Some(days) = days {
        policy.days = days;
    }
    policy
}

/// Run the log rules on `<home>/logs`, or list what they remove with `dry_run`.
pub(crate) fn sweep_logs(home: &Path, days: Option<u64>, dry_run: bool) -> String {
    let policy = log_policy(days);
    let sweep = crate::log_retention::sweep(
        &home.join("logs"),
        policy,
        crate::log_retention::now_ms(),
        dry_run,
    );
    logs_text(&sweep, policy, dry_run)
}

fn limit(value: u64, text: String) -> String {
    if value == 0 { "no limit".into() } else { text }
}

/// One line about a log sweep.
pub(crate) fn logs_text(
    sweep: &crate::log_retention::Sweep,
    policy: crate::log_retention::Policy,
    dry_run: bool,
) -> String {
    let rules = format!(
        "age limit {}, size limit {}",
        limit(policy.days, format!("{} days", policy.days)),
        limit(policy.max_bytes, format_bytes(policy.max_bytes))
    );
    if sweep.removed.is_empty() {
        return format!(
            "Logs: nothing to remove ({rules}, {} kept).",
            format_bytes(sweep.kept_bytes)
        );
    }
    format!(
        "Logs: {} {} {}, {} ({rules}).",
        if dry_run { "would remove" } else { "removed" },
        sweep.removed.len(),
        if sweep.removed.len() == 1 {
            "file"
        } else {
            "files"
        },
        format_bytes(sweep.freed())
    )
}

/// The `housekeeping` line: present only when some state is older than the cutoff.
pub(super) async fn messages(home: &Path, db: &str, days: Option<u64>) -> Vec<Message> {
    let store = if Path::new(db).is_file() {
        open_store(home, db).await
    } else {
        None
    };
    let report = scan(home, store.as_ref(), days).await;
    let n = report.journals.len() + report.sandbox.len();
    let policy = log_policy(days);
    let logs = crate::log_retention::sweep(
        &home.join("logs"),
        policy,
        crate::log_retention::now_ms(),
        true,
    );
    let mut out = Vec::new();
    if !logs.removed.is_empty() {
        out.push(
            Message::new(
                Level::Info,
                "foundation-core",
                Some("logs"),
                logs_text(&logs, policy, true),
            )
            .fix("The gateway removes them in its next log maintenance, or run `vis-agent doctor --purge`."),
        );
    }
    if n == 0 {
        return out;
    }
    let bytes: u64 = report.items().map(|item| item.bytes).sum();
    out.push(
        Message::new(
            Level::Info,
            "foundation-core",
            Some("housekeeping"),
            format!(
                "{n} {} untouched for over {} days: {} session journal(s) and {} sandbox snapshot(s), {} reclaimable.",
                if n == 1 { "item" } else { "items" },
                report.days,
                report.journals.len(),
                report.sandbox.len(),
                format_bytes(bytes)
            ),
        )
        .fix("Review with `vis-agent doctor --purge --dry-run`, then reclaim with `vis-agent doctor --purge` (add `--days N` to change the 14-day cutoff)."),
    );
    out
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_gateway_core::ports::Random;

    #[tokio::test]
    async fn stale_journals_and_temp_files_are_reported_once_with_their_size() {
        let home = std::env::temp_dir().canonicalize().unwrap().join(format!(
            "vis-house-{}",
            crate::server::NativeRandom.uuid().unwrap()
        ));
        fs::create_dir_all(home.join("gateway/events")).unwrap();
        fs::create_dir_all(home.join("sandbox")).unwrap();
        let old = SystemTime::now() - std::time::Duration::from_secs(30 * 86_400);
        let stale = home.join("gateway/events/a.ndjson");
        fs::write(&stale, vec![b'x'; 2048]).unwrap();
        fs::File::options()
            .write(true)
            .open(&stale)
            .unwrap()
            .set_modified(old)
            .unwrap();
        fs::write(home.join("gateway/events/fresh.ndjson"), "x").unwrap();
        fs::write(
            home.join("sandbox/.s.py.tmp-1000000000000-abc"),
            vec![b'y'; 1024],
        )
        .unwrap();
        let rows = messages(&home, "/no/such/db", None).await;
        let quiet = messages(&home, "/no/such/db", Some(100_000)).await;
        let _ = fs::remove_dir_all(&home);
        assert_eq!(rows.len(), 1);
        assert_eq!(
            rows[0].message,
            "2 items untouched for over 14 days: 1 session journal(s) and 1 sandbox snapshot(s), 3.0 KB reclaimable."
        );
        assert_eq!(rows[0].check, Some("housekeeping"));
        assert!(quiet.is_empty());
    }

    #[tokio::test]
    async fn purge_removes_only_stale_state_and_lists_it() {
        let home = std::env::temp_dir().canonicalize().unwrap().join(format!(
            "vis-purge-{}",
            crate::server::NativeRandom.uuid().unwrap()
        ));
        fs::create_dir_all(home.join("gateway/events")).unwrap();
        fs::create_dir_all(home.join("sandbox")).unwrap();
        let old = SystemTime::now() - std::time::Duration::from_secs(20 * 86_400);
        let age = |path: &Path| {
            fs::File::options()
                .write(true)
                .open(path)
                .unwrap()
                .set_modified(old)
                .unwrap();
        };
        let journal = home.join("gateway/events/old.ndjson");
        fs::write(&journal, vec![b'x'; 100]).unwrap();
        age(&journal);
        let fresh = home.join("gateway/events/new.ndjson");
        fs::write(&fresh, "x").unwrap();
        let orphan = home.join("sandbox/00000000-0000-4000-8000-000000000001.py");
        fs::write(&orphan, vec![b'y'; 50]).unwrap();
        age(&orphan);
        let db = home.join("vis.mdb");
        let db = db.to_str().unwrap();
        let store = open_store(&home, db).await.unwrap();
        let report = scan(&home, Some(&store), None).await;
        let dry: Vec<_> = report.items().map(|item| (item.clone(), false)).collect();
        let listing = purge_text(&report, &dry, true);
        assert!(
            listing.starts_with(
                "Would reclaim 2 items, 150 B (untouched for over 14 days):\n  journal old.ndjson"
            ),
            "{listing}"
        );
        assert!(
            listing.contains(
                "  sandbox 00000000-0000-4000-8000-000000000001     50 B  20d  (kept)\n      "
            ),
            "{listing}"
        );
        assert!(listing.ends_with("\n\nRe-run without --dry-run to reclaim."));
        assert!(journal.exists() && orphan.exists());
        let done = purge(&report);
        let text = purge_text(&report, &done, false);
        let gone = (!journal.exists(), !orphan.exists(), fresh.exists());
        let again = scan(&home, Some(&store), None).await;
        let tidy = purge_text(&again, &[], false);
        let _ = fs::remove_dir_all(&home);
        assert_eq!(gone, (true, true, true));
        assert!(
            text.starts_with("Reclaimed 2 items, 150 B (untouched for over 14 days):"),
            "{text}"
        );
        assert!(!text.contains("(kept)"));
        assert_eq!(
            tidy,
            "Nothing untouched for over 14 days — session journals and sandbox snapshots are already tidy."
        );
    }

    #[tokio::test]
    async fn doctor_reports_and_purges_old_logs() {
        let home = std::env::temp_dir().canonicalize().unwrap().join(format!(
            "vis-house-logs-{}",
            crate::server::NativeRandom.uuid().unwrap()
        ));
        let old = home.join("logs/2025-01-01/shell/s1/1.log");
        fs::create_dir_all(old.parent().unwrap()).unwrap();
        fs::write(&old, vec![b'x'; 10]).unwrap();
        fs::File::options()
            .write(true)
            .open(&old)
            .unwrap()
            .set_modified(SystemTime::now() - std::time::Duration::from_secs(30 * 86_400))
            .unwrap();
        let rows = messages(&home, "/no/such/db", None).await;
        let dry = sweep_logs(&home, None, true);
        let kept = old.exists();
        let done = sweep_logs(&home, None, false);
        let gone = !old.exists() && !home.join("logs/2025-01-01").exists();
        let tidy = sweep_logs(&home, Some(100), false);
        let _ = fs::remove_dir_all(&home);
        assert_eq!(rows.len(), 1);
        assert_eq!(rows[0].check, Some("logs"));
        assert!(
            dry.starts_with("Logs: would remove 1 file, 10 B (age limit 14 days, size limit "),
            "{dry}"
        );
        assert!(kept && gone);
        assert!(done.starts_with("Logs: removed 1 file, 10 B"), "{done}");
        assert!(
            tidy.starts_with("Logs: nothing to remove (age limit 100 days"),
            "{tidy}"
        );
    }
}
