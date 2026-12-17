//! Candidate owners of workspace paths: Review journals first, Git signals when present.

use std::{
    collections::{BTreeMap, BTreeSet},
    path::Path,
    time::{Duration, Instant},
};

use serde_json::{Value, json};
use vis_codec::etag::sha256_hex;

use super::{
    Blob, Journal, RELAYED,
    state::{Store, WorkTree},
};

/// Git signals read at most this many files.
const VCS_FILES: usize = 200;
const LIMIT: Duration = Duration::from_secs(5);
const TRAILER: &str = "Vis-Session";

/// The owned changes of one session to one file.
#[derive(Default)]
struct Touch {
    at: Option<i64>,
    last: Option<Blob>,
    digests: BTreeSet<String>,
    relayed: bool,
}

#[derive(Default)]
struct Row {
    paths: BTreeSet<String>,
    at: Option<i64>,
}

/// Rows keyed by session, source and confidence in hundredths.
type Rows = BTreeMap<(Option<String>, &'static str, u8), Row>;

fn touches(journal: &Journal) -> BTreeMap<String, Touch> {
    let mut out = BTreeMap::<String, Touch>::new();
    for step in journal.steps.iter().filter(|step| step.owned) {
        for (path, change) in &step.changes {
            let touch = out.entry(path.clone()).or_default();
            touch.at = step.at.or(touch.at);
            touch.last.clone_from(&change.after);
            touch.relayed = step.label == RELAYED;
            touch
                .digests
                .extend(change.after.as_ref().map(|blob| blob.digest.clone()));
        }
    }
    out
}

fn relative(store: &Store, path: &str) -> Result<String, String> {
    let raw = Path::new(path);
    let path = if raw.is_absolute() {
        raw.strip_prefix(&store.root)
            .map_err(|_| format!("{path} is outside the workspace."))?
    } else {
        raw.strip_prefix(".").unwrap_or(raw)
    };
    let path = path
        .to_str()
        .map(|path| path.trim_end_matches('/'))
        .unwrap_or_default();
    if path.is_empty() || store.allowed(path) {
        Ok(path.to_owned())
    } else {
        Err(format!("Invalid workspace path: {path}"))
    }
}

/// A file matches a requested path when it is that file or lies under that directory.
fn under(file: &str, wanted: &str) -> bool {
    wanted.is_empty()
        || file == wanted
        || file
            .strip_prefix(wanted)
            .is_some_and(|rest| rest.starts_with('/'))
}

fn add(
    rows: &mut Rows,
    session: Option<&str>,
    source: &'static str,
    confidence: u8,
    path: &str,
    at: Option<i64>,
) {
    let row = rows
        .entry((session.map(str::to_owned), source, confidence))
        .or_default();
    row.paths.insert(path.to_owned());
    row.at = row.at.max(at);
}

fn lines(output: &std::process::Output) -> Vec<String> {
    output
        .stdout
        .split(|byte| *byte == 0)
        .filter_map(|path| std::str::from_utf8(path).ok())
        .filter(|path| !path.is_empty())
        .map(str::to_owned)
        .collect()
}

type Touched<'a> = BTreeMap<&'a str, BTreeMap<String, Touch>>;

/// Who changed the paths. Every row is a candidate with its source and confidence.
pub(crate) fn owners(
    home: &Path,
    root: &Path,
    sessions: &[(String, String)],
    paths: Option<&[String]>,
    revision: Option<&str>,
) -> Result<Value, String> {
    let store = Store::open(home, root)?;
    let deadline = Instant::now()
        .checked_add(LIMIT)
        .ok_or("The clock cannot hold the owners deadline.")?;
    let touched = journals(&store, sessions)?;
    let git = store
        .work_tree(deadline)
        .map_err(|error| error.to_string())?;
    if revision.is_some() && git.is_none() {
        return Err("revision needs a Git work tree. Omit it in this workspace.".into());
    }
    let commit = git
        .as_ref()
        .map(|git| resolve(git, revision))
        .transpose()?
        .flatten();
    let wanted = wanted_paths(&store, git.as_ref(), commit.as_deref(), &touched, paths)?;
    let mut rows = Rows::new();
    let mut found = BTreeSet::new();
    from_journals(&store, &touched, &wanted, deadline, &mut rows, &mut found);
    if let (Some(git), Some(commit)) = (&git, &commit) {
        let mut files: BTreeSet<String> = found.clone();
        files.extend(wanted.iter().filter(|path| !path.is_empty()).cloned());
        for file in files.iter().take(VCS_FILES) {
            if from_revision(git, commit, file, &touched, &mut rows)? {
                found.insert(file.clone());
            }
            if from_trailers(git, commit, file, sessions, &mut rows)? {
                found.insert(file.clone());
            }
        }
    }
    for path in &wanted {
        if !path.is_empty() && !found.iter().any(|file| under(file, path)) {
            add(&mut rows, None, "unknown", 0, path, None);
        }
    }
    Ok(answer(rows))
}

/// The journal touches of each session that works in this workspace.
fn journals<'a>(store: &Store, sessions: &'a [(String, String)]) -> Result<Touched<'a>, String> {
    let mut touched = BTreeMap::new();
    for (sid, session_root) in sessions {
        // A journal belongs to one workspace; another root means another journal.
        if Path::new(session_root).canonicalize().ok().as_ref() != Some(&store.root) {
            continue;
        }
        if let Some(journal) = store.load(sid)? {
            touched.insert(sid.as_str(), touches(&journal));
        }
    }
    Ok(touched)
}

/// The commit hash of `revision`, or of HEAD when none is given and HEAD exists.
fn resolve(git: &WorkTree<'_>, revision: Option<&str>) -> Result<Option<String>, String> {
    let rev = format!("{}^{{commit}}", revision.unwrap_or("HEAD"));
    let output = git
        .run(&["rev-parse", "--verify", "--quiet", "--end-of-options", &rev])
        .map_err(|error| error.to_string())?;
    let hash = String::from_utf8_lossy(&output.stdout).trim().to_owned();
    match (output.status.success() && !hash.is_empty(), revision) {
        (true, _) => Ok(Some(hash)),
        (false, Some(rev)) => Err(format!("Unknown Git revision: {rev}")),
        (false, None) => Ok(None),
    }
}

/// The asked paths, or every path a journal or Git sees as changed.
fn wanted_paths(
    store: &Store,
    git: Option<&WorkTree<'_>>,
    commit: Option<&str>,
    touched: &Touched<'_>,
    paths: Option<&[String]>,
) -> Result<BTreeSet<String>, String> {
    if let Some(paths) = paths {
        return paths.iter().map(|path| relative(store, path)).collect();
    }
    let mut all: BTreeSet<String> = touched
        .values()
        .flat_map(|files| files.keys().cloned())
        .collect();
    let Some(git) = git else {
        return Ok(all);
    };
    let mut changed = vec!["ls-files", "-z", "--others", "--exclude-standard"];
    if commit.is_none() {
        changed.push("--cached");
    }
    let diff = commit.map(|_| vec!["diff", "-z", "--name-only", "--relative", "HEAD"]);
    for args in [Some(changed), diff].into_iter().flatten() {
        let output = git.run(&args).map_err(|error| error.to_string())?;
        all.extend(
            lines(&output)
                .into_iter()
                .filter(|path| store.allowed(path)),
        );
    }
    Ok(all)
}

/// Add a journal row for each wanted file a session touched.
fn from_journals(
    store: &Store,
    touched: &Touched<'_>,
    wanted: &BTreeSet<String>,
    deadline: Instant,
    rows: &mut Rows,
    found: &mut BTreeSet<String>,
) {
    let files = touched.iter().flat_map(|(sid, files)| {
        files
            .iter()
            .filter(|(file, _)| wanted.iter().any(|path| under(file, path)))
            .map(move |(file, touch)| (*sid, file, touch))
    });
    for (sid, file, touch) in files {
        let current = super::fingerprint(&store.root, file, deadline).ok();
        let last = touch
            .last
            .as_ref()
            .map(|blob| format!("{}:{}", blob.mode, blob.digest));
        let confidence = match (current == last, touch.relayed) {
            (true, false) => 90,
            (true, true) => 60,
            (false, false) => 50,
            (false, true) => 30,
        };
        add(rows, Some(sid), "journal", confidence, file, touch.at);
        found.insert(file.clone());
    }
}

/// Add a revision row for each session that wrote the file content at `commit`.
fn from_revision(
    git: &WorkTree<'_>,
    commit: &str,
    file: &str,
    touched: &Touched<'_>,
    rows: &mut Rows,
) -> Result<bool, String> {
    let object = format!("{commit}:./{file}");
    let output = git
        .run(&["cat-file", "blob", &object])
        .map_err(|error| error.to_string())?;
    if !output.status.success() {
        return Ok(false);
    }
    let digest = sha256_hex(&output.stdout);
    let mut hit = false;
    for (sid, files) in touched {
        let Some(touch) = files
            .get(file)
            .filter(|touch| touch.digests.contains(&digest))
        else {
            continue;
        };
        add(rows, Some(sid), "revision", 80, file, touch.at);
        hit = true;
    }
    Ok(hit)
}

/// Add a metadata row for each known session named in the last commit trailer of the file.
fn from_trailers(
    git: &WorkTree<'_>,
    commit: &str,
    file: &str,
    sessions: &[(String, String)],
    rows: &mut Rows,
) -> Result<bool, String> {
    let format = format!("--format=%ct%x00%(trailers:key={TRAILER},valueonly,separator=%x00)");
    let output = git
        .run(&["log", "-1", &format, commit, "--", file])
        .map_err(|error| error.to_string())?;
    let fields = lines(&output);
    let at = fields
        .first()
        .and_then(|time| time.trim().parse::<i64>().ok())
        .and_then(|time| time.checked_mul(1000));
    let mut hit = false;
    for value in fields.iter().skip(1) {
        let id = value.trim();
        let id = id.strip_prefix("vis_session_id#").unwrap_or(id);
        if let Some((sid, _)) = sessions.iter().find(|(sid, _)| sid == id) {
            add(rows, Some(sid), "metadata", 60, file, at);
            hit = true;
        }
    }
    Ok(hit)
}

/// Rows as JSON, highest confidence and latest change first.
fn answer(rows: Rows) -> Value {
    let mut out: Vec<_> = rows.into_iter().collect();
    out.sort_by(|((a_sid, _, a_conf), a), ((b_sid, _, b_conf), b)| {
        b_conf
            .cmp(a_conf)
            .then(b.at.cmp(&a.at))
            .then(a_sid.cmp(b_sid))
    });
    Value::Array(
        out.into_iter()
            .map(|((session_id, source, confidence), row)| {
                json!({
                    "session_id": session_id,
                    "paths": row.paths,
                    "source": source,
                    "confidence": f64::from(confidence) / 100.0,
                    "last_change_at": row.at,
                })
            })
            .collect(),
    )
}
