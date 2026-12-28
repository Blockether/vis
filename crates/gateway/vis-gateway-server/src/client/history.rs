use super::table::{self, Column};
use super::*;
use crate::store::backend::Backend;
use std::{
    fmt::Write as _,
    io::{Read, Write as _},
};
use vis_store as db;

const SNAPSHOT_LIMIT: usize = 1024 * 1024 * 1024;
const LONG: Duration = Duration::from_secs(600);

/// The `sessions` and `projects` commands.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum Command {
    Import,
    ListSessions,
    Search,
    Session(SessionCommand),
    ListProjects,
    DeleteProject,
}

/// A `sessions` command on one session.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum SessionCommand {
    Show,
    Delete,
    Fork,
    Export,
}

impl Command {
    fn parse(path: &[&str]) -> Option<Self> {
        Some(match path {
            ["sessions", "import"] => Self::Import,
            ["sessions", "list"] => Self::ListSessions,
            ["sessions", "search"] => Self::Search,
            ["sessions", "show"] => Self::Session(SessionCommand::Show),
            ["sessions", "delete"] => Self::Session(SessionCommand::Delete),
            ["sessions", "fork"] => Self::Session(SessionCommand::Fork),
            ["sessions", "export"] => Self::Session(SessionCommand::Export),
            ["projects", "list"] => Self::ListProjects,
            ["projects", "delete"] => Self::DeleteProject,
            _ => return None,
        })
    }
}

pub(super) fn execute(globals: &Globals, path: &[&str], args: &Arguments) -> io::Result<Output> {
    let Some(command) = Command::parse(path) else {
        return Ok(Output::unimplemented());
    };
    if command == Command::Import {
        return import(globals, args);
    }
    let opt = Options::new(globals, args)?;
    let backend = if Path::new(&opt.db).exists() {
        Backend::parse(opt.db)
    } else {
        Backend::SqliteMemory
    };
    let store = backend.open().map_err(io::Error::other)?;

    match command {
        Command::Import => import(globals, args),
        Command::ListSessions => list(&*store, args.value("channel")),
        Command::Search => search(&*store, args),
        Command::Session(command) => session(globals, args, &*store, command),
        Command::ListProjects => projects(&*store),
        Command::DeleteProject => delete_project(globals, args, &*store),
    }
}

/// Session IDs and titles for shell completion, most recent first. It opens
/// the store only when the store file exists.
pub(super) fn session_ids() -> io::Result<Vec<(String, String)>> {
    let opt = Options::new(&Globals::default(), &Arguments::default())?;
    if !Path::new(&opt.db).exists() {
        return Ok(Vec::new());
    }
    let store = Backend::parse(opt.db).open().map_err(io::Error::other)?;
    let mut sessions = store.session_list(None).map_err(io::Error::other)?;
    sessions.sort_by_key(|s| std::cmp::Reverse(s.created_at));
    Ok(sessions
        .into_iter()
        .map(|s| (s.id, s.title.unwrap_or_default()))
        .collect())
}

fn stdout_error(line: String, code: u8) -> Output {
    Output {
        code,
        ..Output::stdout(line)
    }
}

fn resolve(store: &dyn db::Store, input: &str) -> db::Result<Option<db::SessionRecord>> {
    if let Some(id) = store.session_resolve_id(input)?
        && let Some(s) = store.session_get(&id)?
    {
        return Ok(Some(s));
    }
    if input.is_empty() {
        return Ok(None);
    }
    let needle = input.to_ascii_lowercase();
    let mut ids = store
        .session_list(None)?
        .into_iter()
        .filter(|s| s.id.starts_with(&needle));
    if let (Some(row), None) = (ids.next(), ids.next()) {
        store.session_get(&row.id)
    } else {
        Ok(None)
    }
}

fn session(
    globals: &Globals,
    args: &Arguments,
    store: &dyn db::Store,
    command: SessionCommand,
) -> io::Result<Output> {
    let input = args.value("session-id").unwrap_or_default().trim();
    let Some(s) = resolve(store, input).map_err(io::Error::other)? else {
        let cmd = if command == SessionCommand::Fork {
            "sessions"
        } else {
            "sessions list"
        };
        return Ok(stdout_error(
            format!(
                "Session not found: {input}\n\nList existing sessions with:\n  vis-agent {cmd}\n"
            ),
            1,
        ));
    };
    let id = &s.id;
    match command {
        SessionCommand::Show => show(store, &s)
            .map(Output::stdout)
            .map_err(io::Error::other),
        SessionCommand::Delete => {
            let path = format!("/v1/sessions/{id}");
            attached(globals, args)?.request::<IgnoredAny>(Method::DELETE, &path, None)?;
            Ok(Output::stdout(format!("Deleted session {id}\n")))
        }
        SessionCommand::Fork => {
            let root = env::current_dir()?
                .canonicalize()?
                .to_string_lossy()
                .into_owned();
            let title = args.value("title");
            let state = store
                .session_fork(
                    id,
                    &db::ForkSession {
                        root,
                        title: title.filter(|s| !s.trim().is_empty()).map(str::to_owned),
                        ..Default::default()
                    },
                )
                .map_err(io::Error::other)?;
            let Some(state) = state else {
                return Ok(stdout_error(
                    format!("Failed to fork session {id}; no existing state to fork from.\n"),
                    1,
                ));
            };
            let title = title
                .map(|s| format!("  Title:        {s}\n"))
                .unwrap_or_default();
            Ok(Output::stdout(format!(
                "\n  Forked session {id}\n{title}  New state-id: {state}\n\n  Show: vis-agent sessions show {id}\n\n"
            )))
        }
        SessionCommand::Export => export(globals, args, id),
    }
}

fn date(value: Option<i64>) -> String {
    value.map_or_else(|| "-".into(), table::date)
}

fn list(store: &dyn db::Store, channel: Option<&str>) -> io::Result<Output> {
    let mut output = String::new();
    let filter = match channel {
        Some(ch @ ("tui" | "cli")) => Some(ch),
        Some(ch) if ch != "all" => {
            let _ = writeln!(
                output,
                "Unknown channel: {ch}. Expected one of: all, cli, tui. Showing all sessions.\n"
            );
            None
        }
        _ => None,
    };
    let mut sessions = store.session_list(filter).map_err(io::Error::other)?;
    let stats = store
        .all_session_turn_stats(true)
        .map_err(io::Error::other)?;
    sessions.sort_by_key(|s| {
        (
            std::cmp::Reverse(stats.get(&s.id).and_then(|r| r.latest_turn_at)),
            std::cmp::Reverse(s.created_at),
            s.id.clone(),
        )
    });
    if sessions.is_empty() {
        let _ = writeln!(
            output,
            "No {}sessions found.",
            filter.map(|ch| format!("{ch} ")).unwrap_or_default()
        );
        return Ok(Output::stdout(output));
    }
    let _ = writeln!(
        output,
        "\n  {} Sessions\n",
        filter
            .map(str::to_ascii_uppercase)
            .unwrap_or_else(|| "All".into())
    );
    let rows = sessions
        .into_iter()
        .map(|s| {
            let t = stats.get(&s.id);
            vec![
                s.id,
                s.title.unwrap_or_else(|| "-".into()),
                s.channel,
                t.map_or(0, |t| t.turn_count).to_string(),
                s.fork_count.to_string(),
                date(t.and_then(|t| t.latest_turn_at)),
                date(Some(s.created_at)),
            ]
        })
        .collect::<Vec<_>>();
    table::render(
        &mut output,
        &[
            Column::left("ID", 36),
            Column::left("Title", 24).grow(),
            Column::left("Last Channel", 12),
            Column::right("Turns", 5),
            Column::right("Forks", 5),
            Column::left("Last Turn", 16),
            Column::left("Created", 16),
        ],
        &rows,
    );
    let _ = writeln!(
        output,
        "\n  {} session(s)\n\n  Show:        vis-agent sessions show <ID>\n  Fork:        vis-agent sessions fork <ID> [--title TITLE]\n  Export:      vis-agent sessions export <ID> --md\n  Move:        vis-agent sessions export <ID> --snapshot FILE",
        rows.len()
    );
    Ok(Output::stdout(output))
}

fn show(store: &dyn db::Store, s: &db::SessionRecord) -> db::Result<String> {
    let stat = store.session_turn_stats(&s.id)?;
    let states = store.session_states(&s.id)?;
    let id = &s.id;
    let title = s.title.as_deref().unwrap_or("-");
    let mut text = format!(
        "\n  Session {id}\n  ─────────────────────────────────\n  Title:        {title}\n  Channel:      {}\n  Turns:        {}\n  Forks:        {}\n  Created:      {}\n  Last turn:    {}\n",
        s.channel,
        stat.as_ref().map_or(0, |r| r.turn_count),
        states.len().saturating_sub(1),
        date(Some(s.created_at)),
        date(stat.and_then(|r| r.latest_turn_at))
    );
    for (name, value) in [
        ("Model:       ", s.model.as_ref()),
        ("Provider:    ", s.provider.as_ref()),
    ] {
        if let Some(value) = value {
            let _ = writeln!(text, "  {name} {value}");
        }
    }
    if let Some(state) = states.last()
        && let Some(root) = store.state_root(&state.state_id)?
    {
        let _ = writeln!(text, "  Root:         {root}");
    }
    if !states.is_empty() {
        text.push_str("\n  States\n");
        let rows: Vec<_> = states
            .into_iter()
            .map(|r| {
                vec![
                    r.version.to_string(),
                    r.state_id.into_string(),
                    r.parent_state_id
                        .as_ref()
                        .map(db::SessionStateId::as_str)
                        .and_then(|p| p.get(..8))
                        .unwrap_or("-")
                        .into(),
                    r.turn_count.to_string(),
                    date(Some(r.created_at)),
                ]
            })
            .collect();
        table::render(
            &mut text,
            &[
                Column::right("Version", 7),
                Column::left("State ID", 36),
                Column::left("Parent", 8),
                Column::right("Turns", 5),
                Column::left("Created", 16),
            ],
            &rows,
        );
    }
    let _ = write!(
        text,
        "\n  Export:  vis-agent sessions export {} --md\n\n",
        id.get(..8).unwrap_or(id)
    );
    Ok(text)
}

fn search(store: &dyn db::Store, args: &Arguments) -> io::Result<Output> {
    let query = args.value("query").unwrap_or_default();
    if query.trim().is_empty() {
        return Ok(stdout_error(
            "vis-agent sessions search <query> [--limit N]\n\nSearches session transcripts.\n"
                .into(),
            1,
        ));
    }
    let limit = args
        .value("limit")
        .and_then(|s| s.parse::<i64>().ok())
        .unwrap_or(25)
        .max(1) as usize;
    let groups = store
        .session_search(None, query, None)
        .map_err(io::Error::other)?;
    let rows: Vec<_> = groups
        .iter()
        .flat_map(|group| group.hits.iter().map(|hit| (&group.id, hit)))
        .take(limit)
        .collect();
    if rows.is_empty() {
        return Ok(Output::stdout(format!("No matches for: {query}\n")));
    }
    let mut output = format!(
        "{} {} for: {query}\n\n",
        rows.len(),
        if rows.len() == 1 { "match" } else { "matches" }
    );
    for (id, hit) in rows {
        let side = match hit.side {
            db::SearchSide::Request => "request",
            db::SearchSide::Reply => "reply",
            db::SearchSide::Thinking => "thinking",
        };
        let snippet = hit
            .snippet
            .as_deref()
            .unwrap_or_default()
            .split_whitespace()
            .collect::<Vec<_>>()
            .join(" ");
        let _ = writeln!(
            output,
            "{}  {side:<8}  {snippet}",
            id.get(..8).unwrap_or(id)
        );
    }
    Ok(Output::stdout(output))
}

fn project_rows(store: &dyn db::Store) -> io::Result<Vec<db::ProjectRecord>> {
    store
        .project_list(None, db::ArchiveFilter::Include)
        .map_err(io::Error::other)
}

fn projects(store: &dyn db::Store) -> io::Result<Output> {
    let rows = project_rows(store)?;
    if rows.is_empty() {
        return Ok(Output::stdout("No projects found.\n"));
    }
    let mut output = String::from("\n  Projects\n\n");
    let rows: Vec<_> = rows
        .into_iter()
        .map(|p| {
            vec![
                p.id,
                p.name,
                p.root.unwrap_or_else(|| "-".into()),
                p.session_count.to_string(),
                if p.archived_at.is_some() {
                    "archived".into()
                } else {
                    "active".into()
                },
            ]
        })
        .collect();
    table::render(
        &mut output,
        &[
            Column::left("ID", 36),
            Column::left("Name", 24).grow(),
            Column::left("Root", 28).grow(),
            Column::right("Sessions", 8),
            Column::left("State", 8),
        ],
        &rows,
    );
    let _ = writeln!(
        output,
        "\n  {} project(s)\n\n  Delete the project only:      vis-agent projects delete <ID>\n  Delete it and its sessions:   vis-agent projects delete <ID> --with-sessions",
        rows.len()
    );
    Ok(Output::stdout(output))
}

fn delete_project(
    globals: &Globals,
    args: &Arguments,
    store: &dyn db::Store,
) -> io::Result<Output> {
    let rows = project_rows(store)?;
    let input = args.value("project-id").unwrap_or_default();
    let needle = input.trim().to_ascii_lowercase();
    let found: Vec<_> = rows
        .iter()
        .filter(|r| !needle.is_empty() && r.id.starts_with(&needle))
        .collect();
    let p = if let Some(exact) = found.iter().find(|r| r.id == needle) {
        *exact
    } else if let [p] = found.as_slice() {
        p
    } else if found.is_empty() {
        return Ok(stdout_error(
            format!(
                "Project not found: {input}\n\nList existing projects with:\n  vis-agent projects\n"
            ),
            1,
        ));
    } else {
        let mut out = format!(
            "Ambiguous project id: {input} ({} matches)\n\n",
            found.len()
        );
        for p in found {
            let _ = writeln!(out, "  {}  {}", p.id, p.name);
        }
        return Ok(stdout_error(out, 1));
    };
    let members = store
        .project_session_ids(&p.id)
        .map_err(io::Error::other)?
        .len();
    let recursive = args.flag("with-sessions");
    let query = if recursive { "?is_recursive=true" } else { "" };
    let path = format!("/v1/projects/{}{query}", p.id);
    let reply: Option<Deleted> = attached(globals, args)?.request(Method::DELETE, &path, None)?;
    let mut out = format!("Deleted project {} ({})\n", p.id, p.name);
    if recursive {
        let _ = writeln!(
            out,
            "  {} session(s) deleted with it.",
            reply.map_or(0, |reply| reply.deleted_session_ids.len())
        );
    } else if members != 0 {
        let _ = writeln!(
            out,
            "  {members} session(s) kept, now project-less.\n  Delete one with: vis-agent sessions delete <ID>"
        );
    }
    Ok(Output::stdout(out))
}

/// The part of the answer to a project delete that the command shows.
#[derive(Deserialize)]
struct Deleted {
    #[serde(default)]
    deleted_session_ids: Vec<IgnoredAny>,
}

/// The part of an imported session that the command shows.
#[derive(Deserialize)]
struct Imported {
    id: String,
    title: Option<String>,
}

fn import(globals: &Globals, args: &Arguments) -> io::Result<Output> {
    let input = args
        .value("file")
        .filter(|s| !s.trim().is_empty())
        .ok_or_else(|| argument("Name the session file: vis-agent sessions import FILE"))?;
    let path = std::path::absolute(input)?;
    if !path.is_file() {
        return Err(argument(&format!("No session file at {}", path.display())));
    }
    let space = args.value("space");
    let folder = if let Some(root) = args.value("root") {
        let path = PathBuf::from(root);
        if !path.is_dir() {
            return Err(argument(&format!("No folder at {}", path.display())));
        }
        Some(path.canonicalize()?)
    } else {
        Some(env::current_dir()?)
    };
    let mut query = vec![];
    for (key, value) in [
        ("root", folder.as_deref().and_then(Path::to_str)),
        ("space_id", space),
        ("key", args.value("key")),
    ] {
        if let Some(v) = value {
            query.push(format!("{key}={}", escaped(v)));
        }
    }
    let mut data = Vec::new();
    fs::File::open(&path)?
        .take((SNAPSHOT_LIMIT + 1) as u64)
        .read_to_end(&mut data)?;
    if data.len() > SNAPSHOT_LIMIT {
        return Err(argument("The session snapshot exceeds the size limit"));
    }
    let reply = attached(globals, args)?.raw_request(
        Method::POST,
        &format!("/v1/sessions/actions/import?{}", query.join("&")),
        Some(("application/octet-stream", data.into())),
        LONG,
        2_000_000,
    )?;
    let Imported { id, title } = read(&reply)?;
    let title = title.filter(|t| !t.is_empty());
    let title = title.map_or_else(String::new, |t| format!(" \"{t}\""));
    Ok(Output::stdout(format!("Imported session {id}{title}\n")))
}

fn export(globals: &Globals, args: &Arguments, id: &str) -> io::Result<Output> {
    let file = |name| args.value(name).map(str::trim).filter(|s| !s.is_empty());
    let html = file("html");
    let snapshot = file("snapshot");
    let atif = args.flag("atif");
    if [args.flag("md"), atif, html.is_some(), snapshot.is_some()]
        .into_iter()
        .filter(|&b| b)
        .count()
        > 1
    {
        return Ok(stdout_error(
            "Choose exactly one of --md, --atif, --html PATH or --snapshot PATH.\n".into(),
            2,
        ));
    }
    let route = if snapshot.is_some() {
        "snapshot"
    } else if html.is_some() {
        "transcript.html"
    } else if atif {
        "trajectory.json"
    } else {
        "transcript.md"
    };
    let data = attached(globals, args)?.raw_request(
        Method::GET,
        &format!("/v1/sessions/{id}/{route}"),
        None,
        LONG,
        SNAPSHOT_LIMIT,
    )?;
    if let Some(path) = snapshot.or(html) {
        let (ext, name) = if snapshot.is_some() {
            ("vissnap", "snapshot")
        } else {
            ("html", "HTML")
        };
        let path = if path.to_ascii_lowercase().ends_with(&format!(".{ext}")) {
            path.into()
        } else {
            format!("{path}.{ext}")
        };
        let path = std::path::absolute(path)?;
        let mut out = format!("Exported {name}: {}", path.display());
        if snapshot.is_some() {
            let Counts { sessions, turns } = counts(&data)?;
            let _ = write!(
                out,
                " ({}, {})",
                peer::plural(sessions, "session"),
                peer::plural(turns, "turn")
            );
            let _ = writeln!(
                out,
                "\n  Import:  vis-agent sessions import {}",
                path.file_name().unwrap_or_default().to_string_lossy()
            );
        } else {
            out.push('\n');
        }
        atomic(&path, &data)?;
        Ok(Output::stdout(out))
    } else {
        String::from_utf8(data.to_vec())
            .map(Output::stdout)
            .map_err(io::Error::other)
    }
}

/// The part of a snapshot manifest that the command shows.
#[derive(Deserialize)]
struct Manifest {
    counts: Counts,
}

#[derive(Deserialize)]
struct Counts {
    sessions: u64,
    turns: u64,
}

fn counts(data: &[u8]) -> io::Result<Counts> {
    let invalid = || io::Error::other("The gateway did not return a session snapshot.");
    if !data.starts_with(b"VISSNAP\0") {
        return Err(invalid());
    }
    let len = data
        .get(12..16)
        .and_then(|b| b.try_into().ok())
        .map(u32::from_be_bytes)
        .ok_or_else(invalid)? as usize;
    let manifest = data.get(16..16 + len).ok_or_else(invalid)?;
    let Manifest { counts } = serde_json::from_slice(manifest)?;
    Ok(counts)
}

fn atomic(path: &Path, data: &[u8]) -> io::Result<()> {
    use vis_gateway_core::ports::Random as _;
    let parent = path
        .parent()
        .ok_or_else(|| argument("The output needs a parent folder."))?;
    fs::create_dir_all(parent)?;
    let id = crate::server::NativeRandom
        .uuid()
        .ok_or_else(|| io::Error::other("Cannot generate a file name."))?;
    let tmp = parent.join(format!(".vissnap-{id}.tmp"));
    let mut options = fs::OpenOptions::new();
    #[cfg(unix)]
    {
        use std::os::unix::fs::OpenOptionsExt as _;
        options.mode(0o600);
    }
    let mut file = options.write(true).create_new(true).open(&tmp)?;
    let result = (|| {
        file.write_all(data)?;
        file.sync_all()?;
        drop(file);
        fs::rename(&tmp, path)
    })();
    if result.is_err() {
        let _ = fs::remove_file(tmp);
    }
    result
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn command_words_keep_their_text() {
        for (path, command) in [
            (["sessions", "import"], Command::Import),
            (["sessions", "list"], Command::ListSessions),
            (["sessions", "search"], Command::Search),
            (["sessions", "show"], Command::Session(SessionCommand::Show)),
            (
                ["sessions", "delete"],
                Command::Session(SessionCommand::Delete),
            ),
            (["sessions", "fork"], Command::Session(SessionCommand::Fork)),
            (
                ["sessions", "export"],
                Command::Session(SessionCommand::Export),
            ),
            (["projects", "list"], Command::ListProjects),
            (["projects", "delete"], Command::DeleteProject),
        ] {
            assert_eq!(Command::parse(&path), Some(command));
        }
        assert_eq!(Command::parse(&["projects", "other"]), None);
    }
}
