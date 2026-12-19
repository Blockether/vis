use crate::workspace;

use crate::render_check;

use std::{
    collections::{BTreeMap, BTreeSet},
    fs,
    path::PathBuf,
};

use crossterm::event::{KeyCode, KeyEvent, KeyModifiers};
use ratatui::{Terminal, backend::TestBackend, layout::Rect};
use serde::Deserialize;
use serde_json::Value;
use vis_tui_theme::Palette;

use super::*;

#[test]
fn session_preview_keeps_only_prose() {
    for (raw, expected) in [
        ("[IMAGE #1] XD to nie wygląda", "XD to nie wygląda"),
        ("/plan [Image #2] popraw [IMAGE #3] tekst", "popraw tekst"),
        ("[Pasted #1: 2 lines, 95 B] /help", "Untitled session"),
        ("/tmp/file [notes]", "/tmp/file [notes]"),
    ] {
        let session = serde_json::json!({"title":raw});
        assert_eq!(model::session_title(&session, None), expected);
        let local = LocalTab {
            draft: raw.into(),
            ..Default::default()
        };
        assert_eq!(model::session_title(&Value::Null, Some(&local)), expected);
        assert_eq!(crate::shell::header::placeholder(Some(raw)), expected);
    }
}

#[test]
fn fleet_safety_poll_waits_for_a_ready_sidebar_and_reads_on_draft_changes() {
    let mut rail = NavigatorState::default();
    let poll = |rail: &mut NavigatorState, now, dirty: &[&str]| {
        update(
            rail,
            NavigatorMsg::SafetyPoll {
                now,
                dirty: dirty.iter().map(|id| (*id).into()).collect(),
            },
        )
    };
    assert!(poll(&mut rail, 0, &[]).is_empty());
    rail.now_ms = 1_000;
    assert_eq!(
        update(
            &mut rail,
            NavigatorMsg::Open {
                focused: true,
                height: 24,
            },
        )
        .len(),
        2
    );
    rail.loading = false;
    assert!(poll(&mut rail, 1_500, &[]).is_empty());
    rail.loading = true;
    assert!(poll(&mut rail, 2_000, &["s1"]).is_empty());
    rail.loading = false;
    let effects = poll(&mut rail, 3_000, &["s1"]);
    assert!(effects.iter().any(|effect| matches!(effect,
        Effect::Query { query: vis_tui_wire::navigator::Query::Overview { dirty }, .. }
            if dirty == &["s1"])));
    rail.loading = false;
    assert!(poll(&mut rail, 62_999, &["s1"]).is_empty());
    assert_eq!(poll(&mut rail, 63_000, &["s1"]).len(), 2);
}

#[test]
fn failed_project_load_shows_retry_and_keeps_rows() {
    let mut rail = NavigatorState {
        loading: true,
        projects: vec![serde_json::json!({"id":"saved"})],
        ..NavigatorState::default()
    };
    update(
        &mut rail,
        NavigatorMsg::Wire(Reply::Projects, Err("gateway HTTP 502".into())),
    );
    assert!(!rail.loading);
    assert_eq!(rail.error.as_deref(), Some("Load failed · r retry"));
    assert_eq!(rail.projects[0]["id"], "saved");
}

#[derive(Deserialize)]
struct RailInput {
    cols: u16,
    rows: u16,
    keys: Vec<String>,
    open: bool,
    focused: bool,
    index: usize,
    projects: Vec<Value>,
    groups: Option<BTreeMap<String, Vec<Value>>>,
    folder: Option<Folder>,
    pages: Option<BTreeMap<String, ProjectPage>>,
    tabs: Vec<LocalTab>,
    active_session: Option<String>,
    active_project: Option<String>,
    expanded: BTreeSet<String>,
    selected: BTreeMap<String, BTreeSet<String>>,
}

fn fixture_root() -> PathBuf {
    workspace::current_workspace()
        .unwrap()
        .join("apps/vis-tui/fixtures/navigator")
}

fn key(name: &str) -> KeyEvent {
    KeyEvent::new(
        match name {
            "C-u" => return KeyEvent::new(KeyCode::Char('u'), KeyModifiers::CONTROL),
            "up" => KeyCode::Up,
            "down" => KeyCode::Down,
            "left" => KeyCode::Left,
            "right" => KeyCode::Right,
            "home" => KeyCode::Home,
            "end" => KeyCode::End,
            "page-up" => KeyCode::PageUp,
            "page-down" => KeyCode::PageDown,
            "escape" => KeyCode::Esc,
            "backspace" => KeyCode::Backspace,
            "space" => KeyCode::Char(' '),
            ch if ch.chars().count() == 1 => KeyCode::Char(ch.chars().next().unwrap()),
            _ => panic!("unknown key {name}"),
        },
        KeyModifiers::NONE,
    )
}

fn rail_state(input: &RailInput) -> NavigatorState {
    NavigatorState {
        open: input.open,
        focused: input.focused,
        index: input.index,
        projects: input.projects.clone(),
        groups: input.groups.clone().unwrap_or_default(),
        folder: input.folder.clone(),
        pages: input.pages.clone(),
        tabs: input.tabs.clone(),
        active_session: input.active_session.clone(),
        active_project: input.active_project.clone(),
        expanded: input.expanded.clone(),
        selected_sessions: input.selected.clone(),
        ..NavigatorState::default()
    }
}

#[test]
fn rail_scenarios_show_projects_and_active_rows() {
    let root = fixture_root();
    for (case, cols, expected) in [
        ("attention", 168, "waiting"),
        ("saved", 96, "Vis"),
        ("folded", 168, "Vis"),
        ("selected", 96, "Vis"),
        ("folder-choices", 96, "notes/"),
        ("folder-empty", 96, "No matching directory"),
    ] {
        let input: RailInput = serde_json::from_slice(
            &fs::read(root.join(format!("inputs/{case}-{cols}.json"))).unwrap(),
        )
        .unwrap();
        let mut state = rail_state(&input);
        for k in input.keys {
            let effects = update(&mut state, NavigatorMsg::Key(key(&k), input.rows));
            assert!(effects.is_empty(), "{case} {k}: {effects:?}");
        }
        let area = geometry(Rect::new(0, 0, input.cols, input.rows), &state)
            .unwrap()
            .rail;
        let mut terminal = Terminal::new(TestBackend::new(area.width, area.height)).unwrap();
        let theme = vis_tui_theme::Theme::by_id("vis-dark").unwrap();
        terminal
            .draw(|frame| render(area, frame.buffer_mut(), &state, theme))
            .unwrap();
        render_check::assert_text(terminal.backend().buffer(), case, &["Projects", expected]);
    }
}

#[derive(Deserialize)]
struct DialogInput {
    cols: u16,
    rows: u16,
    keys: Vec<String>,
    active: Option<String>,
    #[serde(default)]
    sessions: Vec<Value>,
    #[serde(default)]
    projects: Vec<Value>,
    #[serde(default)]
    groups: BTreeMap<String, Value>,
    #[serde(default)]
    phase: String,
    #[serde(default)]
    usage: Value,
}

fn browser_messages(state: &mut browser::BrowserState, message: browser::BrowserMsg) {
    let mut effects = browser::update(state, message);
    while let Some(effect) = effects.pop() {
        if let Effect::Query { reply, .. } = effect {
            let more = match reply {
                Reply::BrowserPage { generation } => browser::update(
                    state,
                    browser::BrowserMsg::Page {
                        generation,
                        result: Ok(serde_json::json!({"sessions": state.sessions.clone()})),
                    },
                ),
                Reply::BrowserPreview {
                    session,
                    generation,
                } => browser::update(
                    state,
                    browser::BrowserMsg::Preview {
                        id: session,
                        generation,
                        result: Ok(Value::Null),
                    },
                ),
                _ => panic!("unexpected browser reply {reply:?}"),
            };
            effects.extend(more);
        }
    }
}

fn dialog_buffer(
    (w, h): (u16, u16),
    input: DialogInput,
    palette: &dyn Palette,
    is_browser: bool,
) -> ratatui::buffer::Buffer {
    let area = Rect::new(0, 0, w + if is_browser { 2 } else { 0 }, h);
    let mut terminal = Terminal::new(TestBackend::new(area.width, h)).unwrap();
    if is_browser {
        let mut state = browser::BrowserState::seed(input.sessions, input.projects, input.groups);
        browser_messages(
            &mut state,
            browser::BrowserMsg::Open {
                active: input.active,
            },
        );
        browser_messages(
            &mut state,
            browser::BrowserMsg::Resize {
                budget: browser::panes(area).budget,
            },
        );
        for k in input.keys {
            browser_messages(&mut state, browser::BrowserMsg::Key(key(&k)));
        }
        terminal
            .draw(|frame| browser::render(area, frame.buffer_mut(), &state, palette))
            .unwrap();
        let mut inner = ratatui::buffer::Buffer::empty(Rect::new(0, 0, w, h));
        for y in 0..h {
            for x in 0..w {
                inner[(x, y)] = terminal.backend().buffer()[(x + 1, y)].clone();
            }
        }
        inner
    } else {
        let phase = match input.phase.as_str() {
            "ready" => metrics::Phase::Ready(input.usage),
            "error" => metrics::Phase::Error,
            _ => metrics::Phase::Loading,
        };
        let mut state = metrics::MetricsState {
            phase,
            ..metrics::MetricsState::default()
        };
        let text_w = metrics::text_width(input.cols);
        assert_eq!(text_w, usize::from(w.saturating_sub(3)).max(1));
        for k in input.keys {
            metrics::update(
                &mut state,
                metrics::MetricsMsg::Key(key(&k)),
                text_w,
                usize::from(h),
            );
        }
        assert_eq!(
            metrics::content_height(&state, input.cols, input.rows)
                .min(input.rows.saturating_sub(17).max(1)),
            h
        );
        terminal
            .draw(|frame| {
                metrics::render(
                    area,
                    frame.buffer_mut(),
                    &state,
                    usize::from(area.width.saturating_sub(3)),
                    palette,
                )
            })
            .unwrap();
        terminal.backend().buffer().clone()
    }
}

#[test]
fn sessions_browser_keeps_one_row_above_and_below_on_resize() {
    let area = Rect::new(0, 0, 120, 40);
    let modal = modal::browser_modal(&browser::BrowserState::default(), area);
    for height in [16, 40, 80] {
        let area = Rect { height, ..area };
        let layout = crate::dialogs::measure_dialog(area, modal.host, Default::default());
        assert_eq!(layout.footprint.y, 1);
        assert_eq!(layout.footprint.bottom(), height - 1);
    }
}

#[test]
fn browser_and_metrics_dialogs_keep_results_visible() {
    let root = fixture_root();
    for (case, cols, size, expected) in [
        ("browser-current", 96, (86, 13), "Current session"),
        (
            "browser-empty",
            96,
            (86, 13),
            "Only empty untitled sessions hidden",
        ),
        ("browser-filter", 168, (158, 24), "Starred session"),
        ("browser-move", 96, (86, 13), "Middle session"),
        ("browser-show-empty", 96, (86, 13), "Untitled session"),
        ("metrics-details", 168, (122, 33), "Session health"),
        ("metrics-empty", 96, (86, 3), "No measured calls yet"),
        ("metrics-end", 96, (86, 9), "Cached input"),
        (
            "metrics-end",
            168,
            (122, 33),
            "Guidance estimate unavailable",
        ),
        (
            "metrics-error",
            168,
            (122, 3),
            "Session metrics unavailable",
        ),
        ("metrics-ready", 96, (86, 9), "Session health"),
    ] {
        let input: DialogInput = serde_json::from_slice(
            &fs::read(root.join(format!("inputs/{case}-{cols}.json"))).unwrap(),
        )
        .unwrap();
        let theme = vis_tui_theme::Theme::by_id("vis-light").unwrap();
        let buffer = dialog_buffer(size, input, theme, case.starts_with("browser-"));
        render_check::assert_text(&buffer, case, &[expected]);
    }
}

fn at_rail() -> NavigatorState {
    NavigatorState {
        open: true,
        focused: true,
        index: 1,
        projects: vec![serde_json::json!({"id":"a", "name":"Vis", "root":"/work/vis"})],
        ..NavigatorState::default()
    }
}

fn rail_key(state: &mut NavigatorState, code: KeyCode, modifiers: KeyModifiers) -> Vec<Effect> {
    update(state, NavigatorMsg::Key(KeyEvent::new(code, modifiers), 24))
}

fn send_key(state: &mut NavigatorState, code: KeyCode) -> Vec<Effect> {
    rail_key(state, code, KeyModifiers::NONE)
}

#[test]
fn help_does_not_consume_fields_or_move_selection() {
    let mut state = at_rail();
    let ctrl_h =
        |state: &mut NavigatorState| rail_key(state, KeyCode::Char('h'), KeyModifiers::CONTROL);
    assert!(matches!(
        ctrl_h(&mut state).as_slice(),
        [Effect::Help { open: true, .. }]
    ));
    assert!(send_key(&mut state, KeyCode::Up).is_empty());
    assert_eq!(state.index, 1);
    assert!(matches!(
        rail_key(&mut state, KeyCode::Char('?'), KeyModifiers::SHIFT).as_slice(),
        [Effect::Help { open: false, .. }]
    ));
    assert!(send_key(&mut state, KeyCode::Backspace).is_empty());
    assert!(send_key(&mut state, KeyCode::Char('h')).is_empty());
    assert!(
        rail_key(
            &mut state,
            KeyCode::Char('h'),
            KeyModifiers::CONTROL | KeyModifiers::ALT
        )
        .is_empty()
    );
    state.focused = false;
    assert!(ctrl_h(&mut state).is_empty());
    state.focused = true;
    send_key(&mut state, KeyCode::Char('/'));
    send_key(&mut state, KeyCode::Char('?'));
    assert_eq!(state.search.as_ref().unwrap().field.text, "?");
    assert!(matches!(
        ctrl_h(&mut state).as_slice(),
        [Effect::Help { open: true, .. }]
    ));
    assert!(matches!(
        send_key(&mut state, KeyCode::Char('?')).as_slice(),
        [Effect::Help { open: false, .. }]
    ));
    assert_eq!(state.search.unwrap().field.text, "?");
}

#[test]
fn directory_listing_is_reused_and_mkdir_commits_the_project() {
    use serde_json::json;
    let mut state = at_rail();
    let effects = send_key(&mut state, KeyCode::Char('+'));
    let [
        Effect::Query {
            query: Query::Browse { path },
            reply,
        },
    ] = effects.as_slice()
    else {
        panic!("{effects:?}")
    };
    assert_eq!(path, "");
    let reply = reply.clone();
    update(
        &mut state,
        NavigatorMsg::Wire(
            reply.clone(),
            Ok(json!({"path":"/work", "entries":[
                {"name":"advisory", "path":"/work/advisory"}, {"name":"vis", "path":"/work/vis", "branch":"main"}
            ]})),
        ),
    );
    for ch in ['v', 'i'] {
        assert!(send_key(&mut state, KeyCode::Char(ch)).is_empty());
    }
    let effects = send_key(&mut state, KeyCode::Tab);
    let [
        Effect::Query {
            query: Query::Browse { path },
            reply: child,
        },
    ] = effects.as_slice()
    else {
        panic!("{effects:?}")
    };
    assert_eq!(path, "/work/vis/");
    update(
        &mut state,
        NavigatorMsg::Wire(reply, Ok(json!({"path":"/stale", "entries":[]}))),
    );
    assert!(state.folder.as_ref().unwrap().loading);
    update(
        &mut state,
        NavigatorMsg::Wire(child.clone(), Ok(json!({"path":"/work/vis", "entries":[]}))),
    );
    let effects = rail_key(&mut state, KeyCode::Char('n'), KeyModifiers::CONTROL);
    assert!(
        matches!(effects.as_slice(), [Effect::Dialog(menu::Dialog::FolderName { path })] if path == "/work/vis")
    );
    let mkdir = Mutation::CreateDirectory {
        path: "/work/vis".into(),
        name: "new".into(),
    };
    let effects = update(
        &mut state,
        NavigatorMsg::Mutation(mkdir, Ok(json!({"path":"/work/vis/new"})), 24),
    );
    assert!(
        matches!(effects.as_slice(), [Effect::Mutate(Mutation::EnsureProject { root, name: None })] if root == "/work/vis/new")
    );
    assert!(state.folder.is_none());
}

#[test]
fn search_reads_one_bounded_gateway_result_and_pages_locally() {
    use serde_json::json;
    let mut state = at_rail();
    send_key(&mut state, KeyCode::Char('/'));
    let first = send_key(&mut state, KeyCode::Char('x'));
    let [
        Effect::Query {
            query: Query::Search(q),
            reply,
        },
    ] = first.as_slice()
    else {
        panic!("{first:?}")
    };
    assert_eq!(q.limit, 200);
    assert!(q.include_archived);
    let rows: Vec<_> = (0..20).map(|id| json!({"id":id.to_string(), "project_id":"a", "match":{"kind":"reply"}, "archived_at":1})).collect();
    update(
        &mut state,
        NavigatorMsg::Wire(reply.clone(), Ok(json!({"sessions":rows}))),
    );
    assert_eq!(state.search.as_ref().unwrap().rows.len(), 8);
    let next = entries(&state)
        .into_iter()
        .find(|row| {
            matches!(
                row.kind,
                RowKind::Page {
                    kind: PageKind::Search,
                    next: true,
                    ..
                }
            )
        })
        .unwrap();
    state.index = next.index;
    assert!(send_key(&mut state, KeyCode::Enter).is_empty());
    assert_eq!(state.search.as_ref().unwrap().offset, 8);
    assert_eq!(state.search.as_ref().unwrap().rows[0]["id"], "8");
    send_key(&mut state, KeyCode::Char('y'));
    update(
        &mut state,
        NavigatorMsg::Wire(reply.clone(), Ok(json!({"sessions":rows}))),
    );
    assert!(state.search.as_ref().unwrap().rows.is_empty());
}

#[test]
fn copy_on_the_focused_saved_row_uses_the_marked_session_id() {
    let mut state = at_rail();
    state.expanded.insert("a".into());
    state.pages = Some(BTreeMap::from([(
        "a".into(),
        ProjectPage {
            sessions: vec![serde_json::json!({"id":"saved", "title":"Saved session"})],
            ..ProjectPage::default()
        },
    )]));
    send_key(&mut state, KeyCode::End);
    assert!(matches!(
        send_key(&mut state, KeyCode::Char('y')).as_slice(),
        [Effect::Copy(text)] if text == "vis_session_id#saved"
    ));
}

#[test]
fn deletion_clears_every_held_rail_row_without_reading_gateway() {
    use serde_json::json;
    let mut state = at_rail();
    let gone = json!({"id":"gone"});
    state.expanded.insert("a".into());
    state.pages = Some(BTreeMap::from([(
        "a".into(),
        ProjectPage {
            sessions: vec![gone.clone(), json!({"id":"keep", "title":"Keep this"})],
            grouped: vec![gone.clone()],
            awaiting: vec![gone.clone()],
            current: gone.clone(),
            ..ProjectPage::default()
        },
    )]));
    state
        .selected_sessions
        .insert("a".into(), BTreeSet::from(["gone".into(), "keep".into()]));
    state.tabs = ["gone", "keep"]
        .into_iter()
        .map(|id| LocalTab {
            session_id: id.into(),
            draft: "Draft".into(),
            ..LocalTab::default()
        })
        .collect();
    state.drafts.insert("gone".into(), state.tabs[0].clone());
    for _ in 0..2 {
        assert!(update(&mut state, NavigatorMsg::SavedSessionDeleted("gone".into())).is_empty());
    }
    assert_eq!(state.tabs.len(), 1);
    assert_eq!(state.tabs[0].draft, "Draft");
    assert!(!state.drafts.contains_key("gone"));
    assert_eq!(
        state.selected_sessions["a"],
        BTreeSet::from(["keep".into()])
    );
    let page = &state.pages.as_ref().unwrap()["a"];
    assert!(page.grouped.is_empty() && page.awaiting.is_empty() && page.current.is_null());
    assert_eq!(page.sessions[0]["id"], "keep");
}

#[test]
fn recency_ignores_stars_and_last_opened_and_uses_ids_to_break_ties() {
    let input: DialogInput = serde_json::from_slice(
        &fs::read(fixture_root().join("inputs/browser-current-96.json")).unwrap(),
    )
    .unwrap();
    let mut state = browser::BrowserState::seed(input.sessions, input.projects, input.groups);
    state.sessions[1]["last_opened_at"] = 5000.into();
    browser_messages(
        &mut state,
        browser::BrowserMsg::Open {
            active: input.active,
        },
    );
    assert_eq!(state.ids(), ["newest", "middle", "current", "star"]);
    assert_eq!(state.selection().as_deref(), Some("current"));
    assert_eq!(
        browser::update(
            &mut state,
            browser::BrowserMsg::Key(KeyEvent::new(KeyCode::Enter, KeyModifiers::NONE))
        ),
        [Effect::OpenSession("current".into())]
    );
    let mut state = browser::BrowserState::seed(
        vec![
            serde_json::json!({"id":"b","title":"B","modified_at":2000}),
            serde_json::json!({"id":"a","title":"A","modified_at":2000}),
        ],
        Vec::new(),
        BTreeMap::new(),
    );
    browser_messages(&mut state, browser::BrowserMsg::Open { active: None });
    assert_eq!(state.ids(), ["a", "b"]);
}

#[test]
fn browser_sorts_by_the_order_the_gateway_reports() {
    let sessions = vec![
        serde_json::json!({"id":"a","title":"zeta","created_at":1000,"modified_at":9000}),
        serde_json::json!({"id":"b","title":"Alpha","created_at":3000,"modified_at":2000}),
        serde_json::json!({"id":"c","title":"","turn_count":1,"created_at":2000,"modified_at":5000}),
    ];
    for (order, ids) in [
        ("recent", ["a", "c", "b"]),
        ("created", ["b", "c", "a"]),
        ("name", ["b", "a", "c"]),
    ] {
        let mut state = browser::BrowserState::seed(sessions.clone(), Vec::new(), BTreeMap::new());
        let mut effects = browser::update(&mut state, browser::BrowserMsg::Open { active: None });
        while let Some(effect) = effects.pop() {
            if let Effect::Query {
                reply: Reply::BrowserPage { generation },
                ..
            } = effect
            {
                effects.extend(browser::update(
                    &mut state,
                    browser::BrowserMsg::Page {
                        generation,
                        result: Ok(serde_json::json!({"sessions": sessions, "order": order})),
                    },
                ));
            }
        }
        assert_eq!(state.ids(), ids, "{order}");
    }
}

#[test]
fn export_filename_and_atomic_replace() {
    use transfer::{file_name, import_file, write_export};
    let id = "0f3f2a1e-1111-4222-8333-444455556666";
    assert_eq!(
        file_name(Some("  Fix: a/b\\c.. D!  "), id, "html"),
        "fix-a-b-c-d-0f3f2a1e.html"
    );
    assert_eq!(file_name(None, id, "md"), "vis-session-0f3f2a1e.md");
    assert_eq!(
        file_name(Some("…/…"), id, "vissnap"),
        "vis-session-0f3f2a1e.vissnap"
    );
    let long = file_name(Some(&"deploy ".repeat(30)), id, "md");
    assert_eq!(long, format!("{}-0f3f2a1e.md", &"deploy-".repeat(30)[..48]));
    assert!(!long.contains("--"));
    let dir = std::env::temp_dir().join(format!("vis-navigator-test-{}", std::process::id()));
    let target = dir.join("Vis Artifacts");
    write_export(&target, "a.md", b"first").unwrap();
    let path = write_export(&target, "a.md", b"second").unwrap();
    assert_eq!(fs::read(&path).unwrap(), b"second");
    assert_eq!(
        fs::read_dir(&target)
            .unwrap()
            .map(|e| e.unwrap().file_name())
            .collect::<Vec<_>>(),
        ["a.md"]
    );
    assert_eq!(import_file("  './Vis Artifacts/a.md'  ", Some(&dir)), None);
    assert_eq!(
        import_file("  '~/Vis Artifacts/a.md'  ", Some(&dir)).as_ref(),
        Some(&path)
    );
    assert_eq!(import_file("~/Vis Artifacts", Some(&dir)), None);
    assert_eq!(
        &roots::ancestor_roots(&path).unwrap()[..2],
        &[path.canonicalize().unwrap(), target.canonicalize().unwrap()]
    );
    fs::remove_dir_all(&dir).unwrap();
}

#[test]
fn fork_sends_the_selected_persisted_turn_not_its_ordinal() {
    use serde_json::json;
    let rows = fork::points(&json!({"turns":[
        {"turn_id":"turn-41", "request":"One  line\nthen another"},
        {"turn_id":"turn-42", "request_kind":"council", "council":{"note":"Review request"}},
        {"turn_id":"turn-43"}
    ]}));
    assert_eq!(
        (rows[0].label.as_str(), rows[0].hint.as_str()),
        ("One line then another", "t1")
    );
    assert_eq!(
        (rows[1].label.as_str(), rows[1].hint.as_str()),
        ("Council: Review request", "t2")
    );
    assert_eq!(rows[2].label, "(no message)");
    let selected = fork::mutation("source", Some(&rows[1]));
    assert_eq!(
        selected,
        Mutation::ForkSession {
            id: "source".into(),
            through: Some("turn-42".into())
        }
    );
    let mut state = at_rail();
    let effects = update(
        &mut state,
        NavigatorMsg::Mutation(selected.clone(), Ok(json!({"session":{"id":"new"}})), 24),
    );
    assert_eq!(effects[0], Effect::OpenSession("new".into()));
    assert!(effects.iter().any(|e| matches!(
        e,
        Effect::Query {
            query: Query::Projects { .. },
            ..
        }
    )));
    assert!(
        update(
            &mut state,
            NavigatorMsg::Mutation(selected, Err("offline".into()), 24)
        )
        .is_empty()
    );
}

#[test]
fn metrics_keeps_the_gateway_accounting_and_scrolls_disclosures() {
    let fixture: Value = serde_json::from_str(include_str!(
        "../../../../../../contract/fixtures/session-health.json"
    ))
    .unwrap();
    for case in fixture["cases"].as_array().unwrap() {
        let mut usage = fixture["usage"].clone();
        if let Some(health) = case.get("health") {
            usage["health"] = health.clone();
        }
        let mut state = metrics::MetricsState {
            phase: metrics::Phase::Ready(usage),
            parts: true,
            roots: true,
            ..metrics::MetricsState::default()
        };
        let rows = metrics::measure(&state, 120);
        let joined = rows
            .iter()
            .map(|r| r.text.as_str())
            .collect::<Vec<_>>()
            .join(" ");
        let expected = &case["expected"];
        let stat = |label| {
            rows.iter()
                .find(|r| r.label.as_deref() == Some(label))
                .and_then(|r| r.value.as_deref())
        };
        let who = case["name"].as_str().unwrap();
        if who == "logical message sources" {
            for part in case["health"]["breakdown"].as_array().unwrap() {
                let expected = format!("~{}", part["tokens"]);
                assert_eq!(
                    stat(part["label"].as_str().unwrap()),
                    Some(expected.as_str())
                );
            }
        }
        assert!(
            joined.contains(expected["pressure"].as_str().unwrap()),
            "{who}"
        );
        assert_eq!(stat("Total input"), Some("2,100,000"), "{who}");
        assert_eq!(stat("Local estimate"), None, "{who}");
        assert_eq!(
            stat("Provider-reported input"),
            expected["reported"].as_str(),
            "{who}"
        );
        if let Some(projection) = expected["projection"].as_str() {
            assert!(
                joined.contains(&format!("{projection} · split of reported input")),
                "{who}"
            );
        }
        assert_eq!(
            rows.iter().find_map(|r| r.meter).is_some(),
            expected["percent"].is_number(),
            "{who}"
        );
        assert_eq!(
            stat("Projected after fold"),
            expected["projected"].as_i64().map(|_| "~121,000 tokens"),
            "{who}"
        );
        assert_eq!(
            stat("Fold change"),
            expected["before_fold"]
                .as_i64()
                .map(|_| "162,177 → 138,684 · net -23,493"),
            "{who}"
        );
        assert_eq!(
            joined.contains("awaiting the next measurement"),
            case["health"]["stale"] == true,
            "{who}"
        );
        metrics::update(&mut state, metrics::MetricsMsg::Key(key("end")), 120, 10);
        assert_eq!(state.scroll, rows.len() - 10);
        metrics::update(&mut state, metrics::MetricsMsg::Key(key("home")), 120, 10);
        assert_eq!(state.scroll, 0);
    }
    let input: DialogInput = serde_json::from_slice(
        &fs::read(fixture_root().join("inputs/metrics-ready-96.json")).unwrap(),
    )
    .unwrap();
    let mut usage = input.usage;
    for (ratio, expected) in [(0.0, 0), (0.17, 17), (0.8, 80), (1.4, 100)] {
        usage["health"]["budget_used_ratio"] = ratio.into();
        let state = metrics::MetricsState {
            phase: metrics::Phase::Ready(usage.clone()),
            ..Default::default()
        };
        assert_eq!(
            metrics::measure(&state, 100)
                .iter()
                .find(|line| line.meter.is_some())
                .unwrap()
                .fill,
            expected
        );
    }
}

#[derive(Deserialize)]
struct WorkflowInput {
    cols: u16,
    rows: u16,
    keys: Vec<String>,
    #[serde(default)]
    title: String,
    #[serde(default)]
    session: String,
    #[serde(default)]
    turns: Value,
}

#[test]
fn workflows_return_cancel_export_and_fork_outcomes() {
    use crate::dialogs::{self, DialogsMsg, DialogsState, Key};
    use modal::Outcome;
    use vis_tui_wire::navigator::ExportFormat;
    let root = fixture_root();
    let theme = vis_tui_theme::Theme::by_id("vis-dark").unwrap();
    for (case, cols, title) in [
        ("delete-cancel", 96, "Delete session"),
        ("export-format", 168, "Export session as"),
        ("fork-filter", 96, "Fork session at"),
    ] {
        let input: WorkflowInput = serde_json::from_slice(
            &fs::read(root.join(format!("inputs/{case}-{cols}.json"))).unwrap(),
        )
        .unwrap();
        let area = Rect::new(0, 0, input.cols, input.rows);
        let request = match case {
            "delete-cancel" => modal::action(menu::Dialog::Delete {
                targets: vec![menu::Target::Session {
                    project: "p".into(),
                    group: None,
                    id: "idle-session".into(),
                }],
                label: input.title,
            }),
            "export-format" => modal::action(menu::Dialog::Export {
                session: input.session,
                title: input.title,
            }),
            "fork-filter" => {
                modal::fork_points(input.session, &serde_json::json!({"turns": input.turns}))
                    .unwrap()
            }
            _ => panic!("Unknown workflow"),
        };
        let mut state = DialogsState::default();
        dialogs::update(&mut state, DialogsMsg::Resize(area));
        dialogs::update(&mut state, DialogsMsg::Open(request.modal));
        for k in input.keys {
            let effects = dialogs::update(
                &mut state,
                DialogsMsg::Key(Key::from_terminal(key(&k)).unwrap()),
            );
            assert!(
                effects
                    .iter()
                    .all(|effect| matches!(effect, dialogs::Effect::QueryChanged { .. }))
            );
        }
        let mut terminal = Terminal::new(TestBackend::new(area.width, area.height)).unwrap();
        terminal
            .draw(|frame| {
                dialogs::render(area, frame.buffer_mut(), &state, theme);
            })
            .unwrap();
        let mut effects = dialogs::update(&mut state, DialogsMsg::Key(Key::Enter));
        let Some(dialogs::Effect::Finished { result, .. }) = effects.pop() else {
            panic!("{case}: The workflow did not finish");
        };
        let outcomes = modal::finish(request.intent, result);
        match case {
            "delete-cancel" => assert!(outcomes.is_empty(), "{case}"),
            "export-format" => assert_eq!(
                outcomes,
                vec![Outcome::Export {
                    session: "0f3f2a1e-1111".into(),
                    format: ExportFormat::Atif,
                    file_name: "fix-a-b-0f3f2a1e.json".into(),
                }]
            ),
            "fork-filter" => assert_eq!(
                outcomes,
                vec![Outcome::Mutate(Mutation::ForkSession {
                    id: "current".into(),
                    through: Some("turn-42".into()),
                })]
            ),
            _ => unreachable!(),
        }
        render_check::assert_text(terminal.backend().buffer(), case, &[title]);
    }
}

#[test]
fn group_colors_follow_the_contract_order() {
    let request = modal::action(menu::Dialog::Recolor {
        target: menu::Target::Group {
            project: "project".into(),
            id: "group".into(),
        },
    });
    let crate::dialogs::Dialog::Picker(picker) = request.modal.dialog else {
        panic!("Expected a group color picker");
    };
    assert_eq!(picker.items.len(), 8);
    assert_eq!(picker.items[0].id, "slate");
    assert_eq!(picker.items[0].label, "● Slate");
    assert_eq!(
        modal::finish(
            request.intent,
            crate::dialogs::DialogResult::Item(picker.items[0].clone())
        ),
        vec![modal::Outcome::Mutate(Mutation::EditGroup {
            id: "group".into(),
            edit: serde_json::json!({"color":"slate"})
        })]
    );
}

#[test]
fn dark_rail_selection_stays_distinct_and_readable() {
    use vis_tui_theme::{Scheme, Theme, contrast_ratio};
    fn check(state: &NavigatorState, cols: u16, index: usize, theme: &Theme) {
        let area = geometry(Rect::new(0, 0, cols, 36), state).unwrap().rail;
        let y = (0..area.height)
            .find(|&y| hit(area, state, 1, y) == Some(Hit::Row(index)))
            .expect("Selected row is visible");
        let mut buffer = ratatui::buffer::Buffer::empty(area);
        render(area, &mut buffer, state, theme);
        assert!(
            contrast_ratio(buffer[(1, y)].bg, theme.color("terminal-bg")) >= 3.0,
            "{} row {index}",
            theme.name
        );
        for x in 1..area.width - 1 {
            let cell = &buffer[(x, y)];
            if !cell.symbol().trim().is_empty() {
                assert!(
                    contrast_ratio(cell.fg, cell.bg) >= 4.5,
                    "{} row {index} column {x}: {}",
                    theme.name,
                    cell.symbol()
                );
            }
        }
    }
    let root = fixture_root();
    for (case, cols) in [("saved", 96), ("saved", 168), ("attention", 168)] {
        let input: RailInput = serde_json::from_slice(
            &fs::read(root.join(format!("inputs/{case}-{cols}.json"))).unwrap(),
        )
        .unwrap();
        let mut state = rail_state(&input);
        for theme in Theme::all().filter(|theme| theme.mode == Scheme::Dark) {
            for row in entries(&state) {
                if matches!(
                    row.kind,
                    RowKind::Project
                        | RowKind::Section(_)
                        | RowKind::Group { .. }
                        | RowKind::Session { .. }
                        | RowKind::LocalAttention { .. }
                ) {
                    state.focused = true;
                    state.index = row.index;
                    check(&state, cols, row.index, theme);
                    if let RowKind::Session { id, .. } = row.kind {
                        state.focused = false;
                        if state.active_session.as_deref() == Some(&id) {
                            check(&state, cols, row.index, theme);
                        }
                        state
                            .selected_sessions
                            .entry(row.project)
                            .or_default()
                            .insert(id);
                        check(&state, cols, row.index, theme);
                    }
                }
            }
        }
    }
}

#[test]
fn root_paths_use_explicit_context_and_include_the_leaf() {
    use serde_json::json;
    let tmp = tempfile::tempdir().unwrap();
    let cwd = tmp.path();
    let root = cwd.join("project");
    assert_eq!(roots::root(&Value::Null, cwd), cwd);
    assert_eq!(roots::root(&json!(root), cwd), root);
    let leaf = root.join("new").join("leaf");
    let roots = roots::ancestor_roots(&leaf).unwrap();
    assert!(roots[0].ends_with("project/new/leaf"));
    assert!(roots[1].ends_with("project/new"));
    assert!(roots[2].ends_with("project"));
}

#[test]
fn a_query_search_shows_no_page_label_above_the_kept_rows() {
    use serde_json::json;
    let sessions = vec![
        json!({"id":"a", "title":"Audit the sample", "project_id":"p"}),
        json!({"id":"b", "title":"Scratch pad", "project_id":"p"}),
    ];
    let mut state = browser::BrowserState::seed(sessions, Vec::new(), BTreeMap::new());
    browser_messages(&mut state, browser::BrowserMsg::Open { active: None });
    let area = Rect::new(0, 0, 120, 30);
    let border = |state: &browser::BrowserState| {
        let mut buffer = ratatui::buffer::Buffer::empty(area);
        browser::render(
            area,
            &mut buffer,
            state,
            vis_tui_theme::Theme::by_id("vis-dark").unwrap(),
        );
        (0..area.height)
            .map(|y| {
                (0..area.width)
                    .map(|x| buffer[(x, y)].symbol())
                    .collect::<String>()
            })
            .collect::<Vec<_>>()
            .join("\n")
    };
    // The query reply has not arrived.
    let effects = browser::update(&mut state, browser::BrowserMsg::Key(key("A")));
    assert!(!effects.is_empty() && state.loading);
    assert!(!border(&state).contains("Loading"), "{}", border(&state));
    // An empty query loads a page again, as in the reference.
    browser::update(&mut state, browser::BrowserMsg::Key(key("backspace")));
    assert!(border(&state).contains("Loading more sessions…"));
}

// User report: a project without groups painted an empty Groups row only to hold
// "New group". The project's own menu holds the group verbs instead.
#[test]
fn a_project_without_groups_has_no_groups_row_and_its_menu_creates_one() {
    let mut state = at_rail();
    state.expanded.insert("a".into());
    state.pages = Some(BTreeMap::from([(
        "a".into(),
        ProjectPage {
            sessions: vec![serde_json::json!({"id":"saved", "title":"Saved session"})],
            ..ProjectPage::default()
        },
    )]));
    let groups_row = |state: &NavigatorState| {
        entries(state)
            .into_iter()
            .any(|row| matches!(row.kind, RowKind::Section(Section::Groups)))
    };
    assert!(!groups_row(&state));
    let project = entries(&state)
        .into_iter()
        .find(|row| row.project == "a" && matches!(row.kind, RowKind::Project))
        .unwrap();
    let verbs: Vec<_> = menu::row_menu_items(&state, &project)
        .into_iter()
        .filter_map(|item| item.command.map(|cmd| cmd.verb))
        .collect();
    assert!(verbs.contains(&menu::Verb::NewGroup));
    assert!(verbs.contains(&menu::Verb::ShowArchivedGroups));

    state.groups.insert(
        "a".into(),
        vec![serde_json::json!({"id":"g", "name":"Wallet work"})],
    );
    assert!(groups_row(&state));
    state.groups.clear();
    state.archived_groups.insert("a".into());
    assert!(groups_row(&state));
}
