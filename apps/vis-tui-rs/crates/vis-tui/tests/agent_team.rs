// The feature is compiled here until the shell registers it in the program library.
#[path = "../src/agent_team.rs"]
pub mod agent_team;

use agent_team::{
    AgentTeamMsg as Msg, AgentTeamState, Chords, Effect, Speaker, TeamInput,
    background::{self, Background, Input},
    dock,
    model::{self, Agent, LeaderTurn, TeamClock},
    notifications::{Lane, Notice, Notifications},
    toasts::{self, LinkTarget, ToastAction},
    update,
};
use ratatui::{Terminal, backend::TestBackend, buffer::Buffer, layout::Rect, style::Color};
use serde::Deserialize;
use serde_json::Value;
use std::{
    collections::{BTreeMap, BTreeSet},
    fs,
    path::{Path, PathBuf},
};
use vis_tui_theme::{Palette, Theme};

struct GoldenPalette(BTreeMap<String, String>);
impl Palette for GoldenPalette {
    fn color(&self, role: &str) -> Option<Color> {
        self.0.get(role).map(|s| s.parse().unwrap())
    }
}

#[derive(Deserialize)]
struct Frame {
    theme: String,
    palette: BTreeMap<String, String>,
    source: Source,
}
#[derive(Deserialize)]
struct Source {
    input: String,
}
#[derive(Deserialize)]
struct Scenario {
    cols: u16,
    rows: u16,
    chords: Chords,
    #[serde(flatten)]
    surface: Surface,
}
#[derive(Deserialize)]
#[serde(tag = "surface", rename_all = "snake_case")]
enum Surface {
    Dock {
        agents: Vec<Agent>,
        #[serde(default)]
        clocks: Vec<TeamClock>,
        leader: Option<LeaderTurn>,
        running_turn: Option<String>,
        now: i64,
        max_lines: Option<usize>,
        keys: Vec<String>,
        #[serde(default)]
        axis_marks: BTreeMap<String, Vec<i64>>,
    },
    Background {
        footer: u16,
        stages: Vec<Stage>,
    },
    Toasts {
        now: i64,
        actions: Vec<NoticeAction>,
    },
    Card {
        team_id: String,
        agents: Vec<Agent>,
        leader: Option<LeaderTurn>,
        clock: Option<TeamClock>,
        now: i64,
        expanded: bool,
    },
    Speaker {
        agent_name: String,
        request_kind: Option<String>,
        council: Option<Value>,
        role: String,
        status: Option<String>,
    },
}
#[derive(Deserialize)]
struct Stage {
    now: i64,
    #[serde(default)]
    keys: Vec<Input>,
    #[serde(flatten)]
    dock: BackgroundInput,
}
#[derive(Deserialize)]
struct BackgroundInput {
    rows: Vec<background::Task>,
    #[serde(default)]
    agent_count: usize,
    #[serde(default)]
    pending: BTreeSet<String>,
    #[serde(default)]
    live_view_ids: BTreeSet<String>,
}
#[derive(Deserialize)]
#[serde(tag = "op", rename_all = "snake_case")]
enum NoticeAction {
    Push {
        notice: Value,
    },
    Next {
        id: String,
    },
    Dismiss {
        id: String,
    },
    Show {
        sid: Option<String>,
        at: Option<i64>,
    },
}

const SID: &str = "golden-leader";
fn render_scenario(scenario: Scenario, area: Rect, buffer: &mut Buffer, palette: &dyn Palette) {
    let mut state = AgentTeamState::default();
    let chords = &scenario.chords;
    match scenario.surface {
        Surface::Dock {
            agents,
            clocks,
            leader,
            running_turn,
            now,
            max_lines,
            keys,
            axis_marks,
        } => {
            for key in keys {
                update(
                    &mut state,
                    match key.as_str() {
                        "toggle_dock" => Msg::ToggleDock { sid: SID },
                        "toggle_timeline" => Msg::ToggleTimeline { sid: SID },
                        "scroll" => Msg::ScrollDock {
                            sid: SID,
                            rows: model::dock_rows(&agents, running_turn.as_deref()).len(),
                            delta: 1,
                        },
                        _ => panic!("unknown dock step {key}"),
                    },
                );
            }
            // Use reference axis marks to test placement; the live views crate tests mark generation.
            let marks = |span: i64| {
                axis_marks
                    .get(&span.to_string())
                    .cloned()
                    .unwrap_or_default()
            };
            let dock = dock::Dock {
                agents: &agents,
                running_turn: running_turn.as_deref(),
                clocks: &clocks,
                leader: leader.as_ref(),
                now,
                max_lines,
                chords,
                axis_marks: &marks,
            };
            agent_team::render(area, buffer, &state, &TeamInput { sid: SID, dock }, palette);
        }
        Surface::Background { footer, stages } => {
            update(&mut state, Msg::ShowBackground { confirm: false });
            let mut last = None;
            for Stage {
                now,
                keys,
                dock:
                    BackgroundInput {
                        rows,
                        agent_count,
                        pending,
                        live_view_ids,
                    },
            } in stages
            {
                let dock = Background {
                    sid: SID.into(),
                    rows,
                    agent_count,
                    pending,
                    live_view_ids,
                };
                update(
                    &mut state,
                    Msg::BackgroundChanged {
                        dock: &dock,
                        now,
                        cols: area.width,
                    },
                );
                for key in keys {
                    let geometry = state.popover.measure(area.width, footer);
                    update(
                        &mut state,
                        Msg::BackgroundInput {
                            key,
                            dock: &dock,
                            geometry,
                            chords,
                        },
                    );
                }
                update(
                    &mut state,
                    Msg::BackgroundChanged {
                        dock: &dock,
                        now,
                        cols: area.width,
                    },
                );
                last = Some((dock, now));
            }
            if let Some((dock, now)) = last {
                background::render(
                    area,
                    buffer,
                    &state.popover,
                    background::PaintInput {
                        dock: &dock,
                        footer,
                        now,
                        chords,
                    },
                    palette,
                );
            }
        }
        Surface::Toasts { now, actions } => {
            let mut at = 4000;
            for action in actions {
                update(
                    &mut state,
                    match action {
                        NoticeAction::Push { notice } => Msg::Notice {
                            notice: Notice::from_wire(notice).unwrap(),
                            now: at,
                        },
                        NoticeAction::Next { ref id } => Msg::Toast {
                            id,
                            action: ToastAction::Next,
                            now: at,
                        },
                        NoticeAction::Dismiss { ref id } => Msg::Toast {
                            id,
                            action: ToastAction::Dismiss,
                            now: at,
                        },
                        NoticeAction::Show { sid, at: time } => {
                            at = time.unwrap_or(at);
                            Msg::ShowNotices { sid, now: at }
                        }
                    },
                );
            }
            let transcript = Rect::new(area.x, area.y + 2, area.width, area.height - 2);
            for card in toasts::cards(
                state.notifications.pager(Lane::Global, now),
                state.notifications.pager(Lane::Session, now),
                area,
                transcript,
            )
            .iter()
            .flatten()
            {
                toasts::paint(card, buffer, palette);
            }
        }
        Surface::Card {
            team_id,
            agents,
            leader,
            clock,
            now,
            expanded,
        } => {
            let card = agent_team::card::Card::from_turn(
                &team_id,
                &agents,
                leader.as_ref(),
                clock.as_ref(),
                expanded,
            )
            .unwrap();
            let bg = palette.color("terminal-bg").unwrap();
            agent_team::card::render(area, buffer, &card, now, bg, palette);
        }
        Surface::Speaker {
            agent_name,
            request_kind,
            council,
            role,
            status,
        } => {
            let thread = council.and_then(|v| v["thread_id"].as_u64());
            agent_team::render_speaker(
                area,
                buffer,
                &Speaker {
                    name: &agent_name,
                    request_kind: request_kind.as_deref(),
                    thread,
                    assistant: role == "assistant",
                    queued: status.as_deref() == Some("queued"),
                },
                palette,
            );
        }
    }
}

fn golden_dir() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("../../golden")
}

#[test]
fn clojure_agent_team_grids_match() {
    let golden = golden_dir();
    let mut matched = 0;
    let mut total = 0;
    let mut failures = Vec::new();
    let mut paths: Vec<_> = fs::read_dir(golden.join("agent_team"))
        .unwrap()
        .map(|e| e.unwrap().path())
        .collect();
    paths.sort();
    for path in paths {
        if path.extension().is_none_or(|x| x != "json") {
            continue;
        }
        if let Ok(filter) = std::env::var("VIS_AGENT_TEAM_GRID")
            && !path
                .file_name()
                .unwrap()
                .to_string_lossy()
                .contains(&filter)
        {
            continue;
        }
        let expected: Frame = serde_json::from_slice(&fs::read(&path).unwrap()).unwrap();
        let source = golden.parent().unwrap().join(expected.source.input);
        let input: Scenario = serde_json::from_slice(&fs::read(&source).unwrap())
            .unwrap_or_else(|e| panic!("{}: {e}", source.display()));
        let mut term = Terminal::new(TestBackend::new(input.cols, input.rows)).unwrap();
        let palette = GoldenPalette(expected.palette);
        let theme = Theme::by_id(&expected.theme).unwrap();
        for (role, c) in &palette.0 {
            assert_eq!(
                Palette::color(theme, role),
                Some(c.parse().unwrap()),
                "{role}"
            );
        }
        term.draw(|frame| render_scenario(input, frame.area(), frame.buffer_mut(), &palette))
            .unwrap();
        total += 1;
        let buffer = term.backend().buffer();
        let expected_grid: vis_tui_grid::Grid =
            serde_json::from_slice(&fs::read(&path).unwrap()).unwrap();
        let actual_grid = vis_tui_grid::Grid::from_buffer(buffer, &expected.theme);
        if vis_tui_grid::compare(&expected_grid, &actual_grid).is_empty() {
            vis_tui_grid::assert_grid(buffer, &path);
            matched += 1;
        } else {
            failures.push(path);
        }
    }
    eprintln!("Agent team grids: {matched}/{total}");
    assert!(total > 0);
    if let Some(path) = failures.first() {
        eprintln!(
            "{} grids differ: {:?}",
            failures.len(),
            failures
                .iter()
                .take(20)
                .map(|p| p.file_name().unwrap())
                .collect::<Vec<_>>()
        );
        let expected: Frame = serde_json::from_slice(&fs::read(path).unwrap()).unwrap();
        let input: Scenario = serde_json::from_slice(
            &fs::read(golden.parent().unwrap().join(expected.source.input)).unwrap(),
        )
        .unwrap();
        let mut term = Terminal::new(TestBackend::new(input.cols, input.rows)).unwrap();
        let palette = GoldenPalette(expected.palette);
        term.draw(|frame| render_scenario(input, frame.area(), frame.buffer_mut(), &palette))
            .unwrap();
        vis_tui_grid::assert_grid(term.backend().buffer(), path);
    }
}

fn task(n: usize) -> background::Task {
    background::Task {
        id: format!("t{n}"),
        name: format!("t{n} bash"),
        started_at: Some(n as i64 * 1000),
        ..Default::default()
    }
}

#[test]
fn background_holds_ended_rows_and_dispatches_only_stoppable_tasks() {
    let mut dock = Background {
        sid: SID.into(),
        rows: vec![task(1), task(2)],
        ..Default::default()
    };
    let mut popup = background::Popover::default();
    let chords = Chords::default();
    popup.show(false);
    popup.reconcile(&dock, 10_000, 110);
    let geometry = popup.measure(110, 28).unwrap();
    popup.input(Input::Down, &dock, Some(geometry), &chords);
    assert_eq!(popup.selected.as_deref(), Some("t1"));
    dock.rows = vec![task(2), task(3)];
    popup.reconcile(&dock, 11_000, 110);
    assert_eq!(
        popup
            .held
            .iter()
            .map(|h| h.row.id.as_str())
            .collect::<Vec<_>>(),
        ["t3", "t2", "t1"]
    );
    assert_eq!(popup.held[2].ended_at, Some(11_000));
    assert_eq!(popup.selected.as_deref(), Some("t1"));
    let geometry = popup.measure(110, 28);
    assert!(
        popup
            .input(Input::Stop, &dock, geometry, &chords)
            .is_empty()
    );
    assert_eq!(
        popup.input(Input::Open, &dock, geometry, &chords),
        [Effect::OpenTaskLog {
            sid: SID.into(),
            row: Box::new(task(1))
        }]
    );
    assert!(!popup.open);
}

#[test]
fn background_confirms_stop_all_and_keeps_right_bottom_and_selection() {
    let mut dock = Background {
        sid: SID.into(),
        rows: (0..40).map(task).collect(),
        agent_count: 2,
        ..Default::default()
    };
    let mut popup = background::Popover::default();
    let chords = Chords::default();
    popup.show(false);
    popup.reconcile(&dock, 100_000, 110);
    let geometry = popup.measure(110, 28).unwrap();
    assert_eq!(geometry.right, 108);
    assert_eq!(geometry.top + geometry.height - 1, 27);
    let frame = Rect::new(0, 0, 110, 30);
    popup.pin_frame(frame, 28);
    popup.pin_frame(frame, 25);
    assert_eq!(popup.measure_frame(frame, 25), Some(geometry));
    let resized = Rect::new(0, 0, 110, 27);
    popup.pin_frame(resized, 25);
    assert_eq!(popup.measure_frame(resized, 23), popup.measure(110, 25));
    popup.input(Input::Up, &dock, Some(geometry), &chords);
    let geometry = popup.measure(110, 28).unwrap();
    assert_eq!(geometry.first + geometry.count - 1, 39);
    assert!(
        popup
            .input(Input::StopAll, &dock, Some(geometry), &chords)
            .is_empty()
    );
    assert!(popup.confirm);
    assert_eq!(dock.stop_scope(), "Stop 40 tasks and 2 agents?");
    assert_eq!(
        popup.input(Input::Open, &dock, Some(geometry), &chords),
        [Effect::StopAll { sid: SID.into() }]
    );
    dock.rows.clear();
    popup.reconcile(&dock, 100_500, 110);
    assert!(popup.measure(110, 28).unwrap().stop_all);
    assert!(popup.measure(39, 28).is_none());
}

#[test]
fn background_opens_live_view_or_task_output_and_selects_on_pointer() {
    let mut dock = Background {
        sid: SID.into(),
        rows: vec![task(1), task(2)],
        ..Default::default()
    };
    dock.rows[0].view_ids.push("v1".into());
    dock.live_view_ids.insert("v1".into());
    let mut popup = background::Popover::default();
    let chords = Chords::default();
    popup.show(false);
    popup.reconcile(&dock, 10000, 110);
    let g = popup.measure(110, 28).unwrap();
    assert_eq!(
        popup.input(
            Input::Press {
                x: g.right - 10,
                y: g.top + 4
            },
            &dock,
            Some(g),
            &chords
        ),
        [Effect::CancelTask {
            sid: SID.into(),
            id: "t1".into()
        }]
    );
    dock.pending.insert("t1".into());
    let geom = popup.measure(110, 28);
    assert!(popup.input(Input::Stop, &dock, geom, &chords).is_empty());
    assert_eq!(
        popup.input(Input::Open, &dock, geom, &chords),
        [Effect::OpenView { id: "v1".into() }]
    );
}

fn notice(id: &str, owner: Option<&str>, ttl: Option<i64>) -> Notice {
    Notice {
        id: id.into(),
        text: id.into(),
        session_id: owner.map(str::to_owned),
        ttl_ms: ttl,
        ..Default::default()
    }
}

#[test]
fn notices_page_wrap_replace_prune_and_pause_off_screen() {
    let mut store = Notifications::default();
    store.push(notice("g1", None, None), 0);
    store.push(notice("a1", Some("a"), Some(4000)), 0);
    store.push(notice("a2", Some("a"), Some(4000)), 0);
    store.push(notice("b1", Some("b"), Some(4000)), 0);
    store.show(Some("a".into()), 1000);
    assert_eq!(store.pager(Lane::Global, 1300).unwrap().notice.id, "g1");
    assert_eq!(
        store.pager(Lane::Session, 1300).unwrap().remaining_ms,
        Some(3700)
    );
    assert_eq!(store.page("a2", -1, 1300), Some(1));
    store.show(Some("a".into()), 1300);
    assert_eq!(store.pager(Lane::Session, 1400).unwrap().notice.id, "a1");
    store.show(Some("b".into()), 1400);
    assert_eq!(store.pager(Lane::Session, 3000).unwrap().notice.id, "b1");
    store.show(Some("a".into()), 3400);
    let page = store.pager(Lane::Session, 3500).unwrap();
    assert_eq!(
        (page.notice.id.as_str(), page.remaining_ms),
        ("a1", Some(3800))
    );
    store.push(notice("a2", Some("a"), None), 3600);
    let page = store.pager(Lane::Session, 3600).unwrap();
    assert_eq!((page.index, page.total, page.remaining_ms), (0, 2, None));
    assert!(store.dismiss("a2", 3600));
    assert!(!store.dismiss("a2", 3600));
    store.show(Some("a".into()), 3600);
    store.tick(7500);
    assert!(store.pager(Lane::Session, 7500).is_none());
    assert_eq!(store.pager(Lane::Global, 7500).unwrap().notice.id, "g1");
    for i in 0..21 {
        store.push(notice(&i.to_string(), None, None), 8000);
    }
    assert_eq!(store.pager(Lane::Global, 8000).unwrap().total, 20);
    store.clear();
    assert!(store.pager(Lane::Global, 8000).is_none());
}

#[test]
fn toast_links_wrap_keep_targets_and_leave_other_cells_to_transcript() {
    let text = "~/Downloads/Vis Artifacts/release-plan-for-the-acme-widgets-rollout-0f3f2a1e.html";
    let notice = Notice::from_wire(serde_json::json!({"id":"n", "text":text, "title":"Exported as HTML", "links":[{"text":text,"path":"/tmp/artifact"}]})).unwrap();
    let page = agent_team::notifications::Page {
        notice: &notice,
        index: 0,
        total: 3,
        remaining_ms: Some(2000),
    };
    assert!(toasts::layout(page, Rect::new(0, 0, 27, 24)).is_none());
    let card = toasts::layout(page, Rect::new(2, 3, 44, 20)).unwrap();
    let hits = card.hit_regions();
    assert_eq!(hits[0].action, ToastAction::Dismiss);
    assert_eq!(hits[1].action, ToastAction::Next);
    assert_eq!(hits[1].bounds.y, card.bounds.bottom() - 2);
    assert_eq!(hits.len() - 2, card.lines.len());
    assert!(
        hits[2..]
            .iter()
            .all(|hit| hit.action == ToastAction::Link(LinkTarget::Path("/tmp/artifact".into())))
    );
    assert!(
        !hits
            .iter()
            .any(|h| h.bounds.contains((card.bounds.x, card.bounds.y).into()))
    );
}

#[test]
fn pending_agent_has_reason_but_no_open_action_and_clock_never_runs_backward() {
    let agents: Vec<Agent> = serde_json::from_value(serde_json::json!([
        {"id":"a1","status":"completed","session_id":"s1","parent_id":"lead","team_id":"t"},
        {"id":"a2","status":"running","session_id":"s2","parent_id":"lead","team_id":"t", "busy_since":10000,"worked_ms":5000},
        {"id":"a3","status":"waiting","session_id":"s3","parent_id":"lead","team_id":"t","after":["a1","a2"],"role":"verify"}
    ])).unwrap();
    let rows = model::dock_rows(&agents, Some("t"));
    assert_eq!(rows[1].time(8000, false), "5s");
    assert_eq!(rows[2].note, "waiting for a2");
    assert_eq!(rows[2].session_to_open(), None);
    assert_eq!(
        model::wait_line("s3", &agents).as_deref(),
        Some("Waiting for a2")
    );
    assert_eq!(
        model::breadcrumb("s3", &agents).unwrap().text,
        "LEADER > VERIFY · #3"
    );
    assert_eq!(
        model::observation_label(false, true, true, &agents),
        "Agents stale"
    );
    let mut state = AgentTeamState::default();
    assert!(
        update(
            &mut state,
            Msg::OpenAgent {
                agents: &agents,
                turn: Some("t"),
                digit: 3
            }
        )
        .is_empty()
    );
    assert!(
        update(
            &mut state,
            Msg::OpenAgent {
                agents: &agents,
                turn: None,
                digit: 0
            }
        )
        .is_empty()
    );
    assert_eq!(
        update(
            &mut state,
            Msg::OpenAgent {
                agents: &agents,
                turn: Some("t"),
                digit: 2
            }
        ),
        [Effect::OpenSession { id: "s2".into() }]
    );
}

#[test]
fn shared_width_matches_lanterna_on_team_symbols() {
    let path = golden_dir().join("agent_team/inputs/widths.json");
    let values: BTreeMap<String, usize> = serde_json::from_slice(&fs::read(path).unwrap()).unwrap();
    for (text, expected) in values {
        assert_eq!(vis_tui_width::width(&text), expected, "{text}");
    }
}

#[test]
fn team_picker_keeps_turn_groups_actions_and_no_child_for_unstarted_tasks() {
    use agent_team::details::{Choice, choose, picker};
    let agents: Vec<Agent> = serde_json::from_value(serde_json::json!([
        {"team_id":"old","status":"completed","session_id":"old-1","title":"Old agent","created_at":100},
        {"team_id":"new","status":"running","session_id":"new-1","role":"implement","title":"Fix parser","created_at":200},
        {"team_id":"new","status":"waiting","session_id":"new-2","role":"verify","title":"Check parser","created_at":300}
    ])).unwrap();
    let p = picker(&agents, Some("parent"), true, false, 120, 1000);
    assert_eq!(p.title, "Agents");
    assert_eq!(p.entries[0].label, "Turn · 2 agents");
    assert_eq!(choose(&p.entries, 0), Some(&Choice::Child("new-1".into())));
    assert_eq!(p.entries[1].search, "IMPLEMENT Fix parser");
    assert_eq!(choose(&p.entries, 2), None);
    assert_eq!(p.entries[3].label, "Turn · 1 agent");
    assert_eq!(choose(&p.entries, 5), Some(&Choice::Refresh));
    assert_eq!(
        choose(&p.entries, 6),
        Some(&Choice::Parent("parent".into()))
    );
    assert_eq!(
        picker(&agents, None, false, false, 42, 0).title,
        "Agents · Disabled"
    );
    assert_eq!(
        picker(&agents, None, true, true, 42, 0).title,
        "Agents · Loading…"
    );
}
