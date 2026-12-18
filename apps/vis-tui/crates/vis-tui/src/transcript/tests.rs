use crate::workspace;

use crate::render_check;

use super::*;
#[path = "../../tests/support/activity_fixture.rs"]
mod activity_fixture;
use activity_fixture::gallery_body;
use ratatui::{Terminal, backend::TestBackend};
use serde_json::json;
use std::{
    fs,
    path::{Path, PathBuf},
};
use vis_tui_theme::Theme;

fn path(rel: &str) -> PathBuf {
    workspace::current_workspace().unwrap().join(rel)
}
fn read_value(file: &Path) -> Value {
    serde_json::from_slice(&fs::read(file).unwrap()).unwrap()
}

fn gallery_fixture(name: &str) -> Value {
    read_value(&path(&format!("contract/fixtures/{name}.json")))
}

fn check_gallery(ids: &[&str], family: &str) {
    let gallery = path("apps/vis-tui/fixtures/gallery");
    let fixture = match family {
        "shell" => Some(gallery_fixture("activity-shell")),
        "cancelled" => Some(gallery_fixture("activity-cancelled")),
        _ => None,
    };
    for theme in vis_tui_theme::Theme::all() {
        for id in ids {
            let (cols, rows, expected): (u16, u16, &[&str]) = match *id {
                // The left gutter makes one more source line wrap at 100 columns.
                "shell-closed" => (100, 27, &["1 running", "+14 more"]),
                "shell-open" => (100, 95, &["1 running", "CODE ▾"]),
                "cancelled-closed" => (100, 15, &["3 cancelled", "+3 more"]),
                "cancelled-open" => (100, 19, &["3 cancelled", "CODE ▾"]),
                "nesting-clear" | "nesting-finding" => {
                    (80, 20, &["1 observation", "check_nesting"])
                }
                "component-find" => (120, 9, &["0/0", "abc", "✕"]),
                "component-jump-bottom" => (160, 34, &["↓ latest"]),
                _ => panic!("Unknown gallery case: {id}"),
            };
            let own_input;
            let input = if let Some(value) = fixture.as_ref() {
                value
            } else {
                own_input = read_value(&gallery.join("inputs").join(format!("{id}.json")));
                &own_input
            };
            let mut terminal = Terminal::new(TestBackend::new(cols, rows)).unwrap();
            terminal
                .draw(|frame| {
                    let a = frame.area();
                    let b = frame.buffer_mut();
                    match family {
                        "find" => {
                            render_bar(
                                Rect::new(
                                    0,
                                    input["text_top"].as_u64().unwrap() as u16,
                                    a.width,
                                    3,
                                ),
                                b,
                                &Find {
                                    active: true,
                                    query: text(&input["search"], "query").into(),
                                    ..Find::default()
                                },
                                theme,
                            );
                        }
                        "latest" => render_latest(
                            Rect::new(
                                input["column"].as_u64().unwrap() as u16,
                                input["row"].as_u64().unwrap() as u16,
                                vis_tui_text::width(text(input, "label")) as u16,
                                1,
                            ),
                            b,
                            text(input, "label"),
                            theme,
                        ),
                        _ => gallery_body(family, id, input, a, b, theme),
                    }
                })
                .unwrap();
            render_check::assert_text(terminal.backend().buffer(), id, expected);
        }
    }
}

#[test]
fn transcript_gallery_shows_activity_and_navigation_controls() {
    for (family, ids) in [
        ("shell", &["shell-closed", "shell-open"][..]),
        ("cancelled", &["cancelled-closed", "cancelled-open"][..]),
        ("nesting", &["nesting-clear", "nesting-finding"][..]),
        ("find", &["component-find"][..]),
        ("latest", &["component-jump-bottom"][..]),
    ] {
        check_gallery(ids, family);
    }
}

// User report: a row without a presentation showed its verb alone, without the
// path it read. It shows `verb · object`, as Companion does.
#[test]
fn a_plain_row_shows_its_verb_and_object() {
    let row = json!({"id":"r1","sequence":1,"operation":"cat","presenter":"generic",
        "signal":"observation","state":"succeeded","summary":"src/queue.rs","resources":[],
        "evidence":[],"fallback":{"headline":"Read","object":"src/queue.rs"}});
    let mut bubble = Bubble::assistant("plain", "");
    bubble.iterations = vec![
        json!({"forms":[{"code":"show('src/queue.rs')","duration_ms":3,
        "activity":{"state":"succeeded","rows":[row]}}]}),
    ];
    let mut folds = Disclosure::default();
    folds.set_all(true);
    let lines: Vec<String> = bubble::layout(&bubble, 80, &folds, false, false)
        .iter()
        .map(Row::text)
        .collect();
    assert!(
        lines.iter().any(|l| l.contains("Read · src/queue.rs")),
        "{lines:#?}"
    );
}

// User report: ten reads in one group showed `1: Read` .. `10: Read` without their paths.
#[test]
fn a_group_of_plain_reads_keeps_each_path() {
    let read = |n: u64, path: &str| {
        json!({"id":format!("r{n}"),"sequence":n,"operation":"cat","presenter":"generic",
            "signal":"observation","state":"succeeded","summary":path,"resources":[],
            "evidence":[],"fallback":{"headline":"Read","object":path}})
    };
    let mut bubble = Bubble::assistant("reads", "");
    bubble.iterations = vec![json!({"forms":[{"code":"show()","duration_ms":3,
        "activity":{"state":"succeeded","rows":[read(1, "src/a.rs"), read(2, "src/b.rs")]}}]})];
    let mut folds = Disclosure::default();
    folds.set_all(true);
    let lines: Vec<String> = bubble::layout(&bubble, 80, &folds, false, false)
        .iter()
        .map(Row::text)
        .collect();
    for path in ["src/a.rs", "src/b.rs"] {
        assert!(
            lines.iter().any(|l| l.contains(&format!("Read · {path}"))),
            "{lines:#?}"
        );
    }
}

// User report: marks beside commands (passed, failed, running, no exit) were noise.
#[test]
fn a_command_draws_no_mark() {
    let input = gallery_fixture("activity-shell");
    let mut terminal = Terminal::new(TestBackend::new(100, 95)).unwrap();
    let theme = Theme::by_id("blockether-dark").unwrap();
    terminal
        .draw(|frame| {
            let area = frame.area();
            gallery_body(
                "shell",
                "shell-open",
                &input,
                area,
                frame.buffer_mut(),
                theme,
            );
        })
        .unwrap();
    let buffer = terminal.backend().buffer();
    let screen: String = buffer.content().iter().map(|cell| cell.symbol()).collect();
    for mark in ['✓', '✗', '◌', '◉'] {
        assert!(!screen.contains(mark), "a command drew {mark}");
    }
}

// User report: a finished `rg` with no match (exit 1) still drew a grey mark.
#[test]
fn an_ended_command_without_a_verdict_draws_no_mark() {
    let mut input = json!([gallery_fixture("activity-shell")[3].clone()]);
    let presentation = input[0]["projection"]["rows"][0]["presentation"]
        .as_object_mut()
        .unwrap();
    presentation.remove("verdict");
    presentation.remove("outcome");
    let mut terminal = Terminal::new(TestBackend::new(100, 30)).unwrap();
    let theme = Theme::by_id("blockether-dark").unwrap();
    terminal
        .draw(|frame| {
            let area = frame.area();
            gallery_body(
                "shell",
                "shell-open",
                &input,
                area,
                frame.buffer_mut(),
                theme,
            );
        })
        .unwrap();
    let screen: String = terminal
        .backend()
        .buffer()
        .content()
        .iter()
        .map(|cell| cell.symbol())
        .collect();
    assert!(
        !screen.contains('◌') && !screen.contains('✗'),
        "an ended command drew a mark"
    );
}

#[test]
fn shell_can_place_its_own_latest_control() {
    let area = Rect::new(0, 0, 50, 5);
    let mut state = TranscriptState::default();
    update(
        &mut state,
        TranscriptMsg::Resize {
            columns: area.width.into(),
            rows: area.height.into(),
            answer_band: false,
        },
    );
    update(
        &mut state,
        TranscriptMsg::Replace {
            bubbles: (0..3)
                .map(|i| Bubble::assistant(format!("t{i}"), "A short answer."))
                .collect(),
            has_older: false,
        },
    );
    assert_eq!(state.remaining_message_count(), None);
    update(&mut state, TranscriptMsg::ScrollTo(0));
    let first_end = state.lines.start(1).unwrap();
    assert!(first_end < 5 && state.lines.start(2).unwrap() > 5);
    assert_eq!(state.remaining_message_count(), Some(2));
    assert_eq!(state.lines.remaining_bubbles(first_end), 2);
    assert!(
        hits(area, &state)
            .iter()
            .any(|hit| hit.target == Target::Latest)
    );
    assert!(
        !body_hits(area, &state)
            .iter()
            .any(|hit| hit.target == Target::Latest)
    );
    let theme = vis_tui_theme::Theme::all().next().unwrap();
    let mut local = Buffer::empty(area);
    let mut shell = Buffer::empty(area);
    render(area, &mut local, &state, theme);
    render_body(area, &mut shell, &state, theme);
    let symbol_row = |buf: &Buffer| {
        (0..area.width)
            .map(|x| buf[(x, area.height - 1)].symbol())
            .collect::<String>()
    };
    assert!(symbol_row(&local).contains("↓ latest"));
    assert!(!symbol_row(&shell).contains("↓ latest"));
    update(&mut state, TranscriptMsg::Latest);
    assert_eq!(state.remaining_message_count(), None);
}

#[test]
fn turn_projection_renders_canonical_content_and_ignores_private_reasoning() {
    let turn = json!({"turn_id":"t1","status":"done","position":7,"request":"read this", "content":[
        {"type":"reasoning","text":"not visible"},{"type":"speech","text":"not visible"},
        {"type":"prose","markdown":"real **answer**"},{"type":"visual","markdown":"A picture"}]});
    let bubbles = Bubble::from_turn(&turn, "s1");
    assert_eq!(bubbles[0].id, "t1:user");
    assert_eq!(bubbles[1].text, "real **answer**\n\nA picture");
    assert_eq!(bubbles[1].position, Some(7));
}

#[test]
fn page_up_reads_before_and_next_page_honors_the_old_viewport() {
    let mut state = TranscriptState::default();
    update(
        &mut state,
        TranscriptMsg::Resize {
            columns: 50,
            rows: 8,
            answer_band: false,
        },
    );
    update(
        &mut state,
        TranscriptMsg::Replace {
            bubbles: vec![Bubble::user("second:user", "read this")],
            has_older: true,
        },
    );
    assert_eq!(
        update(&mut state, TranscriptMsg::ScrollUp(4)),
        vec![Effect::ReadBefore {
            first: "second".into()
        }]
    );
    assert!(update(&mut state, TranscriptMsg::Top).is_empty());
    assert!(
        update(
            &mut state,
            TranscriptMsg::Prepend {
                bubbles: vec![Bubble::assistant("first", "something")],
                has_older: false
            }
        )
        .is_empty()
    );
    assert_eq!(state.scroll.displayed(state.bottom()), 0);
    assert_eq!(state.messages()[1].id, "second:user");
}

#[test]
fn find_checks_case_and_links_keep_their_user_origin() {
    let mut state = TranscriptState::default();
    update(
        &mut state,
        TranscriptMsg::Resize {
            columns: 50,
            rows: 15,
            answer_band: false,
        },
    );
    update(
        &mut state,
        TranscriptMsg::Replace {
            bubbles: vec![
                Bubble::user("u", "Read [here](https://example.test/)"),
                Bubble::assistant("a", "read this"),
            ],
            has_older: false,
        },
    );
    update(&mut state, TranscriptMsg::OpenFind);
    update(&mut state, TranscriptMsg::FindQuery("Read".into()));
    assert_eq!(state.find.total, 2);
    update(&mut state, TranscriptMsg::Find(FindAction::Case));
    assert_eq!(state.find.total, 1);
    assert!(hits(Rect::new(0, 0, 50, 15), &state).iter().any(
        |h| matches!(&h.target, Target::Link {url,user:true} if url=="https://example.test/")
    ));
}

fn ticker_fixture(fixture: &Value) -> status::LiveProgress {
    use crate::state::{
        Turn, TurnStatus,
        ingress::{self, EventAction, IterationDelta},
        iteration::{Chunk, IterationEntry},
    };
    let mut turn = Turn::from_wire(
        &json!({"started_at":fixture["turn_start_ms"]}),
        TurnStatus::Running,
    );
    if fixture["wire"].is_object() {
        let mut raw = fixture["wire"].clone();
        raw["type"] = json!("turn.progress");
        let received = fixture["received_ms"].as_u64().unwrap();
        let EventAction::Activity {
            delta: IterationDelta::Chunk(Chunk::Progress(progress)),
            ..
        } = ingress::decode(raw, received).action
        else {
            panic!("expected a progress marker: {fixture}");
        };
        turn.trace.push(IterationEntry {
            progress: Some(progress),
            ..Default::default()
        });
    }
    status::LiveProgress::turn(&turn, "Vis", false)
}

#[test]
fn bubble_render_keeps_speakers_and_content_visible() {
    let root = path("apps/vis-tui/fixtures/transcript/inputs");
    // One narrow input of each bubble family.
    let mut names: Vec<String> = fs::read_dir(&root)
        .unwrap()
        .map(|entry| entry.unwrap().path())
        .filter_map(|path| path.file_stem()?.to_str().map(str::to_owned))
        .filter(|name| {
            name.ends_with("-36")
                && ["block", "code", "council", "error", "link", "traceerror"]
                    .contains(&name.split('-').next().unwrap_or_default())
        })
        .collect();
    names.sort();
    assert_eq!(names.len(), 36);
    for name in &names {
        let input = read_value(&root.join(format!("{name}.json")));
        let family = name.split('-').next().unwrap();
        let cols = input["width"].as_u64().unwrap() as usize;
        let rich = super::rich::layout(&input["block"], cols, &Default::default());
        let rows = rich.as_ref().map_or(35, Vec::len);
        for theme in Theme::all() {
            let mut terminal =
                Terminal::new(TestBackend::new(cols as u16 + 4, rows as u16)).unwrap();
            let mut bubble = if text(&input, "role") == "user" {
                Bubble::user(text(&input, "id"), text(&input, "text"))
            } else {
                Bubble::assistant(text(&input, "id"), text(&input, "text"))
            };
            bubble.request_kind = text(&input, "request_kind").to_owned();
            bubble.council = input["council"].clone();
            let steps = list(&input, "iterations");
            bubble.iterations = if family == "traceerror" {
                crate::state::iteration::resume(steps, false)
                    .iter()
                    .map(super::projection::iteration)
                    .collect()
            } else {
                steps.to_vec()
            };
            if let Some(content) = input["content"].as_array() {
                bubble.text = markdown_content(content);
                bubble.error = super::model::turn_error(content, None);
            }
            let now = input["ticker"]["now_ms"].as_u64().unwrap_or_default();
            if input["ticker"].is_object() {
                bubble.status = "running".to_owned();
                bubble.progress = Some(std::sync::Arc::new(ticker_fixture(&input["ticker"])));
            }
            let mut folds = Disclosure::default();
            if input["open"] == true {
                folds.set_all(true);
            } else if input["open"] == false {
                folds.set_all(false);
            } else if input["digest_open"] == true {
                folds.set(format!("{}:1:digest", bubble.id), true);
            }
            let answer_band = theme.color("answer-bg") != theme.color("terminal-bg");
            terminal
                .draw(|frame| {
                    let a = frame.area();
                    let b = frame.buffer_mut();
                    let mut p = Painter::new(a, b, theme);
                    for y in 0..usize::from(a.height) {
                        p.fill(0, y, usize::from(a.width), PAPER);
                    }
                    if let Some(rows) = &rich {
                        for (i, row) in rows.iter().enumerate() {
                            Painter::new(a, b, theme).fill(
                                0,
                                i,
                                2,
                                vis_tui_text::Style::new("code-block-fg", "code-block-bg"),
                            );
                            row.render(Rect::new(2, i as u16, cols as u16, 1), b, theme);
                        }
                    } else {
                        let rows = bubble::layout(&bubble, cols, &folds, answer_band, false);
                        for (i, row) in rows.iter().enumerate() {
                            p.row_at_time(0, i + 1, row, now);
                        }
                    }
                })
                .unwrap();
            let expected: &[&str] = match family {
                "link" => &["You"],
                "council" => &["Vis", "anti"],
                "block" | "result" => &["Vis", "CODE"],
                "code" => &["Vis", "abab"],
                "receipt" => &["Vis", "ACTIVITY"],
                "error" if name.starts_with("error-provider-") => &["Vis", "Provider rate-limited"],
                "error" => &["Vis", "failed"],
                "traceerror" if name.starts_with("traceerror-provider-") => {
                    &["Vis", "provider connection closed"]
                }
                "traceerror" if name.starts_with("traceerror-repeated-") => &["Vis", "ERROR x 11"],
                "traceerror" => &["Vis", "terminal"],
                "ticker" => &["Vis is"],
                "rich" => match name.rsplit_once('-').unwrap().0 {
                    "rich-badges" => &["needs postgres"],
                    "rich-compare" => &["expected", "actual"],
                    "rich-marked" => &["read-manifest"],
                    "rich-stacked" => &["second argument"],
                    "rich-steps" => &["Compile", "Run"],
                    "rich-tally" => &["41 passed"],
                    "rich-wrapped" => &["one", "last"],
                    _ => panic!("Unknown rich content: {name}"),
                },
                _ => panic!("Unknown transcript case: {name}"),
            };
            let buffer = terminal.backend().buffer();
            render_check::assert_text(buffer, name, expected);
            if name == "council-closed-36"
                && matches!(
                    theme.name.as_str(),
                    "vis-dark" | "blockether-dark" | "solarized-dark" | "tokyonight-night"
                )
            {
                let rows = render_check::rows(buffer);
                let text: Vec<_> = rows
                    .iter()
                    .map(|row| row.trim_end())
                    .filter(|row| !row.is_empty())
                    .collect();
                assert_eq!(text.len(), 2, "{}: {text:?}", theme.name);
                assert!(
                    text[0].contains("Vis in reply to  anti"),
                    "{}: {text:?}",
                    theme.name
                );
            }
        }
    }
}

#[test]
fn council_message_shows_as_a_sender_chip_on_the_reply() {
    let council = json!({"content": "Fix the parser.\nThen run the tests.", "entry_id": 7,
        "author_title": "anti", "author_session_id": "anti-session"});
    let mut request = Bubble::user("task", "Fix the parser.\nThen run the tests.");
    request.request_kind = "council".to_owned();
    request.council = council.clone();
    assert!(bubble::layout(&request, 40, &Disclosure::default(), false, false).is_empty());

    let mut reply = Bubble::assistant("task", "On it.");
    reply.request_kind = "council".to_owned();
    reply.council = council;
    let mut folds = Disclosure::default();
    let rows = bubble::layout(&reply, 40, &folds, false, false);
    let text: String = rows.iter().map(|row| row.text()).collect();
    assert!(text.contains("Vis in reply to  anti"), "{text}");
    assert!(!text.contains("Then run the tests."), "{text}");
    let chip = rows[0].hits.iter().find_map(|(_, _, hit)| match hit {
        Target::Toggle(key) => Some(key.clone()),
        _ => None,
    });
    assert_eq!(chip.as_deref(), Some("task:council"));

    folds.set("task:council", true);
    let rows = bubble::layout(&reply, 40, &folds, false, false);
    let text: String = rows.iter().map(|row| row.text()).collect();
    assert!(text.contains("Then run the tests."), "{text}");
    assert!(text.contains(" Open anti"), "{text}");
    assert!(
        rows.iter()
            .flat_map(|row| &row.hits)
            .any(|(_, _, hit)| hit == &Target::OpenCouncil("anti-session".into()))
    );
}

// User request 2026-12-12: a hover on any chip shows its panel; a press pins it.
#[test]
fn hovered_chip_peeks_until_the_pointer_leaves_its_bubble() {
    let area = Rect::new(0, 0, 60, 30);
    let mut reply = Bubble::assistant("task", "On it.");
    reply.request_kind = "council".to_owned();
    reply.council = json!({"content": "Fix the parser.", "entry_id": 7,
        "author_title": "anti", "author_session_id": "anti-session"});
    let mut state = TranscriptState::default();
    update(
        &mut state,
        TranscriptMsg::Resize {
            columns: 60,
            rows: 30,
            answer_band: false,
        },
    );
    update(
        &mut state,
        TranscriptMsg::Replace {
            bubbles: vec![reply, Bubble::assistant("next", "Later answer.")],
            has_older: false,
        },
    );
    update(&mut state, TranscriptMsg::ScrollTo(0));
    let at = |state: &TranscriptState, target: &Target| {
        body_hits(area, state)
            .into_iter()
            .find(|hit| &hit.target == target)
            .map(|hit| state.document_point(area, Position::new(hit.bounds.x, hit.bounds.y)))
    };
    let open = Target::OpenCouncil("anti-session".into());
    let chip = at(&state, &Target::Toggle("task:council".into())).unwrap();
    assert!(at(&state, &open).is_none());

    update(&mut state, TranscriptMsg::Hover(chip));
    let button = at(&state, &open).expect("hover opens the chip");
    update(&mut state, TranscriptMsg::Hover(button));
    assert!(
        at(&state, &open).is_some(),
        "the panel stays under the pointer"
    );
    let next = state.lines.start(1).unwrap();
    update(
        &mut state,
        TranscriptMsg::Hover(Point { row: next, col: 0 }),
    );
    assert!(
        at(&state, &open).is_none(),
        "leaving the bubble closes the peek"
    );

    update(&mut state, TranscriptMsg::Hover(chip));
    update(
        &mut state,
        TranscriptMsg::Activate(Target::Toggle("task:council".into())),
    );
    update(
        &mut state,
        TranscriptMsg::Hover(Point { row: next, col: 0 }),
    );
    assert!(at(&state, &open).is_some(), "a press pins the peek");
}

fn session(id: &str) -> SessionState {
    SessionState::new(Session {
        id: id.into(),
        channel: Some("tui".into()),
        title: None,
        agent_name: "Helper".into(),
        turn_count: 0,
        status: "idle".into(),
        live: false,
        modified_at: None,
        created_at: None,
        favorite_rank: None,
        runtime_id: None,
    })
}

#[test]
fn live_and_retained_forms_keep_emission_order_and_show_silent_code() {
    use crate::state::iteration::{Chunk, Trace, resume};

    let sources = ["(f0)", "(f1-silent)", "(f2)"];
    let form = |index: usize| {
        json!({"src": sources[index], "stdout": format!("r{index}"),
               "silent": index == 1, "duration_ms": 1})
    };
    let mut trace = Trace::default();
    for index in [2, 0, 1] {
        trace.apply(
            1,
            Chunk::FormResult {
                index,
                data: form(index),
            },
        );
    }
    let restored = resume(&[json!({"forms": [form(0), form(1), form(2)]})], false);
    for steps in [trace.entries(), restored] {
        let entry = &steps[0];
        let codes: Vec<_> = entry
            .forms
            .iter()
            .filter_map(|f| f.code.as_deref())
            .collect();
        assert_eq!(codes, sources);
        assert!(entry.forms[1].silent);
        let mut bubble = Bubble::assistant("silent", "");
        bubble.iterations = vec![super::projection::iteration(entry)];
        let mut folds = Disclosure::default();
        folds.set_all(true);
        let body = bubble::layout(&bubble, 80, &folds, false, false)
            .iter()
            .map(Row::text)
            .collect::<Vec<_>>()
            .join("\n");
        let indices = sources.map(|code| body.find(code).unwrap());
        assert!(indices.windows(2).all(|pair| pair[0] < pair[1]));

        let mut single = entry.clone();
        single.forms = vec![entry.forms[1].clone()];
        bubble.iterations = vec![super::projection::iteration(&single)];
        assert!(
            bubble::layout(&bubble, 80, &folds, false, false)
                .iter()
                .map(Row::text)
                .any(|line| line.contains(sources[1]))
        );
    }
}

#[test]
fn sync_projects_retained_turns_and_never_rereads_before_a_page_finishes() {
    use crate::state::{Turn, TurnStatus};
    let mut session = session("s1");
    session.has_older = true;
    session.turns.push(Turn::from_wire(
        &json!({"turn_id":"t3", "position":3, "created_at":0,
        "request":"Read this", "model":"lab/example", "provider":"test", "input_tokens":11461,
        "input_cache_read_tokens":4096, "output_tokens":35, "tokens_per_second":12.5,
        "total_cost":0.007, "duration_ms":1250, "content":[{"type":"prose", "markdown":"Done."}]}),
        TurnStatus::Completed,
    ));
    let mut state = TranscriptState::default();
    update(
        &mut state,
        TranscriptMsg::Resize {
            columns: 70,
            rows: 4,
            answer_band: false,
        },
    );
    assert!(state.sync(&session).is_empty());
    let assistant = &state.messages()[1];
    assert_eq!(assistant.text, "Done.");
    assert_eq!(assistant.agent_name, "Helper");
    assert_eq!(assistant.time.as_deref(), Some("01/01/1970, 00:00:00"));
    assert_eq!(
        assistant.meta,
        "test/lab-example  ·  11.5k→35 (cached 4.1k)  ·  12.5 tok/s  ·  ~$0.0070  ·  1.3s"
    );
    assert_eq!(
        update(&mut state, TranscriptMsg::ScrollUp(100)),
        [Effect::ReadBefore { first: "t3".into() }]
    );
    assert!(state.sync(&session).is_empty());
    session.reading_older = true;
    assert!(state.sync(&session).is_empty());
    session.reading_older = false;
    session.turns.insert(
        0,
        Turn::from_wire(
            &json!({"turn_id":"t2", "position":2, "request":"Earlier\n\nand\n\nlonger"}),
            TurnStatus::Completed,
        ),
    );
    assert!(state.sync(&session).is_empty());
    assert_eq!(state.messages()[2].id, "t3:user");
    assert!(state.scroll.displayed(state.bottom()) > state.scroll.desired(state.bottom()));
}

#[test]
fn live_chunks_and_session_switch_use_the_typed_trace() {
    use crate::state::{ActiveTurn, Turn, TurnStatus, iteration::Chunk};
    let mut live = session("first");
    let mut turn = ActiveTurn {
        turn: Turn::from_wire(
            &json!({"turn_id":"t1", "request":"Show me"}),
            TurnStatus::Running,
        ),
        ..Default::default()
    };
    turn.trace.apply(1, Chunk::Content("Partial answer".into()));
    live.active_turn = Some(turn);
    let mut state = TranscriptState::default();
    update(
        &mut state,
        TranscriptMsg::Resize {
            columns: 70,
            rows: 15,
            answer_band: false,
        },
    );
    state.sync(&live);
    assert_eq!(
        state.messages()[1].iterations[0]["assistant_prose"],
        "Partial answer"
    );
    assert!(
        state
            .lines
            .search_rows(&state.messages)
            .any(|(_, _, row)| row.contains("Partial answer"))
    );
    update(&mut state, TranscriptMsg::OpenFind);
    update(&mut state, TranscriptMsg::FindQuery("Partial".into()));
    let area = Rect::new(0, 0, 70, 15);
    assert!(
        hits(area, &state)
            .iter()
            .any(|hit| hit.target == Target::Find(FindAction::Close))
    );
    state.sync(&session("second"));
    assert!(state.messages().is_empty());
    assert!(!state.find.active);
}

#[test]
fn activity_copy_matches_contract() {
    let cases = gallery_fixture("activity-copy");
    for case in cases.as_array().expect("Activity copy cases") {
        let actual = super::activity_copy::copy_text(list(&case["projection"], "rows"));
        assert_eq!(actual, text(case, "text"), "{}", text(case, "name"));
    }
}

#[test]
fn activity_page_replaces_a_window_but_not_a_newer_snapshot() {
    let id = "f77a5360-86b4-4e16-a3e2-ef89ae4e31e3";
    let rows = gallery_fixture("activity-reads")["rows"]
        .as_array()
        .unwrap()
        .clone();
    let page = |after, next_after, revision, row: &Value| {
        json!({
            "history": {"id": id, "after": after, "next_after": next_after, "revision": revision, "total": 2},
            "state": "succeeded", "counts": {"running": 0, "succeeded": 2, "failed": 0, "cancelled": 0},
            "rows": [row],
        })
    };
    let head = page(0, Some(1), 4, &rows[0]);
    let next = page(1, None, 4, &rows[1]);
    let mut bubble = Bubble::assistant("turn:one", "");
    bubble.iterations = vec![json!({"forms": [{"activity": head}]})];
    let mut state = TranscriptState::default();
    update(
        &mut state,
        TranscriptMsg::Resize {
            columns: 70,
            rows: 35,
            answer_band: false,
        },
    );
    let replace = |bubble| TranscriptMsg::Replace {
        bubbles: vec![bubble],
        has_older: false,
    };
    update(&mut state, replace(bubble.clone()));
    update(&mut state, TranscriptMsg::SetAll(true));
    let area = Rect::new(0, 0, 70, 35);
    let next_target = Target::ActivityPage {
        id: id.into(),
        after: 1,
        revision: Some(4),
    };
    assert!(
        hits(area, &state)
            .iter()
            .any(|hit| hit.target == next_target)
    );
    let activate = |target| TranscriptMsg::Activate(target);
    assert_eq!(
        update(&mut state, activate(next_target.clone())),
        [Effect::ReadActivity {
            id: id.into(),
            after: 1,
            revision: Some(4),
            query: None,
        }]
    );
    assert!(update(&mut state, activate(next_target.clone())).is_empty());
    state.fail_activity_page(id, 1, Some(4), None);
    assert_eq!(update(&mut state, activate(next_target)).len(), 1);
    assert!(!state.apply_activity_page(&page(1, None, 3, &rows[1]), None));
    assert!(state.apply_activity_page(&next, None));
    update(&mut state, replace(bubble.clone()));
    assert_eq!(
        state.messages()[0].iterations[0]["forms"][0]["activity"],
        next
    );
    assert!(hits(area, &state).iter().any(|hit| hit.target
        == Target::ActivityPage {
            id: id.into(),
            after: 0,
            revision: None
        }));
    let effects = update(
        &mut state,
        activate(Target::CopyActivity("turn:one:1:1".into())),
    );
    assert_eq!(
        effects,
        [Effect::ExportActivity {
            id: id.into(),
            revision: Some(4)
        }]
    );
    let newer = page(0, Some(1), 5, &rows[0]);
    bubble.iterations[0]["forms"][0]["activity"] = newer.clone();
    update(&mut state, replace(bubble));
    assert_eq!(
        state.messages()[0].iterations[0]["forms"][0]["activity"],
        newer
    );
    assert!(!state.apply_activity_page(&next, None));
}

#[test]
fn live_progress_is_not_selectable() {
    let mut bubble = Bubble::assistant("live", "");
    bubble.progress = Some(std::sync::Arc::default());
    bubble.iterations = vec![json!({"assistant_prose":"Working on it."})];
    let mut state = TranscriptState::default();
    update(
        &mut state,
        TranscriptMsg::Resize {
            columns: 96,
            rows: 10,
            answer_band: false,
        },
    );
    update(
        &mut state,
        TranscriptMsg::Replace {
            bubbles: vec![bubble],
            has_older: false,
        },
    );
    let row = (0..state.lines.len())
        .find(|&i| state.row_at(i).unwrap().spinner.is_some())
        .unwrap();
    update(&mut state, TranscriptMsg::OpenFind);
    update(&mut state, TranscriptMsg::FindQuery("⠋".into()));
    assert_eq!(state.find.total, 0);
    let point = Point { row, col: 0 };
    update(&mut state, TranscriptMsg::BeginSelection(point));
    assert!(state.selection.is_none());
    update(&mut state, TranscriptMsg::SelectLine(point));
    assert!(state.selection.is_none());
    assert!(state.copy_bubble(point).is_none());
    update(&mut state, TranscriptMsg::BeginSelection(Point::default()));
    update(&mut state, TranscriptMsg::ExtendSelection(point));
    assert!(state.selection.is_some());
    assert!(
        state
            .selection_range(row, &state.row_at(row).unwrap(), 92)
            .is_none()
    );
}

#[test]
fn progress_clock_changes_the_last_row_without_rebuilding_the_trace() {
    let fixture = read_value(&path(
        "apps/vis-tui/fixtures/transcript/inputs/ticker-wait-96.json",
    ));
    let now = fixture["ticker"]["now_ms"].as_u64().unwrap();
    let ticker = ticker_fixture(&fixture["ticker"]);
    let mut bubble = Bubble::assistant("live", "");
    bubble.progress = Some(std::sync::Arc::new(ticker.clone()));
    bubble.iterations = vec![json!({"assistant_prose":"Working on it."})];
    let mut state = TranscriptState::default();
    update(
        &mut state,
        TranscriptMsg::Resize {
            columns: 160,
            rows: 10,
            answer_band: false,
        },
    );
    update(
        &mut state,
        TranscriptMsg::Replace {
            bubbles: vec![bubble],
            has_older: false,
        },
    );
    let first = state.row_at(0).unwrap();
    let at = |ms| ticker.runs(ms, 170).map(|(s, _)| s).concat();
    assert!(at(now).contains("no response for 30s · connection alive · retry in 3m 29s"));
    assert!(at(now + 5100).contains("no response for 35s · connection alive · retry in 3m 24s"));
    assert_ne!(at(now).chars().next(), at(now + 5100).chars().next());
    assert!(update(&mut state, TranscriptMsg::Clock(now + 5100)).is_empty());
    assert!(std::ptr::eq(&*first, &*state.row_at(0).unwrap()));
}

#[test]
fn live_body_throttle_keeps_the_spinner_fresh_and_expires() {
    use super::{LiveBodyThrottle, status::LiveProgress, throttle_ms};
    use std::sync::Arc;
    assert_eq!(throttle_ms(None), 150);
    assert_eq!(throttle_ms(Some(" bad ")), 150);
    assert_eq!(throttle_ms(Some(" -1 ")), 0);
    assert_eq!(throttle_ms(Some(" 90 ")), 90);
    let mut throttle = LiveBodyThrottle::default();
    let live = |body, steps| {
        let mut bubble = Bubble::assistant("turn", "");
        bubble.iterations.push(serde_json::json!({"body":body}));
        let mut progress = LiveProgress::default();
        progress.steps = steps;
        bubble.progress = Some(Arc::new(progress));
        bubble
    };
    let mut first = [live("one", 1)];
    throttle.apply(100, 150, &[], &mut first);
    let mut early = [live("two", 2)];
    throttle.apply(110, 150, &first, &mut early);
    assert_eq!(first[0].iterations, early[0].iterations);
    assert_eq!(early[0].progress.as_ref().unwrap().steps, 2);
    let mut late = [live("two", 2)];
    throttle.apply(250, 150, &early, &mut late);
    assert_ne!(first[0].iterations, late[0].iterations);
    let mut unthrottled = [live("three", 3)];
    throttle.apply(251, 0, &late, &mut unthrottled);
    assert_ne!(late[0].iterations, unthrottled[0].iterations);
}

#[test]
fn image_fences_paint_file_cards_in_text_terminals() {
    use super::{
        Target,
        prose::{LayoutKind, rows},
    };
    let source =
        "````vis-image\n[Image #1: sample.png]\n/tmp/sample.png\nimage/png\n1x1\n72 B\n````";
    let rows = rows(source, 60, 0, LayoutKind::Answer);
    assert_eq!(rows.len(), 3);
    assert!(rows[0].text().starts_with('┌'));
    assert!(rows[1].text().contains("sample.png   PNG · 1x1 · 72 B"));
    assert!(rows[1].text().ends_with("Open  │"));
    assert!(matches!(&rows[1].hits[..], [(_, _, Target::Path(name))] if name == "/tmp/sample.png"));
    assert!(!rows.iter().any(|row| row.text().contains("/tmp/")));
}

#[test]
fn user_message_starts_at_the_edge_and_has_no_surface() {
    let source = "Keep this picture and make a note\n\n````vis-image\n[Image #1: saved.png]\n/tmp/saved.png\nimage/png\n3x2\n72B\n````";
    let bubble = Bubble::user("user", source);
    let rows = bubble::layout(&bubble, 80, &Disclosure::default(), false, false);
    assert_eq!(rows[0].text(), "You");
    assert!(rows[1].is_padding());
    assert!(
        rows[2]
            .text()
            .starts_with("Keep this picture and make a note")
    );
    // User request: a picture the person sent is a chip in their words, not a card.
    assert!(!rows.iter().any(|row| row.text().contains('┌')));
    let chip = rows
        .iter()
        .find(|row| row.text().contains("Image #1"))
        .unwrap();
    assert!(chip.text().starts_with("Keep this picture and make a note"));
    assert!(!chip.text().contains("saved.png"));
    assert!(!chip.text().contains("3x2"));
    assert!(matches!(&chip.hits[..], [(_, _, Target::Path(path))] if path == "/tmp/saved.png"));
    let surface = |style: &vis_tui_text::Style| style.bg == "user-bubble-bg";
    assert!(rows.iter().all(|row| {
        row.fill.is_none_or(|(_, _, style)| !surface(&style))
            && row.runs.iter().all(|(_, run)| !surface(&run.style))
    }));
}

#[test]
fn only_an_admitted_picture_path_uses_the_picture_opener() {
    use super::{Effect, Target, saved_picture::Picture};

    let mut state = TranscriptState::default();
    let admitted = std::path::PathBuf::from("/cache/known/picture.png");
    state.picture_pending = Some("known".into());
    assert!(state.save_picture(
        "known".into(),
        Some(Picture {
            path: admitted.clone(),
            mime: "image/png".into(),
            dimensions: None,
            bytes: 72,
        }),
    ));
    let click = |p: &str| TranscriptMsg::Activate(Target::Path(p.into()));
    assert_eq!(
        update(&mut state, click(admitted.to_str().unwrap())),
        vec![Effect::OpenSavedPicture(admitted)],
    );
    let other = "/cache/other/picture.png";
    assert_eq!(
        update(&mut state, click(other)),
        vec![Effect::OpenPath(other.into())],
    );
}

// User report: each step between two notes painted its own RAW EXECUTION or
// observation digest. The steps after a note are one run with one digest.
#[test]
fn steps_between_two_notes_share_one_digest() {
    use serde_json::json;
    let observe = |n: u64| {
        json!({"code": format!("read({n})"), "duration_ms": 10,
               "activity": {"rows": [{"signal": "observation", "state": "succeeded"}]}})
    };
    let raw = |n: u64| json!({"code": format!("x = {n}"), "duration_ms": 5});
    let mut bubble = Bubble::assistant("runs", "Done.");
    let run = |head: u64| json!({"head": head, "kind": "steps"});
    bubble.iterations = vec![
        json!({"assistant_prose": "First note.", "forms": [observe(1)], "run": run(1)}),
        json!({"thinking": "Inspect the second path.", "forms": [raw(2)], "run": run(1)}),
        json!({"forms": [observe(3), observe(4)], "run": run(1)}),
        json!({"assistant_prose": "Second note.", "forms": [raw(5)], "run": run(4)}),
        json!({"forms": [raw(6)], "run": run(4)}),
    ];
    let lines: Vec<String> = bubble::layout(&bubble, 80, &Disclosure::default(), false, false)
        .iter()
        .map(Row::text)
        .collect();
    let digests: Vec<_> = lines
        .iter()
        .filter(|line| line.trim_start().starts_with('▸'))
        .map(|line| line.split_whitespace().collect::<Vec<_>>().join(" "))
        .collect();
    assert_eq!(digests, ["▸ 3 observations 35ms", "▸ RAW EXECUTION 10ms"]);

    let mut folds = Disclosure::default();
    folds.set("runs:1:digest".to_owned(), true);
    let open = bubble::layout(&bubble, 80, &folds, false, false)
        .iter()
        .map(Row::text)
        .collect::<Vec<_>>()
        .join("\n");
    let (first, second) = open.split_once("Second note.").unwrap();
    assert!(first.contains("Inspect the second path."));
    assert_eq!(first.matches("CODE").count(), 1);
    assert_eq!(second.matches("CODE").count(), 0);
}

// User report: a page of the transcript held a run without its head step, so two
// digests sat next to each other with nothing between them. They read as one.
#[test]
fn a_run_without_its_head_step_joins_the_digest_before_it() {
    use serde_json::json;
    let observe = |n: u64| {
        json!({"code": format!("read({n})"), "duration_ms": 10,
               "activity": {"rows": [{"signal": "observation", "state": "succeeded"}]}})
    };
    let run = |head: u64| json!({"head": head, "kind": "steps"});
    let mut bubble = Bubble::assistant("headless", "Done.");
    bubble.iterations = vec![
        json!({"assistant_prose": "A note.", "forms": [observe(1)], "run": run(1)}),
        json!({"forms": [observe(2)], "run": run(3)}),
        json!({"forms": [observe(3)], "run": run(3)}),
    ];
    let digests: Vec<_> = bubble::layout(&bubble, 80, &Disclosure::default(), false, false)
        .iter()
        .map(Row::text)
        .filter(|line| line.trim_start().starts_with('▸'))
        .map(|line| line.split_whitespace().collect::<Vec<_>>().join(" "))
        .collect();
    assert_eq!(digests, ["▸ 3 observations 30ms"]);
}

#[test]
fn a_raw_run_has_one_code_and_one_result_in_step_order() {
    use serde_json::json;
    let step = |code: &str, stdout: &str| {
        json!({"run":{"head":1,"kind":"steps"}, "forms":[{
            "code":code, "stdout":stdout, "duration_ms":5
        }]})
    };
    let mut bubble = Bubble::assistant("raw", "Done.");
    bubble.iterations = vec![step("first()", "first out"), step("second()", "second out")];
    let mut folds = Disclosure::default();
    folds.set_all(true);
    let lines = bubble::layout(&bubble, 80, &folds, false, false)
        .iter()
        .map(Row::text)
        .collect::<Vec<_>>();
    let headers = |label: &str| {
        lines
            .iter()
            .filter(|line| line.trim_start().starts_with(label))
            .count()
    };
    assert_eq!(headers("CODE"), 1);
    assert_eq!(headers("RESULT"), 1);
    let at = |text: &str| lines.iter().position(|line| line.contains(text)).unwrap();
    assert!(at("first()") < at("second()"));
    assert!(at("second()") < at("RESULT"));
    assert!(at("first out") < at("second out"));
}

// The gateway owns the runs (`contract/fixtures/trace-runs.json`). The client paints one
// digest or one error card per run and has no rule of its own.
#[test]
fn the_contract_runs_give_one_digest_or_error_card_per_run() {
    let fixture = gallery_fixture("trace-runs");
    let paint = |name: &str| {
        let case = fixture["cases"]
            .as_array()
            .unwrap()
            .iter()
            .find(|case| case["name"] == name)
            .unwrap();
        let mut bubble = Bubble::assistant("runs", "Done.");
        bubble.iterations = case["steps"]
            .as_array()
            .unwrap()
            .iter()
            .zip(case["runs"].as_array().unwrap())
            .map(|(step, run)| {
                let mut step = step.clone();
                step["run"] = run.clone();
                step
            })
            .collect();
        bubble::layout(&bubble, 80, &Disclosure::default(), false, false)
            .iter()
            .map(Row::text)
            .collect::<Vec<_>>()
    };
    let digests = |lines: &[String]| {
        lines
            .iter()
            .filter(|line| line.trim_start().starts_with('▸'))
            .count()
    };
    let notes = paint("a note opens a run and later steps join it");
    assert_eq!(digests(&notes), 2, "{notes:#?}");
    let repeated = paint("repeated isolated errors are one error run");
    assert!(
        repeated
            .iter()
            .any(|line| line.contains("ERROR x 3: Stream ended"))
    );
    assert_eq!(digests(&repeated), 0);
    let separate =
        paint("different isolated errors are separate runs and the next step opens a run");
    assert!(!separate.iter().any(|line| line.contains("ERROR x")));
    assert_eq!(
        separate
            .iter()
            .filter(|line| line.contains("Execution failed during the next step."))
            .count(),
        2
    );
    assert_eq!(digests(&separate), 1);
}

// User report: Send now sent a queued message into the running turn, but the TUI did not show it.
#[test]
fn a_message_sent_into_the_turn_paints_above_its_step() {
    use serde_json::json;
    let mut bubble = Bubble::assistant("sent", "Golden reply.");
    bubble.iterations = vec![json!({
        "position": 1,
        "user_input": [
            {"request": "Q two", "queued_turn_id": "t2"},
            {"request": "raw", "display_request": "Look here",
             "attachment_previews": [{"filename": "shot.png"}]}
        ],
        "forms": [{"code": "print(1)", "duration_ms": 5}]
    })];
    let lines: Vec<String> = bubble::layout(&bubble, 80, &Disclosure::default(), false, false)
        .iter()
        .map(Row::text)
        .collect();
    let at = |needle: &str| {
        lines
            .iter()
            .position(|line| line.contains(needle))
            .unwrap_or_else(|| panic!("{needle} missing in {lines:#?}"))
    };
    assert!(at("You · Queued · sent now · iter 2") < at("Q two"));
    assert!(at("Q two") < at("Look here"));
    assert!(at("Look here") < at("🖼 shot.png"));
    assert!(at("🖼 shot.png") < at("RAW EXECUTION"));
    assert!(!lines.iter().any(|line| line.contains("raw")));
}

#[test]
fn failed_turn_keeps_its_progress_notes_and_team() {
    let turn = json!({"turn_id":"t","status":"failed","error":{"message":"invalid frame"},
        "iterations":[{"assistant_prose":"Checking the session."}],
        "team_clock":{"worked_ms":233000},
        "agents":[{"session_id":"a","team_id":"t","status":"cancelled","role":"implement","title":"Runtime peer",
            "worked_ms":233000,"note":"Recovered the first patch."},
            {"session_id":"b","team_id":"t","status":"cancelled","title":"Protocol mux","worked_ms":0}]});
    let bubbles = Bubble::from_turn(&turn, "leader");
    let assistant = bubbles.last().unwrap();
    let mut folds = Disclosure::default();
    let closed = bubble::layout(assistant, 80, &folds, false, false);
    assert!(
        closed
            .iter()
            .any(|r| r.text().contains("Checking the session."))
    );
    assert!(closed.iter().any(|r| r.text().contains("▸ TEAM ● ●")));
    folds.set(crate::agent_team::card::node_id("t"), true);
    let open = bubble::layout(assistant, 80, &folds, false, false);
    assert!(open.windows(2).any(|pair| pair[0].text().contains("LEADER")
        && pair[1].text().contains("Checking the session.")));
    let child = open
        .iter()
        .find(|r| r.text().contains("Runtime peer"))
        .unwrap();
    assert!(
        open.iter()
            .any(|r| r.text().contains("Protocol mux") && r.text().contains("CANCELLED  0s"))
    );
    assert!(
        open.iter()
            .any(|r| r.text().contains("Click an agent to open its session"))
    );
    assert!(child.text().contains("CANCELLED  3m 53s"));
    assert!(
        child
            .hits
            .iter()
            .any(|(_, _, hit)| hit == &Target::AgentSession("a".into()))
    );
    assert!(
        open.iter()
            .any(|r| r.text().contains("Recovered the first patch."))
    );
    assert!(open.iter().any(|r| r.text().contains("invalid frame")));
}

// User report: a note sat glued under the panel of the open digest above, and `Queued` lay right
// on the red panel without a blank row. Each note, queued message and digest keeps exactly one
// blank row above it, outside the panel; the panel keeps its own bottom row.
#[test]
fn notes_digests_and_queued_messages_keep_one_blank_row_between_them() {
    let input: Value = serde_json::from_str(include_str!(
        "../../../../fixtures/gallery/inputs/run-cases.json"
    ))
    .unwrap();
    for (key, open) in [("settled", false), ("settled", true), ("live", false)] {
        let steps = input[key].as_array().unwrap().clone();
        let mut bubble = Bubble::assistant("cases", "");
        let mut folds = Disclosure::default();
        for step in &steps {
            if open && step["run"]["kind"] == "steps" {
                folds.set(format!("cases:{}:digest", step["run"]["head"]), true);
            }
        }
        bubble.iterations = steps;
        let rows = bubble::layout(&bubble, 80, &folds, false, false);
        let blank = |row: &Row| row.is_padding() && row.fill.is_none();
        let parts = [
            "Najpierw",
            "Poprawiam",
            "Uruchamiam",
            "You · Queued",
            "Zastanawiam",
            "Liczę",
            "Czytam",
            "Testy",
            "▸ ",
            "▾ ",
        ];
        let mut seen = 0;
        for (at, row) in rows.iter().enumerate().skip(2) {
            let text = row.text();
            let text = text.trim();
            if !parts.iter().any(|part| text.starts_with(part)) {
                continue;
            }
            seen += 1;
            assert!(
                blank(&rows[at - 1]),
                "{key} open={open}: no gap above {text:?}"
            );
            assert!(
                !blank(&rows[at - 2]),
                "{key} open={open}: two gaps above {text:?}"
            );
        }
        assert!(seen >= 8, "{key} open={open}: {seen} parts");
        if open {
            let queued = rows
                .iter()
                .position(|row| row.text().starts_with("You · Queued"))
                .unwrap();
            // The bottom row of the panel above stays; the blank row lies outside it.
            assert!(rows[queued - 2].is_padding() && rows[queued - 2].fill.is_some());
        }
    }
}

#[test]
fn java_digest_reference_frames() {
    let out = std::env::var_os("VIS_JAVA_COMPARE_OUT");
    if let Some(out) = &out {
        fs::create_dir_all(out).unwrap();
    }
    let thinking = (1..=8)
        .map(|i| format!("Reasoning paragraph {i}: inspect the code and verify the result."))
        .collect::<Vec<_>>()
        .join("\n\n");
    let mut failures = Vec::new();
    for theme in ["vis-light", "vis-dark"] {
        let palette = Theme::by_id(theme).unwrap();
        for cols in [36, 96] {
            for state in ["closed", "digest", "open"] {
                let mut bubble = Bubble::assistant("reference", "");
                bubble.iterations = vec![
                    json!({"thinking":thinking,"forms":[{"code":"print(2 + 2)","stdout":"4","duration_ms":1200}]}),
                ];
                let mut folds = Disclosure::default();
                if state == "open" {
                    folds.set_all(true);
                } else if state == "digest" {
                    folds.set("reference:1:digest", true);
                }
                let area = Rect::new(0, 0, cols as u16 + 4, 35);
                let mut buf = Buffer::empty(area);
                let mut p = Painter::new(area, &mut buf, palette);
                for y in 0..35 {
                    p.fill(0, y, cols + 4, PAPER);
                }
                let rows = bubble::layout(&bubble, cols, &folds, false, false);
                for (i, row) in rows.iter().enumerate() {
                    p.row_at_time(1, i + 2, row, 0);
                }
                let grid = vis_tui_grid::Grid::from_buffer(&buf, theme);
                let name = format!("{theme}-{cols}-{state}.json");
                let expected: vis_tui_grid::Grid = serde_json::from_slice(
                    &fs::read(path(&format!(
                        "apps/vis-tui/fixtures/java-reference/{name}"
                    )))
                    .unwrap(),
                )
                .unwrap();
                // Write every frame before the check, so changed frames can be refreshed.
                if let Some(out) = &out {
                    fs::write(
                        Path::new(out).join(&name),
                        serde_json::to_vec_pretty(&grid).unwrap(),
                    )
                    .unwrap();
                }
                let diff = vis_tui_grid::compare(&expected, &grid);
                if !diff.is_empty() {
                    failures.push(format!(
                        "{name}: {:?}",
                        &diff.cells[..diff.cells.len().min(5)]
                    ));
                }
            }
        }
    }
    assert!(failures.is_empty(), "{}", failures.join("\n"));
}

#[test]
fn thinking_fold_is_independent_and_preserves_heading_breaks() {
    let mut bubble = Bubble::assistant("thought", "");
    bubble.iterations = vec![
        json!({"thinking":"**Plan**\nInspect source.\nVerify the tests.\nCheck the queue.\nCompare both themes.\nFinish the work."}),
    ];
    let mut folds = Disclosure::default();
    // User report: thinking painted loose, then jumped into the digest once code came.
    // Thinking always lives in a digest; closed, the row says RAW EXECUTION and hides it.
    let closed = bubble::layout(&bubble, 80, &folds, false, false);
    assert!(closed.iter().any(|r| r.text().contains("▸ RAW EXECUTION")));
    assert!(!closed.iter().any(|r| r.text().contains("reasoning")));
    assert!(!closed.iter().any(|r| r.text().contains("THINKING")));
    folds.set("thought:1:digest", true);
    let rows = bubble::layout(&bubble, 80, &folds, false, false);
    // One band under the row, as inside a digest with code.
    assert_eq!(
        rows.iter()
            .filter(|r| r.text().contains("THINKING"))
            .count(),
        1
    );
    let header = rows
        .iter()
        .find(|r| r.text().contains("THINKING ▸"))
        .unwrap();
    assert!(
        header
            .runs
            .iter()
            .any(|(_, r)| r.text == "THINKING" && r.style.bold && r.style.italic)
    );
    assert!(
        header
            .hits
            .iter()
            .any(|(_, _, t)| matches!(t, Target::Toggle(id) if id == "thought:1:thinking"))
    );
    assert!(rows.iter().any(|r| r.text().trim() == "Plan"));
    assert!(!rows.iter().any(|r| r.text().contains("Finish the work")));
    folds.set("thought:1:thinking", true);
    assert!(
        bubble::layout(&bubble, 80, &folds, false, false)
            .iter()
            .any(|r| r.text().contains("Finish the work"))
    );
}

// A bash receipt used to disable joining for the entire execution run.
#[test]
fn execution_with_activity_has_one_code_result_and_activity_band() {
    let mut bubble = Bubble::assistant("joined", "");
    let step = |n: u64| {
        json!({"run":{"head":1,"kind":"steps"}, "forms":[{
            "code":format!("run_{n}()"), "stdout":format!("output {n}"), "duration_ms":10,
            "activity":{"rows":[{"id":"same", "sequence":0, "state":"succeeded",
                "operation":"custom", "fallback":{"headline":format!("operation {n}")},
                "children":[{"id":"child", "state":"succeeded", "operation":"custom",
                    "fallback":{"headline":format!("child {n}")}}]}],
                "history":{"id":format!("history-{n}"), "total":10,"next_after":1,"revision":n}}
        }]})
    };
    bubble.iterations = vec![step(1), step(2)];
    let original = bubble.iterations.clone();
    let mut folds = Disclosure::default();
    folds.set_all(true);
    for cols in [36, 96, 160] {
        let rows = bubble::layout(&bubble, cols, &folds, false, false);
        let lines: Vec<_> = rows.iter().map(Row::text).collect();
        for label in ["CODE", "RESULT", "ACTIVITY"] {
            assert_eq!(
                lines
                    .iter()
                    .filter(|s| s.trim_start().starts_with(label))
                    .count(),
                1,
                "{label}: {lines:#?}"
            );
        }
        for text in [
            "run_1()",
            "run_2()",
            "output 1",
            "output 2",
            "operation 1",
            "operation 2",
        ] {
            assert!(lines.iter().any(|s| s.contains(text)), "{text}: {lines:#?}");
        }
        for n in [1, 2] {
            assert!(rows.iter().flat_map(|r| &r.hits).any(|h| h.2
                == Target::ActivityPage {
                    id: format!("history-{n}"),
                    after: 1,
                    revision: Some(n)
                }));
        }
    }
    let run: Vec<_> = bubble.iterations.iter().enumerate().collect();
    let groups = execution::groups(&run);
    let receipts = model::list(&groups[0].value["activity"], "rows");
    assert_ne!(receipts[0]["id"], receipts[1]["id"]);
    assert_ne!(
        receipts[0]["children"][0]["id"],
        receipts[1]["children"][0]["id"]
    );
    let mut state = TranscriptState::default();
    update(
        &mut state,
        TranscriptMsg::Replace {
            bubbles: vec![bubble.clone()],
            has_older: false,
        },
    );
    assert_eq!(
        state.activity_copy("joined:1:1"),
        Some(Effect::ExportActivities(vec![
            ActivityCopyPart::History {
                id: "history-1".into(),
                revision: Some(1)
            },
            ActivityCopyPart::History {
                id: "history-2".into(),
                revision: Some(2)
            },
        ]))
    );
    assert_eq!(bubble.iterations, original);
}

#[test]
fn execution_groups_keep_comments_errors_and_inline_copy() {
    let mut bubble = Bubble::assistant("comments", "");
    bubble.iterations = vec![json!({"forms":[
        {"code":"first()", "stdout":"one", "error":{"message":"first failed"}},
        {"code":"second()", "stdout":"two", "error":{"message":"second failed"}},
        {"code":"third()", "comment":"New explanation.", "activity":{"rows":[
            {"id":"a", "operation":"custom", "summary":"third operation", "fallback":{"headline":"third operation"}}]}},
        {"code":"fourth()", "activity":{"rows":[
            {"id":"a", "operation":"custom", "summary":"fourth operation", "fallback":{"headline":"fourth operation"}}]}}
    ]})];
    let mut folds = Disclosure::default();
    folds.set_all(true);
    let lines = bubble::layout(&bubble, 96, &folds, false, false)
        .iter()
        .map(Row::text)
        .collect::<Vec<_>>()
        .join("\n");
    assert_eq!(lines.matches("CODE ▾").count(), 2);
    for text in [
        "first failed",
        "second failed",
        "New explanation.",
        "one",
        "two",
    ] {
        assert!(lines.contains(text), "{text}: {lines}");
    }
    let mut state = TranscriptState::default();
    update(
        &mut state,
        TranscriptMsg::Replace {
            bubbles: vec![bubble],
            has_older: false,
        },
    );
    let Some(Effect::Copy(copy)) = state.activity_copy("comments:1:3") else {
        panic!("missing group copy")
    };
    assert!(
        copy.contains("third operation") && copy.contains("fourth operation"),
        "{copy}"
    );
}

#[test]
fn java_joined_execution_reference_frames() {
    for theme in ["vis-light", "vis-dark"] {
        for state in ["digest", "open"] {
            let mut bubble = Bubble::assistant("joined", "");
            bubble.iterations = vec![json!({"forms": (1..=2).map(|n| json!({
                "code":format!("run_{n}()"), "stdout":format!("output {n}"),
                "duration_ms":10, "is_success":true,
                "activity":{"state":"succeeded","rows":[{"id":"same","sequence":0,
                    "state":"succeeded","operation":"custom","fallback":{"headline":format!("operation {n}")}}]}
            })).collect::<Vec<_>>()})];
            let mut folds = Disclosure::default();
            if state == "open" {
                folds.set_all(true);
            } else {
                folds.set("joined:1:digest", true);
            }
            let area = Rect::new(0, 0, 100, 35);
            let mut buf = Buffer::empty(area);
            let mut painter = Painter::new(area, &mut buf, Theme::by_id(theme).unwrap());
            for y in 0..35 {
                painter.fill(0, y, 100, PAPER);
            }
            for (i, row) in bubble::layout(&bubble, 96, &folds, false, false)
                .iter()
                .enumerate()
            {
                painter.row_at_time(1, i + 2, row, 0);
            }
            let actual = vis_tui_grid::Grid::from_buffer(&buf, theme);
            let name = format!("joined-{theme}-{state}.json");
            let expected: vis_tui_grid::Grid = serde_json::from_slice(
                &fs::read(path(&format!(
                    "apps/vis-tui/fixtures/java-reference/{name}"
                )))
                .unwrap(),
            )
            .unwrap();
            if let Some(out) = std::env::var_os("VIS_JAVA_COMPARE_OUT") {
                fs::create_dir_all(&out).unwrap();
                fs::write(
                    Path::new(&out).join(&name),
                    serde_json::to_vec_pretty(&actual).unwrap(),
                )
                .unwrap();
            }
            let diff = vis_tui_grid::compare(&expected, &actual);
            assert!(
                diff.is_empty(),
                "{name}: {:?}",
                &diff.cells[..diff.cells.len().min(8)]
            );
        }
    }
}

#[test]
fn clicking_a_file_requests_its_line_from_the_active_session_host() {
    use crate::{network::Feature, shell::runtime::Runtime};
    let mut runtime = Runtime::default();
    let sid = "remote-session";
    let state = runtime.transcript.entry(sid.into()).or_default();
    update(
        state,
        TranscriptMsg::Resize {
            columns: 80,
            rows: 20,
            answer_band: false,
        },
    );
    update(
        state,
        TranscriptMsg::Replace {
            bubbles: vec![Bubble::assistant(
                "a",
                "[abcżółć.rs](src/abcżółć.rs:42:5) and [remote](file:///remote/main.rs#L42-L50)",
            )],
            has_older: false,
        },
    );
    let targets: Vec<_> = hits(Rect::new(0, 0, 80, 20), state)
        .into_iter()
        .filter_map(|h| match h.target {
            t @ Target::Link { .. } => Some(t),
            _ => None,
        })
        .collect();
    assert_eq!(targets.len(), 2);
    for (target, expected) in targets
        .into_iter()
        .zip(["src/abcżółć.rs", "/remote/main.rs"])
    {
        let input = runtime.apply_transcript(sid, TranscriptMsg::Activate(target));
        assert!(
            matches!(input.requests.as_slice(), [Feature::SessionFile {sid: session, path, line: Some(42)}] if session == sid && path == expected)
        );
    }
}

/// Run this ignored test alone for each width; the fixture is built before RSS sampling.
#[test]
#[ignore = "manual transcript benchmark"]
fn perf_long_transcript() {
    use crate::state::{ActiveTurn, Turn, TurnStatus, iteration::Chunk};
    use std::{hint::black_box, time::Instant};

    fn rss_kib() -> u64 {
        let output = std::process::Command::new("ps")
            .args(["-o", "rss=", "-p", &std::process::id().to_string()])
            .output()
            .unwrap();
        String::from_utf8_lossy(&output.stdout)
            .trim()
            .parse()
            .unwrap()
    }

    fn sample(name: &str, mut work: impl FnMut(usize)) {
        let mut times: Vec<_> = (0..7)
            .map(|i| {
                let start = Instant::now();
                work(i);
                start.elapsed().as_secs_f64() * 1_000.0
            })
            .collect();
        times.sort_by(f64::total_cmp);
        println!(
            "{name} ms: {:.3} [{:.3}, {:.3}]",
            times[3], times[0], times[6]
        );
    }

    let cols: u16 = std::env::var("VIS_TRANSCRIPT_BENCH_COLS")
        .unwrap_or_else(|_| "80".into())
        .parse()
        .unwrap();
    let turns: usize = std::env::var("VIS_TRANSCRIPT_BENCH_TURNS")
        .unwrap_or_else(|_| "2000".into())
        .parse()
        .unwrap();
    let mut session = session("perf");
    for i in 1..=turns {
        let paragraph = format!(
            "Turn {i}: Καλημέρα and some **bold** text with a [link](https://example.com/). {}

```rs
fn example() {{ println!(\"done\"); }}
```",
            "A longer paragraph wraps into more than a single row. ".repeat(i % 5 + 2)
        );
        session.turns.push(Turn::from_wire(
            &json!({"turn_id":format!("turn-{i}"),"position":i,"created_at":i,
                "request":format!("Check the result for turn {i} 😃"),
                "content":[{"type":"prose","markdown":paragraph}]}),
            TurnStatus::Completed,
        ));
    }
    let active = session.active_turn.insert(ActiveTurn {
        turn: Turn::from_wire(
            &json!({"turn_id":"live","position":turns + 1,"request":"Continue"}),
            TurnStatus::Running,
        ),
        ..Default::default()
    });
    active
        .trace
        .apply(1, Chunk::Content("Live response".into()));
    let mut state = TranscriptState::default();
    let area = Rect::new(0, 0, cols, 30);
    let mut buffer = Buffer::empty(area);
    let paint = |state: &TranscriptState, buffer: &mut Buffer| {
        render_body(
            area,
            buffer,
            state,
            Theme::by_id("blockether-dark").unwrap(),
        );
        black_box(body_hits(area, state));
    };
    let resize = |state: &mut TranscriptState, columns| {
        update(
            state,
            TranscriptMsg::Resize {
                columns,
                rows: 30,
                answer_band: false,
            },
        );
    };
    let before = rss_kib();
    resize(&mut state, usize::from(cols));
    let start = Instant::now();
    state.sync(&session);
    paint(&state, &mut buffer);
    println!(
        "{cols} cols: first paint after sync {:.3} ms; RSS {} → {} KiB",
        start.elapsed().as_secs_f64() * 1_000.0,
        before,
        rss_kib()
    );
    let cold_find = std::env::var_os("VIS_TRANSCRIPT_BENCH_COLD_FIND").is_some();
    if !cold_find {
        let start = Instant::now();
        while state.measuring() {
            state.warm();
        }
        println!(
            "warm ms: {:.3}; settled RSS {} KiB",
            start.elapsed().as_secs_f64() * 1_000.0,
            rss_kib()
        );
        println!("packed Find index: {} bytes", state.lines.search_bytes());
        sample("frame (paint + hits)", |_| paint(&state, &mut buffer));
    }
    let start = Instant::now();
    update(&mut state, TranscriptMsg::OpenFind);
    update(
        &mut state,
        TranscriptMsg::FindQuery("wraps into more".into()),
    );
    black_box(state.find.total);
    println!(
        "first find ms: {:.3}",
        start.elapsed().as_secs_f64() * 1_000.0
    );
    if cold_find {
        return;
    }
    update(&mut state, TranscriptMsg::Find(FindAction::Close));
    sample("delta (trace + sync + paint + hits)", |i| {
        update(&mut state, TranscriptMsg::Clock((i as u64 + 1) * 200));
        session
            .active_turn
            .as_mut()
            .unwrap()
            .trace
            .apply(i + 2, Chunk::Content(" one more streamed part".into()));
        state.sync(&session);
        paint(&state, &mut buffer);
    });
    let changed = Rect {
        width: cols + 1,
        ..area
    };
    let mut wider = Buffer::empty(changed);
    sample("width change + paint + hits", |i| {
        if i % 2 == 0 {
            resize(&mut state, usize::from(cols) + 1);
            render_body(
                changed,
                &mut wider,
                &state,
                Theme::by_id("blockether-dark").unwrap(),
            );
            black_box(body_hits(changed, &state));
        } else {
            resize(&mut state, usize::from(cols));
            paint(&state, &mut buffer);
        }
    });
    resize(&mut state, usize::from(cols));
    state.scroll = Scroll::default();
    while state.measuring() {
        state.warm();
    }
    let start = Instant::now();
    while state.scroll.desired(state.bottom()) > 0 {
        update(&mut state, TranscriptMsg::ScrollUp(30));
        while state.scroll.animating(state.bottom()) {
            update(&mut state, TranscriptMsg::Tick);
        }
        paint(&state, &mut buffer);
    }
    println!(
        "PageUp to top ms: {:.3}",
        start.elapsed().as_secs_f64() * 1_000.0
    );
}

#[test]
fn windowed_history_matches_full_layout_through_navigation_and_live_updates() {
    fn rng(state: &mut u64) -> usize {
        *state = state.wrapping_mul(6364136223846793005).wrapping_add(1);
        (*state >> 32) as usize
    }

    fn send(states: &mut [TranscriptState; 2], message: TranscriptMsg) {
        let [windowed, full] = states;
        assert_eq!(update(windowed, message.clone()), update(full, message));
        assert_eq!(windowed.scroll, full.scroll);
        assert_eq!(windowed.line_count(), full.line_count());
        assert_eq!(windowed.find.matches, full.find.matches);
        assert_eq!(windowed.find.total, full.find.total);
    }

    fn screen(state: &TranscriptState, area: Rect) -> Buffer {
        let mut buffer = Buffer::empty(area);
        render_body(
            area,
            &mut buffer,
            state,
            Theme::by_id("blockether-dark").unwrap(),
        );
        buffer
    }

    fn check(states: &[TranscriptState; 2], area: Rect) {
        let [windowed, full] = states;
        assert_eq!(screen(windowed, area), screen(full, area));
        assert_eq!(body_hits(area, windowed), body_hits(area, full));
        assert_eq!(inline_images(area, windowed), inline_images(area, full));
        assert_eq!(
            windowed.remaining_message_count(),
            full.remaining_message_count()
        );
    }

    fn scroll_ticks(states: &mut [TranscriptState; 2], area: Rect) {
        while states[0].scroll.animating(states[0].bottom()) {
            send(states, TranscriptMsg::Tick);
            check(states, area);
        }
    }

    for cols in [11, 43, 80, 200] {
        let mut seed = u64::from(cols);
        let rows = 4 + rng(&mut seed) % 18;
        let area = Rect::new(1, 2, cols, rows as u16);
        let mut bubbles = Vec::new();
        for i in 0..76 {
            let repeat = rng(&mut seed) % 9 + 1;
            bubbles.push(Bubble::user(format!("t-{i}:user"), format!("Turn {i} 🐈?")));
            let mut answer = Bubble::assistant(
                format!("t-{i}"),
                format!(
                    "Answer {i}: {}\n\n```rs\nlet value = {i};\n```",
                    "café 猫 **bold** and [link](https://example.com) ".repeat(repeat)
                ),
            );
            if i % 4 == 0 {
                answer.iterations.push(
                    json!({"thinking":"Starting.\n\nMore thinking.\n\nStill here.\n\nDone."}),
                );
            }
            bubbles.push(answer);
        }
        let mut states = [TranscriptState::default(), TranscriptState::default()];
        states[1].lines.keep_all_rows();
        send(
            &mut states,
            TranscriptMsg::Resize {
                columns: usize::from(cols),
                rows,
                answer_band: cols % 2 == 0,
            },
        );
        send(
            &mut states,
            TranscriptMsg::Replace {
                bubbles: bubbles.clone(),
                has_older: false,
            },
        );
        for i in 0..25 {
            let bottom = states[0].bottom();
            let offset = match i {
                0 => 0,
                1 => bottom,
                _ => rng(&mut seed) % (bottom + 1),
            };
            send(&mut states, TranscriptMsg::ScrollTo(offset));
            check(&states, area);
        }

        send(&mut states, TranscriptMsg::ScrollUp(rows));
        scroll_ticks(&mut states, area);
        send(&mut states, TranscriptMsg::ScrollDown(rows));
        scroll_ticks(&mut states, area);
        send(&mut states, TranscriptMsg::ScrollUp(wheel_step(rows)));
        scroll_ticks(&mut states, area);
        send(&mut states, TranscriptMsg::Latest);
        scroll_ticks(&mut states, area);
        assert_eq!(
            states[0].scroll.displayed(states[0].bottom()),
            states[0].bottom()
        );

        send(&mut states, TranscriptMsg::Top);
        send(
            &mut states,
            TranscriptMsg::Activate(Target::Toggle("t-0:1:thinking".into())),
        );
        check(&states, area);
        send(&mut states, TranscriptMsg::SetAll(false));
        check(&states, area);

        let end = states[0].line_count() - 3;
        send(
            &mut states,
            TranscriptMsg::BeginSelection(Point { row: 3, col: 5 }),
        );
        send(
            &mut states,
            TranscriptMsg::ExtendSelection(Point { row: end, col: 12 }),
        );
        check(&states, area);
        assert_eq!(states[0].copy_selection(), states[1].copy_selection());
        send(&mut states, TranscriptMsg::EndSelection);

        send(&mut states, TranscriptMsg::OpenFind);
        send(&mut states, TranscriptMsg::FindQuery("café".into()));
        assert!(states[0].find.total > 76);
        check(&states, area);
        send(&mut states, TranscriptMsg::Find(FindAction::Next));
        check(&states, area);
        send(&mut states, TranscriptMsg::Find(FindAction::Close));

        let reading = states[0].lines.start(12).unwrap();
        send(&mut states, TranscriptMsg::ScrollTo(reading));
        let before = screen(&states[0], area);
        bubbles
            .last_mut()
            .unwrap()
            .text
            .push_str(&"\n\nA streamed paragraph.".repeat(55));
        send(
            &mut states,
            TranscriptMsg::Replace {
                bubbles,
                has_older: false,
            },
        );
        check(&states, area);
        assert_eq!(states[0].scroll.displayed(states[0].bottom()), reading);
        assert_eq!(screen(&states[0], area), before);
        send(
            &mut states,
            TranscriptMsg::Resize {
                columns: usize::from(cols) + 1,
                rows,
                answer_band: true,
            },
        );
        check(
            &states,
            Rect {
                width: cols + 1,
                ..area
            },
        );
    }
}

// Cold open commits the complete index; explicitly exercise the estimated
// layout that is still used after a width change.
fn estimate_test_history(state: &mut TranscriptState) {
    state.lines = Document::default();
    state.lines.rebuild(
        &[],
        &state.messages,
        RowLayout {
            cols: state.cols,
            folds: &state.folds,
            answer_band: state.answer_band,
            native: state.native,
        },
        true,
    );
    state.pack_search();
    state.measure_view();
}

#[test]
fn estimated_history_paints_exactly_and_keeps_the_reading_row_when_it_refines() {
    fn same_visible(approx: &TranscriptState, exact: &TranscriptState, area: Rect) {
        let mut a = Buffer::empty(area);
        let mut b = Buffer::empty(area);
        let palette = Theme::by_id("blockether-dark").unwrap();
        render_body(area, &mut a, approx, palette);
        render_body(area, &mut b, exact, palette);
        assert_eq!(a, b);
        assert_eq!(body_hits(area, approx), body_hits(area, exact));
        assert_eq!(inline_images(area, approx), inline_images(area, exact));
    }
    let rows = 22;
    for seed in [11, 42, 97] {
        let bubbles: Vec<_> = (0..256)
            .map(|i| {
                let text = format!(
                    "Turn {i}, 猫 İΣ: {}",
                    "**link** ends here. \n\n".repeat((i * seed) % 17)
                );
                if i % 3 == 0 {
                    Bubble::user(i.to_string(), text)
                } else {
                    Bubble::assistant(i.to_string(), text)
                }
            })
            .collect();
        let mut approx = TranscriptState {
            session: Some(("history".into(), 1)),
            ..Default::default()
        };
        let mut exact = TranscriptState::default();
        let resize = |state: &mut TranscriptState, columns| {
            update(
                state,
                TranscriptMsg::Resize {
                    columns,
                    rows,
                    answer_band: false,
                },
            );
        };
        for state in [&mut approx, &mut exact] {
            resize(state, 80);
            update(
                state,
                TranscriptMsg::Replace {
                    bubbles: bubbles.clone(),
                    has_older: false,
                },
            );
        }
        estimate_test_history(&mut approx);
        assert!(approx.measuring());
        let area = Rect::new(0, 0, 80, rows as u16);
        same_visible(&approx, &exact, area);
        for _ in 0..3 {
            for state in [&mut approx, &mut exact] {
                update(state, TranscriptMsg::ScrollUp(rows));
            }
            while exact.scroll.animating(exact.bottom()) {
                for state in [&mut approx, &mut exact] {
                    update(state, TranscriptMsg::Tick);
                }
                same_visible(&approx, &exact, area);
            }
        }
        let mut streamed = bubbles.clone();
        streamed
            .last_mut()
            .unwrap()
            .text
            .push_str("\n\nA streamed answer.");
        for state in [&mut approx, &mut exact] {
            update(
                state,
                TranscriptMsg::Replace {
                    bubbles: streamed.clone(),
                    has_older: false,
                },
            );
        }
        assert!(approx.measuring());
        same_visible(&approx, &exact, area);
        // A direct jump to a known bubble puts both viewers at the same reading anchor,
        // even while its absolute row number differs between the two layouts.
        for state in [&mut approx, &mut exact] {
            let row = state.lines.start(133).unwrap() + 1;
            update(state, TranscriptMsg::ScrollTo(row));
            resize(state, 41);
        }
        let area = Rect { width: 41, ..area };
        assert!(approx.measuring());
        same_visible(&approx, &exact, area);
        let before = approx.scroll.displayed(approx.bottom());
        while approx.measuring() {
            approx.warm();
            same_visible(&approx, &exact, area);
        }
        assert_ne!(before, approx.scroll.displayed(approx.bottom()));
        assert_eq!(
            approx.scroll.displayed(approx.bottom()),
            exact.scroll.displayed(exact.bottom())
        );
        assert_eq!(approx.line_count(), exact.line_count());
        for state in [&mut approx, &mut exact] {
            resize(state, 53);
            let row = state.scroll.displayed(state.bottom());
            update(
                state,
                TranscriptMsg::BeginSelection(Point {
                    row: row + 2,
                    col: 2,
                }),
            );
            let row = state.scroll.displayed(state.bottom());
            update(
                state,
                TranscriptMsg::ExtendSelection(Point {
                    row: row + rows - 2,
                    col: 10,
                }),
            );
        }
        assert_eq!(approx.copy_selection(), exact.copy_selection());
        assert!(
            approx
                .copy_selection()
                .is_some_and(|text| !text.trim().is_empty())
        );
        assert_eq!(
            update(&mut approx, TranscriptMsg::EndSelection),
            update(&mut exact, TranscriptMsg::EndSelection)
        );
        for state in [&mut approx, &mut exact] {
            resize(state, 65);
        }
        assert!(approx.measuring());
        for state in [&mut approx, &mut exact] {
            update(state, TranscriptMsg::OpenFind);
            update(state, TranscriptMsg::FindQuery("i\u{307}σ".into()));
        }
        assert_eq!(approx.find.matches, exact.find.matches);
        assert_eq!(approx.find.total, exact.find.total);
        same_visible(&approx, &exact, Rect { width: 65, ..area });
    }
}

#[test]
fn cold_history_uses_the_heights_already_packed_for_find() {
    let mut state = TranscriptState {
        session: Some(("cold".into(), 1)),
        ..Default::default()
    };
    update(
        &mut state,
        TranscriptMsg::Resize {
            columns: 80,
            rows: 24,
            answer_band: false,
        },
    );
    let bubbles = (0..256)
        .map(|i| Bubble::assistant(i.to_string(), "A **wrapped** reply. ".repeat(i % 20)))
        .collect();
    update(
        &mut state,
        TranscriptMsg::Replace {
            bubbles,
            has_older: false,
        },
    );
    assert!(!state.measuring(), "cold layout already knows all heights");
}

#[test]
fn cold_history_pages_to_the_top_and_finds_the_same_rows() {
    for (seed, cols, rows) in [(7, 80, 19), (17, 200, 30), (23, 39, 13)] {
        let bubbles: Vec<_> = (0..145)
            .flat_map(|i| {
                [
                    Bubble::user(format!("{i}:user"), format!("Question {i} 😃")),
                    Bubble::assistant(
                        i.to_string(),
                        format!(
                            "Turn {i}: İST 猫. {}\n\n```text\nfind {i}\n```",
                            "left **bold** right ".repeat((seed * i) % 17)
                        ),
                    ),
                ]
            })
            .collect();
        let area = Rect::new(0, 0, cols, rows);
        let palette = Theme::by_id("blockether-dark").unwrap();
        let same_visible = |lazy: &TranscriptState, exact: &TranscriptState| {
            let mut a = Buffer::empty(area);
            let mut b = Buffer::empty(area);
            render_body(area, &mut a, lazy, palette);
            render_body(area, &mut b, exact, palette);
            assert_eq!(a, b, "seed {seed}");
            assert_eq!(body_hits(area, lazy), body_hits(area, exact));
            assert_eq!(inline_images(area, lazy), inline_images(area, exact));
        };
        let bar = |state: &TranscriptState| {
            let mut buf = Buffer::empty(area);
            if let Some(bar) = crate::shell::viewport::Bar::new(area, state) {
                bar.paint(&mut buf, palette);
            }
            buf
        };
        let init = |lazy: bool| {
            let mut state = TranscriptState {
                session: lazy.then(|| ("cold".into(), 1)),
                ..Default::default()
            };
            update(
                &mut state,
                TranscriptMsg::Resize {
                    columns: usize::from(cols),
                    rows: usize::from(rows),
                    answer_band: false,
                },
            );
            update(
                &mut state,
                TranscriptMsg::Replace {
                    bubbles: bubbles.clone(),
                    has_older: false,
                },
            );
            state
        };
        let (mut lazy, mut exact) = (init(true), init(false));
        estimate_test_history(&mut lazy);
        assert!(lazy.measuring());
        same_visible(&lazy, &exact);
        while exact.scroll.desired(exact.bottom()) > 0 {
            for state in [&mut lazy, &mut exact] {
                update(state, TranscriptMsg::ScrollUp(usize::from(rows)));
            }
            while exact.scroll.animating(exact.bottom()) {
                for state in [&mut lazy, &mut exact] {
                    update(state, TranscriptMsg::Tick);
                }
                lazy.prepare_scrollbar(area);
                same_visible(&lazy, &exact);
                assert_eq!(bar(&lazy), bar(&exact), "scroll thumb, seed {seed}");
            }
        }
        assert_eq!(lazy.scroll.desired(lazy.bottom()), 0);

        for query in [
            "i\u{307}st",
            "find",
            "left bold right",
            "no such text",
            "find 72",
        ] {
            let (mut lazy, mut exact) = (init(true), init(false));
            estimate_test_history(&mut lazy);
            assert!(lazy.measuring());
            same_visible(&lazy, &exact);
            for state in [&mut lazy, &mut exact] {
                update(state, TranscriptMsg::OpenFind);
                update(state, TranscriptMsg::FindQuery(query.into()));
            }
            assert_eq!(lazy.find.matches, exact.find.matches);
            assert!(
                lazy.measuring(),
                "cold Find settled the whole document for {query:?}"
            );
            assert_eq!(lazy.find.total, exact.find.total);
            same_visible(&lazy, &exact);
            // The real frame also paints the scrollbar and remaining-message chip.
            lazy.prepare_scrollbar(area);
            same_visible(&lazy, &exact);
            assert_eq!(bar(&lazy), bar(&exact), "Find, seed {seed}, {query:?}");
            assert_eq!(latest(area, &lazy), latest(area, &exact));
            for action in [FindAction::Next, FindAction::Previous, FindAction::Previous] {
                for state in [&mut lazy, &mut exact] {
                    update(state, TranscriptMsg::Find(action));
                }
                assert_eq!(lazy.find.index, exact.find.index);
                lazy.prepare_scrollbar(area);
                same_visible(&lazy, &exact);
                assert_eq!(bar(&lazy), bar(&exact), "Find {action:?}, seed {seed}");
                assert_eq!(latest(area, &lazy), latest(area, &exact));
            }
        }
    }
}

#[test]
fn parked_height_round_trips_during_warmup() {
    fn resize(state: &mut TranscriptState, columns: usize, rows: usize) {
        update(
            state,
            TranscriptMsg::Resize {
                columns,
                rows,
                answer_band: false,
            },
        );
    }

    fn check(lazy: &TranscriptState, exact: &TranscriptState, area: Rect, seed: usize) {
        let palette = Theme::by_id("blockether-dark").unwrap();
        let mut a = Buffer::empty(area);
        let mut b = Buffer::empty(area);
        render_body(area, &mut a, lazy, palette);
        render_body(area, &mut b, exact, palette);
        assert!(a == b, "paint: seed {seed}, {}x{}", area.width, area.height);
        assert_eq!(body_hits(area, lazy), body_hits(area, exact));
        assert_eq!(inline_images(area, lazy), inline_images(area, exact));
    }

    for seed in 1..=200 {
        let cols = if seed % 2 == 0 { 80 } else { 200 };
        let mut rng = seed as u64;
        let bubbles: Vec<_> = (0..100)
            .map(|i| {
                rng = rng.wrapping_mul(6364136223846793005).wrapping_add(1);
                let text = format!(
                    "Turn {i}: 猫. {}",
                    "**bold** right ".repeat((rng >> 32) as usize % 16)
                );
                if i % 3 == 0 {
                    Bubble::user(i.to_string(), text)
                } else {
                    Bubble::assistant(i.to_string(), text)
                }
            })
            .collect();
        let mut lazy = TranscriptState {
            session: Some(("height".into(), 1)),
            ..Default::default()
        };
        let mut exact = TranscriptState::default();
        for state in [&mut lazy, &mut exact] {
            resize(state, cols, 24);
            update(
                state,
                TranscriptMsg::Replace {
                    bubbles: bubbles.clone(),
                    has_older: false,
                },
            );
            if state.session.is_some() {
                estimate_test_history(state);
            }
            update(state, TranscriptMsg::ScrollUp(3));
            while state.scroll.animating(state.bottom()) {
                update(state, TranscriptMsg::Tick);
            }
        }
        for mid in [false, true] {
            if mid {
                for state in [&mut lazy, &mut exact] {
                    let row = state.lines.start(39 + seed % 14).unwrap();
                    update(state, TranscriptMsg::ScrollTo(row));
                }
            }
            for rows in [24, 32, 24, 16, 24] {
                assert!(lazy.measuring(), "seed {seed}, mid={mid}, rows={rows}");
                for state in [&mut lazy, &mut exact] {
                    resize(state, cols, rows);
                }
                lazy.warm_measurements(seed % 2 + 1);
                check(
                    &lazy,
                    &exact,
                    Rect::new(0, 0, cols as u16, rows as u16),
                    seed,
                );
            }
        }
    }
}

#[test]
fn a_parked_reading_line_survives_streaming_and_the_stored_receipt() {
    let mut state = TranscriptState::default();
    let answer = |inserted: &str| {
        format!(
            "Start.\n\n{inserted}This is the reading line.\n\n{}",
            "More answer below.\n\n".repeat(16)
        )
    };
    let mut live = Bubble::assistant("turn", answer(""));
    live.status = "running".into();
    let replace = |state: &mut TranscriptState, bubbles| {
        update(
            state,
            TranscriptMsg::Replace {
                bubbles,
                has_older: false,
            },
        );
    };
    update(
        &mut state,
        TranscriptMsg::Resize {
            columns: 80,
            rows: 8,
            answer_band: false,
        },
    );
    replace(&mut state, vec![live.clone()]);
    let reading = (0..state.line_count())
        .find(|&row| state.row_at(row).unwrap().text().trim() == "This is the reading line.")
        .unwrap();
    update(&mut state, TranscriptMsg::ScrollTo(reading));
    let first = |state: &TranscriptState| visible(state).next().unwrap().1.text();
    let expected = first(&state);
    live.text = answer("A new paragraph above.\n\nAnother one.\n\n");
    replace(&mut state, vec![live]);
    assert_eq!(first(&state), expected, "streaming");
    let receipt = json!({
        "turn_id": "turn", "status": "completed",
        "content": [{"type": "prose", "markdown": answer("")}],
    });
    let stored = Bubble::from_turn(&receipt, "session");
    assert_eq!(stored.len(), 1);
    replace(&mut state, stored);
    assert_eq!(
        first(&state),
        expected,
        "stored receipt removes the two paragraphs"
    );
}

#[test]
#[ignore = "manual latency benchmark"]
fn perf_heavy_transcript_input() {
    use std::{hint::black_box, time::Instant};

    let mut huge = Bubble::assistant("huge", "");
    huge.iterations
        .push(json!({"forms": [{"stdout": "tool result\n".repeat(100_000)}]}));
    let mut bubbles: Vec<_> = (0..100)
        .map(|i| Bubble::assistant(i.to_string(), format!("Turn {i}")))
        .collect();
    bubbles.insert(80, huge);
    let open = || {
        let mut state = TranscriptState {
            session: Some(("heavy".into(), 1)),
            ..Default::default()
        };
        state.folds.set_all(true);
        update(
            &mut state,
            TranscriptMsg::Resize {
                columns: 80,
                rows: 24,
                answer_band: false,
            },
        );
        update(
            &mut state,
            TranscriptMsg::Replace {
                bubbles: bubbles.clone(),
                has_older: false,
            },
        );
        state
    };
    let measure = |state: &mut TranscriptState, samples: &mut Vec<f64>| {
        let start = Instant::now();
        state.warm();
        update(state, TranscriptMsg::ScrollUp(1));
        update(state, TranscriptMsg::Tick);
        black_box(visible(state).count());
        samples.push(start.elapsed().as_secs_f64() * 1_000.0);
    };
    let summary = |name, samples: &mut [f64]| {
        samples.sort_by(f64::total_cmp);
        println!(
            "{name} ms: {:.3} [{:.3}, {:.3}]",
            samples[samples.len() / 2],
            samples[0],
            samples[samples.len() - 1]
        );
    };
    let mut warm = Vec::new();
    let mut switches = Vec::new();
    let mut tabs = [open(), open()];
    for i in 0..31 {
        measure(&mut tabs[0], &mut warm);
        measure(&mut tabs[i % 2], &mut switches);
    }
    summary("warm + wheel input + visible rows", &mut warm);
    summary(
        "alternating tab warm + wheel input + visible rows",
        &mut switches,
    );
}

/// Run in release mode, once per fixture and binary, with the benchmark lock held.
#[test]
#[ignore = "manual input latency benchmark"]
fn perf_input_frames() {
    use crossterm::event::{KeyModifiers, MouseButton, MouseEvent, MouseEventKind};
    use std::{hint::black_box, time::Instant};

    let fixture = std::env::var("VIS_TRANSCRIPT_LATENCY").unwrap_or_else(|_| "wheel".into());
    let turns = if fixture == "heavy" {
        100
    } else {
        std::env::var("VIS_TRANSCRIPT_BENCH_TURNS")
            .unwrap_or_else(|_| "2000".into())
            .parse::<usize>()
            .unwrap()
    };
    let mut bubbles: Vec<_> = (0..turns)
        .map(|i| {
            let text = if fixture == "heavy" {
                format!("Turn {i}")
            } else {
                format!(
                    "Turn {i}. {}",
                    "**Verbatim** [site](https://example.com) wraps at normal widths. ".repeat(4)
                )
            };
            Bubble::assistant(i.to_string(), text)
        })
        .collect();
    if fixture == "heavy" {
        let mut bubble = Bubble::assistant("huge", "");
        bubble
            .iterations
            .push(json!({"forms": [{"stdout": "tool result
".repeat(100_000)}]}));
        bubbles.insert(80, bubble);
    }
    let area = Rect::new(0, 0, 82, 25);
    let resize = |state: &mut TranscriptState, area| {
        let body = crate::shell::viewport::content(area);
        update(
            state,
            TranscriptMsg::Resize {
                columns: body.width.into(),
                rows: body.height.into(),
                answer_band: false,
            },
        );
    };
    let open = || {
        let mut state = TranscriptState {
            session: Some(("input".into(), 1)),
            ..Default::default()
        };
        state.folds.set_all(true);
        resize(&mut state, area);
        update(
            &mut state,
            TranscriptMsg::Replace {
                bubbles: bubbles.clone(),
                has_older: false,
            },
        );
        state
    };
    let mut runtime = crate::shell::runtime::Runtime::default();
    runtime.transcript.insert("input".into(), open());
    if fixture == "tabs" {
        runtime.transcript.insert("other".into(), open());
    }
    if fixture == "resize" {
        let state = runtime.transcript.get_mut("input").unwrap();
        state.finish_measurements();
        update(state, TranscriptMsg::ScrollTo(state.bottom() / 2));
    }
    let theme = Theme::by_id("blockether-dark").unwrap();
    let mut samples = Vec::new();
    for i in 0..31 {
        let sid = if fixture == "tabs" && i % 2 == 1 {
            "other"
        } else {
            "input"
        };
        let area = Rect {
            width: area.width + u16::from(fixture == "resize" && i % 2 == 0),
            ..area
        };
        let start = Instant::now();
        if fixture == "bar" {
            let button = MouseButton::Left;
            let kind = if i == 0 {
                MouseEventKind::Down(button)
            } else {
                MouseEventKind::Drag(button)
            };
            black_box(runtime.transcript_mouse(
                sid,
                area,
                MouseEvent {
                    kind,
                    column: area.right() - 2,
                    row: 10 + (i % 5),
                    modifiers: KeyModifiers::NONE,
                },
                1,
            ));
        }
        let state = runtime.transcript.get_mut(sid).unwrap();
        match fixture.as_str() {
            "resize" => resize(state, area),
            "midpoint" => {
                state.finish_measurements();
                let offset = if i % 2 == 0 {
                    state.bottom() / 2
                } else {
                    state.bottom()
                };
                update(state, TranscriptMsg::ScrollTo(offset));
            }
            "bar" => {}
            "wheel" | "tabs" | "heavy" => {
                update(state, TranscriptMsg::ScrollUp(1));
            }
            _ => panic!("unknown fixture {fixture}"),
        }
        update(state, TranscriptMsg::Tick);
        state.prepare_scrollbar(area);
        let body = crate::shell::viewport::content(area);
        let mut buffer = Buffer::empty(area);
        render_body(body, &mut buffer, state, theme);
        if let Some(bar) = crate::shell::viewport::Bar::new(area, state) {
            bar.paint(&mut buffer, theme);
        }
        black_box(body_hits(body, state));
        samples.push(start.elapsed().as_secs_f64() * 1_000.0);
        state.prefetch();
        state.warm();
    }
    println!("sample order {samples:?}");
    samples.sort_by(f64::total_cmp);
    let max = samples[samples.len() - 1];
    println!(
        "{fixture}/{turns} ms: {:.3} [{:.3}, {max:.3}]",
        samples[samples.len() / 2],
        samples[0]
    );
    if let Ok(limit) = std::env::var("VIS_TRANSCRIPT_BASELINE_MAX_MS") {
        let limit: f64 = limit.parse().unwrap();
        assert!(
            max <= limit + 2.0,
            "{fixture}: {max:.3} ms > baseline {limit:.3} ms + 2 ms"
        );
    }
}

#[test]
fn a_width_reflow_clamps_parked_intent_before_a_height_change() {
    let bubbles: Vec<_> = (0..100)
        .map(|i| {
            Bubble::assistant(
                i.to_string(),
                format!("Turn {i}. {}", "A marked reading sentence. ".repeat(12)),
            )
        })
        .collect();
    let resize = |s: &mut TranscriptState, columns, rows| {
        update(
            s,
            TranscriptMsg::Resize {
                columns,
                rows,
                answer_band: false,
            },
        );
        s.prepare_scrollbar(Rect::new(0, 0, columns as u16 + 2, rows as u16 + 1));
    };
    for (initial_rows, steps) in [
        (24, [(200, 24), (200, 10), (200, 24)]),
        (10, [(31, 24), (32, 24), (32, 10)]),
    ] {
        let mut lazy = TranscriptState {
            session: Some(("reflow".into(), 1)),
            ..Default::default()
        };
        let mut exact = TranscriptState::default();
        for state in [&mut lazy, &mut exact] {
            resize(state, 31, initial_rows);
            update(
                state,
                TranscriptMsg::Replace {
                    bubbles: bubbles.clone(),
                    has_older: false,
                },
            );
            let parked = state.bottom() - 2;
            update(state, TranscriptMsg::ScrollTo(parked));
        }
        let top = |s: &TranscriptState| visible(s).next().unwrap().1.text();
        let anchor = |s: &TranscriptState| s.lines.bubble_at(s.scroll.displayed(s.bottom()));
        for (columns, rows) in steps {
            resize(&mut lazy, columns, rows);
            resize(&mut exact, columns, rows);
            assert_eq!(
                anchor(&lazy),
                anchor(&exact),
                "{columns}x{rows}: {:?}, {:?}",
                top(&lazy),
                top(&exact)
            );
        }
    }
}
