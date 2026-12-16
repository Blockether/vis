use crate::{render_check, workspace};

use crossterm::event::{KeyCode as K, KeyEvent, KeyModifiers as M};
use ratatui::{Terminal, backend::TestBackend, layout::Rect, style::Style};
use serde_json::{Value, json};
use std::{collections::BTreeMap, path::Path};
use vis_tui::composer::{
    self, ComposerEffect as Effect, ComposerMsg as Msg, ComposerState, attachments,
    editor::{Edit, Editor},
    keymap::{Action, BUILTIN, Group, Keymap},
    paste, queue, suggest, update,
};
use vis_tui_theme::Theme;

fn key(code: K, mods: M) -> Msg {
    Msg::Key(KeyEvent::new(code, mods))
}
fn walk_key(s: &str) -> Msg {
    match s {
        "left" => key(K::Left, M::NONE),
        "right" => key(K::Right, M::NONE),
        "backspace" => key(K::Backspace, M::NONE),
        "newline" => key(K::Enter, M::SHIFT),
        "escape" => key(K::Esc, M::NONE),
        "home" => key(K::Home, M::NONE),
        "end" => key(K::End, M::NONE),
        _ => {
            let (mods, letter) = s.split_once('-').map_or((M::NONE, s), |(m, l)| {
                (if m == "C" { M::CONTROL } else { M::ALT }, l)
            });
            key(K::Char(letter.chars().next().unwrap()), mods)
        }
    }
}
fn walk(text: &str, keys: &[&str]) -> ComposerState {
    let mut state = ComposerState::default();
    update(&mut state, Msg::ReplaceText(text.to_owned()));
    for key in keys {
        update(&mut state, walk_key(key));
    }
    state
}
fn str_key<'a>(v: &'a Value, k: &str) -> &'a str {
    v[k].as_str().unwrap_or_default()
}
fn values(v: &Value) -> &[Value] {
    v.as_array().map(Vec::as_slice).unwrap_or_default()
}
fn renamed(v: &Value) -> Value {
    let mut v = v.clone();
    if let Some(obj) = v.as_object_mut() {
        let changes: Vec<_> = obj
            .keys()
            .filter(|k| k.contains('-') || k.ends_with('?'))
            .cloned()
            .collect();
        for k in changes {
            let data = obj.remove(&k).unwrap();
            obj.insert(k.trim_end_matches('?').replace('-', "_"), data);
        }
    }
    v
}
fn attach(v: &Value) -> attachments::Attachment {
    let mut v = renamed(v);
    if let Some(n) = v["image_number"].as_u64() {
        v["reference"] = json!(paste::image_reference(n));
    }
    attachments::Attachment::from_wire(&v)
}
fn draft(v: &Value) -> ComposerState {
    let raw = &v["input"];
    let lines: Vec<_> = values(&raw["lines"])
        .iter()
        .filter_map(Value::as_str)
        .collect();
    let row = raw["crow"].as_u64().unwrap_or(0) as usize;
    let offset = lines[..row].iter().map(|l| l.len() + 1).sum::<usize>()
        + raw["ccol"].as_u64().unwrap_or(0) as usize;
    let mut state = walk(&lines.join("\n"), &[]);
    state.editor.set_caret(offset, false);
    state.attachments = values(&v["attachments"]).iter().map(attach).collect();
    if v["attachment-focus?"] == true {
        state.attachment_focus = Some(v["attachment-index"].as_u64().unwrap_or(0) as usize);
    }
    state
}

#[test]
fn composer_walks_keep_prompt_and_queue_controls_visible() {
    let root = workspace::current_workspace()
        .unwrap()
        .join("apps/vis-tui/fixtures/composer/inputs");
    let mut paths: Vec<_> = std::fs::read_dir(root)
        .unwrap()
        .map(|p| p.unwrap().path())
        .collect();
    paths.sort();
    assert_eq!(paths.len(), 20);
    for path in &paths {
        let input: Value = serde_json::from_slice(&std::fs::read(path).unwrap()).unwrap();
        let name = path.file_stem().unwrap().to_str().unwrap();
        for cols in [26, 130] {
            for palette in Theme::all() {
                let rows = 14;
                let mut term = Terminal::new(TestBackend::new(cols, rows)).unwrap();
                term.draw(|f| {
                    let mut state = walk(
                        str_key(&input, "text"),
                        &values(&input["keys"])
                            .iter()
                            .filter_map(Value::as_str)
                            .collect::<Vec<_>>(),
                    );
                    let bg = Style::default()
                        .fg(palette.color("text-fg"))
                        .bg(palette.color("terminal-bg"));
                    let area = f.area();
                    let buf = f.buffer_mut();
                    for cell in &mut buf.content {
                        cell.set_style(bg);
                    }
                    match str_key(&input, "kind") {
                        "prompt" => {
                            composer::render(Rect::new(0, 0, cols, 6), buf, &state, palette)
                        }
                        "rail" => {
                            state = draft(&input["draft"]);
                            let h = composer::attachment_height(state.attachments.len()) as u16;
                            composer::render_attachments(
                                Rect::new(0, 0, cols, h),
                                buf,
                                &state,
                                palette,
                            );
                            composer::render(Rect::new(0, h, cols, 6), buf, &state, palette);
                        }
                        "queue" => {
                            let q = &input["queue"];
                            let pending = values(&q["pending"])
                                .iter()
                                .map(|r| queue::Row::from_wire(&renamed(r)))
                                .collect::<Vec<_>>();
                            let pause = q["paused"].is_object().then(|| queue::Pause {
                                held: q["paused"]["held"].as_u64(),
                                reason: q["paused"]["reason"].as_str().map(str::to_owned),
                            });
                            let focus = q["focus"].is_object().then(|| queue::Focus {
                                index: q["focus"]["index"].as_u64().unwrap() as usize,
                                marked: values(&q["focus"]["marked"])
                                    .iter()
                                    .filter_map(|s| s.as_str().map(str::to_owned))
                                    .collect(),
                                undo: q["focus"]["undo?"] == true,
                            });
                            queue::render(
                                area,
                                buf,
                                queue::Tray {
                                    rows: &pending,
                                    focus: focus.as_ref(),
                                    pause: pause.as_ref(),
                                    running: q["running?"] == true,
                                    session_id: str_key(q, "session-id"),
                                    under_team: false,
                                },
                                palette,
                                &BUILTIN,
                                palette.color("queue-button-bg"),
                            );
                        }
                        kind @ ("slash" | "files") => {
                            state.commands = values(&input["commands"]).to_vec();
                            if kind == "files" {
                                let (query, _) = suggest::mention_at(state.editor.text()).unwrap();
                                let query = query.to_owned();
                                update(
                                    &mut state,
                                    Msg::FileResults {
                                        query,
                                        rows: values(&input["files"]).iter().map(renamed).collect(),
                                    },
                                );
                            }
                            update(
                                &mut state,
                                Msg::MoveSuggestion(input["selected"].as_i64().unwrap() as isize),
                            );
                            composer::render_suggestions(
                                Rect::new(0, 0, cols, 8),
                                buf,
                                &state.suggestions(),
                                palette,
                            );
                            composer::render(Rect::new(0, 8, cols, 6), buf, &state, palette);
                        }
                        kind => panic!("Invalid surface: {kind}"),
                    }
                })
                .unwrap();
                let expected: &[&str] = match name {
                    "bash" => &["bash", "git status"],
                    "files" => &["Files", "src/main.rs"],
                    "files-scroll" => &["Files", "src/file"],
                    "overflow" => &["more", "seven"],
                    "queue-breaker" | "queue-held" => &["QUEUED", "paused", "/help"],
                    "queue-focus" | "queue-marked" | "queue-running" | "queue-single" => {
                        &["QUEUED", "/help"]
                    }
                    "queue-preview" => &["QUEUED", "screenshot"],
                    "rail-second" | "rail-unfocused" | "review" => &["Attachments", "Remove"],
                    "slash" => &["Slash commands", "/reload"],
                    "unicode" => &["á", "中"],
                    "walk" => &["one !", "atbhree"],
                    "clear" | "empty" => &["──"],
                    "queue-empty" => {
                        assert!(
                            render_check::rows(term.backend().buffer())
                                .iter()
                                .all(|row| row.trim().is_empty())
                        );
                        &[]
                    }
                    _ => panic!("Unknown composer case: {name}"),
                };
                render_check::assert_text(term.backend().buffer(), name, expected);
            }
        }
    }
}

#[test]
fn editor_emacs_motion_delete_transpose_and_boundaries() {
    let state = walk("abc def", &["C-a", "M-f", "M-f", "M-b", "C-w", "C-t"]);
    assert_eq!(state.editor.text(), "def");
    let mut editor = Editor::from_text("abc\nlong line");
    editor.edit(Edit::PreviousLine, false);
    assert_eq!(editor.caret(), 3);
    editor.edit(Edit::KillEnd, false);
    assert_eq!(editor.text(), "abclong line");
    editor.edit(Edit::KillStart, false);
    assert_eq!(editor.text(), "long line");
    editor.set_caret(0, false);
    editor.edit(Edit::Right, true);
    assert_eq!(editor.selected_text(), Some("l"));
    editor.insert("L");
    assert_eq!(editor.text(), "Long line");
}

#[test]
fn abort_prefix_submit_and_history_effects() {
    let mut state = walk("draft", &["C-x", "C-g"]);
    assert_eq!(state.editor.text(), "draft");
    update(&mut state, walk_key("C-x"));
    update(&mut state, walk_key("q"));
    assert_eq!(update(&mut state, walk_key("2")), vec![Effect::QueueRow(1)]);
    assert_eq!(state.editor.text(), "draft");
    assert_eq!(
        update(&mut state, key(K::Up, M::NONE)),
        vec![Effect::HistoryPrevious]
    );
    assert!(
        matches!(update(&mut state,key(K::Enter,M::CONTROL)).as_slice(),[Effect::Submit(s)] if s.text == "draft")
    );
    update(&mut state, key(K::Enter, M::ALT));
    assert_eq!(state.editor.text(), "draft\n");
    assert_eq!(update(&mut state, walk_key("C-c")), vec![Effect::Clear]);
    assert_eq!(update(&mut state, walk_key("C-c")), vec![Effect::Quit]);
    assert_eq!(update(&mut state, walk_key("C-g")), vec![Effect::Cancel]);
}

#[test]
fn pastes_are_atomic_and_expanded_only_when_submitted() {
    let mut state = walk("before ", &[]);
    assert!(!paste::use_placeholder(&"a".repeat(80)));
    assert!(paste::use_placeholder(&"a".repeat(81)));
    assert!(paste::use_placeholder("\n"));
    let body = "prefix\r\n$literal\\path";
    assert_eq!(
        update(&mut state, Msg::BracketedPaste(body.to_owned())),
        vec![Effect::ResolvePaste(body.to_owned())]
    );
    update(&mut state, Msg::PasteText(body.to_owned()));
    assert!(
        state
            .editor
            .text()
            .starts_with("before [Pasted #1: 2 lines,")
    );
    assert!(
        matches!(update(&mut state,key(K::Enter,M::NONE)).as_slice(),[Effect::Submit(s)] if s.text == "before prefix\n$literal\\path")
    );
    update(&mut state, walk_key("backspace"));
    assert_eq!(state.editor.text(), "before ");
    assert_eq!(
        paste::expand(
            "[IMAGE #1] [Pasted #1: 1 line, 9 B]",
            &BTreeMap::from([(1, "/tmp/shot.png".to_owned())])
        ),
        "[IMAGE #1] \n/tmp/shot.png\n"
    );
}

#[test]
fn command_ranking_and_completion() {
    let commands = vec![
        json!({"id":"telemetry","doc":"re trace"}),
        json!({"id":"reset"}),
        json!({"id":"reload"}),
        json!({"id":"skill:report"}),
    ];
    assert_eq!(
        suggest::slash(" /re", &commands, 20, 10)
            .iter()
            .map(|r| r.name.as_str())
            .collect::<Vec<_>>(),
        ["reload", "reset", "skill:report", "telemetry"]
    );
    assert_eq!(suggest::slash("/", &commands, 0, 10).len(), 3);
    assert!(suggest::slash("/reset ", &commands, 0, 10).is_empty());
    assert!(suggest::slash("//re", &commands, 0, 10).is_empty());
    assert_eq!(
        suggest::exact(" /RELOAD now", &commands).map(|(_, a)| a),
        Some("now".to_owned())
    );
    let mut state = walk("/re", &[]);
    state.commands = commands;
    update(&mut state, key(K::Down, M::NONE));
    update(&mut state, key(K::Enter, M::NONE));
    assert_eq!(state.editor.text(), "/reset ");
}

#[test]
fn file_trigger_completion_and_stale_gateway_results() {
    for literal in ["user@host", "@@foo", "@foo ", "ordinary"] {
        assert!(suggest::mention_at(literal).is_none());
    }
    assert_eq!(
        suggest::mention_at("on two lines\n@sr"),
        Some(("sr", 13..16))
    );
    let mut state = walk("edit @sr suffix", &[]);
    state.editor.set_caret(8, false);
    update(
        &mut state,
        Msg::FileResults {
            query: "old".to_owned(),
            rows: vec![json!({"path":"wrong"})],
        },
    );
    assert!(state.suggestions().is_empty());
    update(
        &mut state,
        Msg::FileResults {
            query: "sr".to_owned(),
            rows: vec![
                json!({"path":"src/with spaces.rs","status_label":"modified","age_label":"now"}),
            ],
        },
    );
    assert_eq!(state.suggestions()[0].description, "now · M");
    update(&mut state, key(K::Tab, M::NONE));
    assert_eq!(state.editor.text(), "edit @\"src/with spaces.rs\"  suffix");
}

#[test]
fn structural_and_extension_bindings_come_from_the_contract() {
    assert_eq!(BUILTIN.chord("delete-session").as_deref(), Some("C-x s d"));
    assert_eq!(
        BUILTIN.chord("queue-send-all-now").as_deref(),
        Some("C-x q s")
    );
    assert_eq!(BUILTIN.row_chord("queue", 9).as_deref(), Some("C-x q 9"));
    let map = Keymap::from_wire(&[
        json!({"key":"r","command":"/direct"}),
        json!({"key":"x","command":"/deploy","group":"Release"}),
        json!({"key":"X","run":true,"extension":"release-tool","group":"Release"}),
        json!({"key":"m","action":"archive-session","group":"MODEL"}),
        json!({"key":"x","command":"/taken","group":"release"}),
        json!({"key":"1","command":"/bad"}),
        json!({"key":" ","command":"/bad"}),
        json!({"key":"z","action":"bad"}),
    ]);
    assert_eq!(map.refused.len(), 4);
    let group = map.subgroup('e').unwrap();
    assert_eq!(group, Group::Extension("release".to_owned()));
    assert_eq!(
        map.lookup(Some(&group), 'x').map(|b| &b.action),
        Some(&Action::Command("/deploy".to_owned()))
    );
    assert!(matches!(
        map.lookup(Some(&group), 'X').map(|b| &b.action),
        Some(Action::Run(_))
    ));
    assert_eq!(map.chord("archive-session").as_deref(), Some("C-x m m"));
    assert!(map.chord("cycle-model").is_none());
}

fn sample_image(id: &str) -> attachments::Attachment {
    attachments::Attachment {
        id: id.to_owned(),
        filename: format!("{id}.png"),
        media_type: "image/png".to_owned(),
        ..Default::default()
    }
}

#[test]
fn ctrl_a_then_backspace_clears_the_whole_draft() {
    let mut state = walk("zażółć\nnext", &[]);
    update(
        &mut state,
        Msg::AcceptAttachments(vec![sample_image("first"), sample_image("second")]),
    );
    update(&mut state, Msg::PasteText("one\ntwo".to_owned()));
    state.editor.set_caret(2, false);
    update(&mut state, key(K::Char('a'), M::CONTROL));
    assert_eq!(state.editor.selected_text(), Some(state.editor.text()));
    update(&mut state, key(K::Backspace, M::NONE));
    assert!(state.editor.is_empty());
    assert!(state.attachments.is_empty());
    assert!(state.pastes.is_empty());
}

#[test]
fn ctrl_a_then_backspace_clears_a_file_without_text() {
    let mut state = walk("", &[]);
    let file = attachments::Attachment {
        media_type: "application/pdf".to_owned(),
        ..sample_image("document")
    };
    update(&mut state, Msg::AcceptAttachments(vec![file]));
    update(&mut state, key(K::Char('a'), M::CONTROL));
    update(&mut state, key(K::Backspace, M::NONE));
    assert!(state.attachments.is_empty());
}

#[test]
fn rail_labels_focus_and_image_ownership() {
    let mut state = walk("abc[IMAGE #4]", &[]);
    update(
        &mut state,
        Msg::AcceptAttachments(vec![sample_image("first"), sample_image("second")]),
    );
    assert_eq!(state.editor.text(), "abc[IMAGE #4][IMAGE #5] [IMAGE #6]");
    update(&mut state, Msg::FocusAttachments);
    update(&mut state, key(K::Up, M::NONE));
    assert_eq!(state.attachment_focus, Some(1));
    assert_eq!(
        update(&mut state, key(K::Enter, M::NONE)),
        vec![Effect::InspectAttachment("second".to_owned())]
    );
    update(&mut state, key(K::Delete, M::NONE));
    assert_eq!(state.editor.text(), "abc[IMAGE #4][IMAGE #5] ");
    assert_eq!(state.image_counter, 6);
    assert_eq!(
        composer::attachment_label(&state.attachments[0]),
        "Image #5"
    );
    update(&mut state, key(K::Esc, M::NONE));
    let at = state.editor.caret();
    state.editor.insert("[IMAGE #5]");
    update(&mut state, walk_key("backspace"));
    assert_eq!(state.attachments.len(), 1);
    assert_eq!(state.editor.caret(), at);
    update(&mut state, Msg::RemoveAttachment("first".to_owned()));
    assert_eq!(state.editor.text(), "abc[IMAGE #4] ");
    assert_eq!(state.image_counter, 0);
    update(
        &mut state,
        Msg::AcceptAttachments(vec![sample_image("next")]),
    );
    assert_eq!(state.attachments[0].image_number, Some(5));
    let zip = attachments::Attachment {
        media_type: "application/x-zip-compressed".to_owned(),
        filename: "archive.zip".to_owned(),
        size: 2048,
        ..Default::default()
    };
    assert_eq!(
        composer::attachment_label(&zip),
        "ZIP  archive.zip  ·  2.0 KB"
    );
}

#[test]
fn queue_restore_rebases_only_owned_references() {
    let mut state = walk("first [IMAGE #1] [IMAGE #3]", &[]);
    state.attachments = vec![attachments::Attachment {
        image_number: Some(1),
        ..sample_image("first")
    }];
    state.image_counter = 1;
    let restore = composer::Submission {
        visible: "other [IMAGE #1] [IMAGE #2]".to_owned(),
        text: "other [IMAGE #1] [IMAGE #2]".to_owned(),
        attachments: vec![attachments::Attachment {
            image_number: Some(1),
            ..sample_image("other")
        }],
        pastes: BTreeMap::new(),
        paste_counter: 0,
        image_counter: 1,
    };
    update(&mut state, Msg::RestoreQueued(vec![restore]));
    assert_eq!(
        state.editor.text(),
        "first [IMAGE #1] [IMAGE #3]\n\nother [IMAGE #4] [IMAGE #2]"
    );
    assert_eq!(state.image_counter, 4);
    assert_eq!(state.attachments[1].image_number, Some(4));
}

#[test]
fn queue_controls_use_only_markable_gateway_rows() {
    let mut rows = vec![
        queue::Row {
            text: "first".to_owned(),
            turn_id: Some("t1".to_owned()),
            ..Default::default()
        },
        queue::Row {
            text: "/help".to_owned(),
            turn_id: Some("t2".to_owned()),
            ..Default::default()
        },
        queue::Row {
            text: "local".to_owned(),
            unsent: true,
            ..Default::default()
        },
        queue::Row {
            text: "last".to_owned(),
            turn_id: Some("t3".to_owned()),
            deliver: queue::Delivery::NextIteration,
            ..Default::default()
        },
    ];
    let style = vis_tui_theme::Theme::by_id("vis-dark").unwrap();
    let area = Rect::new(0, 0, 130, 12);
    let mut buf = ratatui::buffer::Buffer::empty(area);
    let draw = |buf: &mut _, rows: &[queue::Row]| {
        queue::render(
            area,
            buf,
            queue::Tray {
                rows,
                session_id: "s1",
                running: true,
                ..Default::default()
            },
            style,
            &BUILTIN,
            style.zebra_bg(style.zebra_bg(style.color("terminal-bg"))),
        )
    };
    let sends = |hits: &[queue::Hit]| {
        hits.iter()
            .filter_map(|h| match &h.action {
                queue::Control::Send {
                    turn_id, deliver, ..
                } => Some((turn_id.clone(), *deliver)),
                _ => None,
            })
            .collect::<Vec<_>>()
    };
    let hits = draw(&mut buf, &rows);
    // Only accepted message rows offer send controls. The marked row sends later.
    assert_eq!(
        sends(&hits),
        [
            ("t1".to_owned(), queue::Delivery::NextIteration),
            ("t3".to_owned(), queue::Delivery::TurnEnd),
        ]
    );
    // An unfocused queue has no per-row edit or remove control.
    assert!(!hits.iter().any(|h| matches!(
        h.action,
        queue::Control::EditRow { .. } | queue::Control::Remove { .. }
    )));
    assert!(
        hits.iter()
            .any(|h| matches!(h.action, queue::Control::SendAll { .. }))
    );
    rows[0].deliver = queue::Delivery::NextIteration;
    let hits = draw(&mut buf, &rows);
    assert!(
        !hits
            .iter()
            .any(|h| matches!(h.action, queue::Control::SendAll { .. }))
    );
    assert_eq!(sends(&hits).len(), 2);
    assert_eq!(
        queue::preview(&queue::Row {
            text: "/tmp/drop.png\nLOOK AT THIS".to_owned(),
            ..Default::default()
        }),
        "drop.png LOOK AT THIS"
    );
    // Resume belongs in the existing header.
    let pause = queue::Pause {
        held: Some(2),
        reason: Some("turn_failed".into()),
    };
    let held = queue::render(
        area,
        &mut buf,
        queue::Tray {
            rows: &rows,
            session_id: "s1",
            pause: Some(&pause),
            ..Default::default()
        },
        style,
        &BUILTIN,
        style.zebra_bg(style.zebra_bg(style.color("terminal-bg"))),
    );
    let resume = held
        .iter()
        .find(|h| {
            h.action
                == queue::Control::Resume {
                    session_id: "s1".to_owned(),
                }
        })
        .expect("Continue queue control");
    let line: String = (0..130)
        .map(|x| buf[(x, resume.bounds.y)].symbol().to_owned())
        .collect();
    assert!(
        line.contains("QUEUED · 4 · paused ›") && !line.contains("Continue queue"),
        "{line}"
    );
    let key = |k, m| queue::focus_event(KeyEvent::new(k, m));
    assert_eq!(key(K::Char('c'), M::NONE), Some(queue::QueueInput::Resume));
    assert_eq!(key(K::Up, M::SHIFT), Some(queue::QueueInput::Reorder(-1)));
    assert_eq!(key(K::Char('u'), M::NONE), Some(queue::QueueInput::Undo));
    assert_eq!(
        key(K::Char('2'), M::NONE),
        Some(queue::QueueInput::Select(1))
    );
    assert_eq!(
        key(K::Char('s'), M::NONE),
        Some(queue::QueueInput::Deliver(queue::Delivery::NextIteration))
    );
}

struct Scratch(std::path::PathBuf);
impl Scratch {
    fn new() -> Self {
        static ID: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
        let id = ID.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        let path =
            std::env::temp_dir().join(format!("vis-composer-test-{}-{id}", std::process::id()));
        std::fs::create_dir(&path).unwrap();
        Self(path)
    }
}
impl Drop for Scratch {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

#[test]
fn intake_contract_sniffs_bytes_deduplicates_and_never_sends_paths() {
    use attachments::{Capability, Intake};
    use std::{fs, io::Write};
    use zip::write::SimpleFileOptions;
    let temp = Scratch::new();
    let root = temp.0.as_path();
    let docx = root.join("document.dat");
    let other = root.join("not-word.docx");
    let make_zip = |path: &Path, word: bool| {
        let mut zip = zip::ZipWriter::new(fs::File::create(path).unwrap());
        zip.start_file(
            "pad.bin",
            SimpleFileOptions::default().compression_method(zip::CompressionMethod::Stored),
        )
        .unwrap();
        zip.write_all(&[0; 68000]).unwrap();
        zip.start_file(
            "[Content_Types].xml",
            SimpleFileOptions::default().compression_method(zip::CompressionMethod::Deflated),
        )
        .unwrap();
        let registry = if word {
            "application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"
        } else {
            "application/xml"
        };
        zip.write_all(registry.as_bytes()).unwrap();
        zip.finish().unwrap();
    };
    make_zip(&docx, true);
    make_zip(&other, false);
    let pdf = root.join("report with spaces.pdf");
    fs::write(&pdf, b"%PDF-1.6\n").unwrap();
    let ndjson = root.join("machine.log");
    fs::write(&ndjson, b"{\"event\":1}\n{\"event\":2}\n").unwrap();
    let limits = json!({"features":{"attachments":{"max_files":8,"max_file_bytes":102400,"media_types":["application/pdf","application/x-ndjson","application/vnd.openxmlformats-officedocument.wordprocessingml.document","application/zip","audio/wav"]}}});
    let cap = Capability::from_wire(&limits).unwrap();
    assert!(!cap.media_types.contains("audio/wav"));
    let result = attachments::admit(
        Some(&cap),
        &[],
        &[
            docx.clone(),
            other.clone(),
            pdf.clone(),
            ndjson,
            pdf.clone(),
        ],
    );
    assert_eq!(
        result
            .added
            .iter()
            .map(|a| a.media_type.as_str())
            .collect::<Vec<_>>(),
        [
            "application/vnd.openxmlformats-officedocument.wordprocessingml.document",
            "application/zip",
            "application/pdf",
            "application/x-ndjson"
        ]
    );
    assert_eq!(
        result.rejected,
        ["report with spaces.pdf: already attached"]
    );
    let wire = result.added[2].inline_payload().unwrap();
    assert!(wire.get("path").is_none());
    assert_eq!(wire["filename"], "report with spaces.pdf");
    assert_eq!(
        attachments::Attachment::from_wire(&wire).id,
        result.added[2].id
    );
    assert!(
        matches!(attachments::bracketed_paste("\"report with spaces.pdf\" not-word.docx".to_owned(),root,root,None,Some(&cap),&[]),Intake::Files(a) if a.added.len() == 2)
    );
    assert!(matches!(
        attachments::bracketed_paste(
            "\"report with spaces.pdf\" missing".to_owned(),
            root,
            root,
            None,
            Some(&cap),
            &[]
        ),
        Intake::Text(_)
    ));
    assert!(matches!(
        attachments::picker_selection(None, Some(&cap), &[]),
        Intake::Unhandled
    ));
    assert_eq!(
        attachments::typed_path_items(Some(&cap), &docx.to_string_lossy(), root, root)[0].label,
        "document.dat"
    );
    assert!(attachments::typed_path_items(Some(&cap), "query", root, root).is_empty());
    assert_eq!(attachments::admit(None, &[], &[pdf]).rejected.len(), 1);
}

// User report: on a short terminal the queue tray was cut at the bottom. Later rows and
// the focused row left the screen with no sign that they were still queued.
#[test]
fn a_short_queue_tray_keeps_the_focused_row_and_counts_the_rest() {
    let rows: Vec<_> = (1..=6)
        .map(|n| queue::Row {
            text: format!("row {n}"),
            turn_id: Some(format!("t{n}")),
            ..Default::default()
        })
        .collect();
    let style = vis_tui_theme::Theme::by_id("vis-dark").unwrap();
    let paint = |height: u16, focus: Option<&queue::Focus>| {
        let area = Rect::new(0, 0, 80, height);
        let mut buf = ratatui::buffer::Buffer::empty(area);
        queue::render(
            area,
            &mut buf,
            queue::Tray {
                rows: &rows,
                session_id: "s1",
                focus,
                ..Default::default()
            },
            style,
            &BUILTIN,
            style.color("terminal-bg"),
        );
        (0..height)
            .map(|y| {
                (0..80)
                    .map(|x| buf[(x, y)].symbol().to_owned())
                    .collect::<String>()
            })
            .collect::<Vec<_>>()
            .join("\n")
    };
    let short = paint(9, None);
    assert!(
        short.contains("row 3") && !short.contains("row 4"),
        "{short}"
    );
    assert!(short.contains("… 3 more queued"), "{short}");
    assert!(short.contains("──"), "{short}");
    let last = queue::Focus {
        index: 5,
        ..Default::default()
    };
    let focused = paint(7, Some(&last));
    assert!(focused.contains("row 6"), "{focused}");
    let tiny = paint(2, None);
    assert!(tiny.contains("QUEUED · 6"), "{tiny}");
}

fn tray_text(tray: queue::Tray<'_>, cols: u16) -> (String, Vec<queue::Hit>) {
    let style = vis_tui_theme::Theme::by_id("vis-dark").unwrap();
    let height = queue::height(tray) as u16;
    let area = Rect::new(0, 0, cols, height.max(1));
    let mut buf = ratatui::buffer::Buffer::empty(area);
    let hits = queue::render(
        area,
        &mut buf,
        tray,
        style,
        &BUILTIN,
        style.color("terminal-bg"),
    );
    let text = (0..area.height)
        .map(|y| {
            (0..cols)
                .map(|x| buf[(x, y)].symbol().to_owned())
                .collect::<String>()
        })
        .collect::<Vec<_>>()
        .join("\n");
    (text, hits)
}

// User report: a queued message with only a picture showed an empty row.
#[test]
fn a_queued_row_with_only_attachments_shows_their_names() {
    let rows = [
        queue::Row {
            turn_id: Some("t1".into()),
            attachments: vec!["shot.png".into(), "plan.jpg".into()],
            ..Default::default()
        },
        queue::Row {
            turn_id: Some("t2".into()),
            ..Default::default()
        },
    ];
    let (text, _) = tray_text(
        queue::Tray {
            rows: &rows,
            session_id: "s1",
            ..Default::default()
        },
        80,
    );
    assert!(text.contains("shot.png, plan.jpg"), "{text}");
    assert!(text.contains("(empty)"), "{text}");
}

#[test]
fn a_paused_queue_with_no_rows_takes_no_space() {
    let pause = queue::Pause {
        held: Some(0),
        reason: Some("turn_failed".into()),
    };
    let tray = queue::Tray {
        rows: &[],
        session_id: "s1",
        pause: Some(&pause),
        ..Default::default()
    };
    assert_eq!(queue::height(tray), 0);
}

// The Java queue uses row buttons at rest and keyboard controls while focused.
#[test]
fn queue_focus_keeps_edit_remove_and_delivery_keys() {
    let rows = [queue::Row {
        text: "check the logs".into(),
        turn_id: Some("t1".into()),
        ..Default::default()
    }];
    let focus = queue::Focus::default();
    let tray = |focus| queue::Tray {
        rows: &rows,
        focus,
        running: true,
        session_id: "s1",
        ..Default::default()
    };
    let (text, hits) = tray_text(tray(None), 100);
    assert!(text.contains("Send (C-x q 1)"), "{text}");
    assert!(
        hits.iter()
            .any(|h| matches!(h.action, queue::Control::Focus { index: 0, .. }))
    );
    let (text, _) = tray_text(tray(Some(&focus)), 130);
    for key in [
        "Enter edit",
        "Del remove",
        "s send now",
        "l send later",
        "Esc back",
    ] {
        assert!(text.contains(key), "{text}");
    }
}

// The Java frame keeps square corners and a blank row before the prompt.
#[test]
fn queue_band_rules_and_prompt_gap_survive_themes_and_focus() {
    let rows = [queue::Row {
        text: "queued message".into(),
        turn_id: Some("t1".into()),
        ..Default::default()
    }];
    let focus = queue::Focus::default();
    for palette in Theme::all() {
        for cols in [26, 90, 130] {
            for focused in [false, true] {
                let tray = queue::Tray {
                    rows: &rows,
                    focus: focused.then_some(&focus),
                    running: true,
                    ..Default::default()
                };
                let h = queue::height(tray) as u16;
                let mut buf = ratatui::buffer::Buffer::empty(Rect::new(0, 0, cols, h + 3));
                queue::render(
                    Rect::new(0, 0, cols, h),
                    &mut buf,
                    tray,
                    palette,
                    &BUILTIN,
                    palette.color("terminal-bg"),
                );
                composer::render(
                    Rect::new(0, h, cols, 3),
                    &mut buf,
                    &ComposerState::default(),
                    palette,
                );
                let text = render_check::rows(&buf);
                assert!(text[2].contains("QUEUED · 1"));
                assert_eq!(buf[(3, 2)].bg, palette.color("dialog-title-bg"));
                assert_eq!(buf[(3, 2)].fg, palette.color("dialog-title-fg"));
                assert!(text[1].trim().starts_with("┌─"));
                assert!(text[3].contains("queued"));
                assert!(text[usize::from(h - 2)].trim().starts_with("└─"));
                assert!(text[usize::from(h - 1)].trim().is_empty());
                assert!(text[usize::from(h)].contains("──"));
                assert!(!text.iter().any(|r| r.contains(['╭', '╮', '╰', '╯'])));
            }
        }
    }
}

#[test]
fn java_queue_reference_frames() {
    let root = workspace::current_workspace()
        .unwrap()
        .join("apps/vis-tui/fixtures/java-reference");
    for name in [
        "queue-running",
        "queue-marked",
        "queue-focus",
        "queue-single",
    ] {
        let input: Value = serde_json::from_slice(
            &std::fs::read(root.join(format!("inputs/{name}.json"))).unwrap(),
        )
        .unwrap();
        let q = &input["queue"];
        let rows: Vec<_> = values(&q["pending"])
            .iter()
            .map(|r| queue::Row::from_wire(&renamed(r)))
            .collect();
        let focus = q["focus"].is_object().then(|| queue::Focus {
            index: q["focus"]["index"].as_u64().unwrap() as usize,
            marked: values(&q["focus"]["marked"])
                .iter()
                .filter_map(|s| s.as_str().map(str::to_owned))
                .collect(),
            undo: q["focus"]["undo?"] == true,
        });
        for cols in [130] {
            for id in ["vis-light", "vis-dark"] {
                let palette = Theme::by_id(id).unwrap();
                let area = Rect::new(0, 0, cols, 14);
                let mut buf = ratatui::buffer::Buffer::empty(area);
                for cell in &mut buf.content {
                    cell.set_style(
                        Style::default()
                            .fg(palette.color("text-fg"))
                            .bg(palette.color("terminal-bg")),
                    );
                }
                queue::render(
                    area,
                    &mut buf,
                    queue::Tray {
                        rows: &rows,
                        focus: focus.as_ref(),
                        running: q["running?"] == true,
                        session_id: "s1",
                        ..Default::default()
                    },
                    palette,
                    &BUILTIN,
                    palette.zebra_bg(palette.zebra_bg(palette.color("terminal-bg"))),
                );
                let grid = vis_tui_grid::Grid::from_buffer(&buf, id);
                let file = format!("{name}-{cols}-{id}.json");
                let expected: vis_tui_grid::Grid =
                    serde_json::from_slice(&std::fs::read(root.join(&file)).unwrap()).unwrap();
                let diff = vis_tui_grid::compare(&expected, &grid);
                assert!(
                    diff.is_empty(),
                    "{file}: {:?}",
                    &diff.cells[..diff.cells.len().min(5)]
                );
            }
        }
    }
}

#[test]
fn arrows_step_over_an_image_in_one_move() {
    let mut state = walk("see [IMAGE #1]", &[]);
    update(&mut state, key(K::Left, M::NONE));
    assert_eq!(state.editor.caret(), 4);
    update(&mut state, key(K::Right, M::NONE));
    assert_eq!(state.editor.caret(), state.editor.text().len());
}

#[test]
fn an_image_marker_in_the_composer_has_the_colours_of_a_sent_chip() {
    let palette = Theme::by_id("vis-dark").unwrap();
    let state = walk("see [IMAGE #1] here", &[]);
    let mut term = Terminal::new(TestBackend::new(40, 6)).unwrap();
    term.draw(|f| composer::render(Rect::new(0, 0, 40, 6), f.buffer_mut(), &state, palette))
        .unwrap();
    let buf = term.backend().buffer();
    let text: String = buf.content.iter().map(|cell| cell.symbol()).collect();
    assert!(text.contains("see  Image #1  here"), "{text}");
    let cell = buf
        .content
        .iter()
        .find(|cell| cell.symbol() == "#")
        .expect("the marker is drawn");
    assert_eq!(cell.bg, palette.color("md-summary-bg"));
    assert_eq!(cell.fg, palette.color("md-summary-fg"));
}

fn pill_state(text: &str, caret: usize, images: &[u64]) -> ComposerState {
    let mut state = walk(text, &[]);
    state.editor.set_caret(caret, false);
    state.attachments = images
        .iter()
        .map(|&n| attachments::Attachment {
            image_number: Some(n),
            ..sample_image(&format!("image-{n}"))
        })
        .collect();
    state.image_counter = images.iter().copied().max().unwrap_or(0);
    state
}
fn pills(text: &str) -> usize {
    paste::tokens(text).count()
}

#[test]
fn the_delete_key_forward_deletes_and_takes_a_whole_pill() {
    let mut state = walk("abc", &[]);
    state.editor.set_caret(0, false);
    update(&mut state, key(K::Delete, M::NONE));
    assert_eq!(state.editor.text(), "bc");

    let mut state = pill_state("see [IMAGE #1] here", 4, &[1]);
    update(&mut state, key(K::Delete, M::NONE));
    assert_eq!(state.editor.text(), "see  here");
    assert_eq!(state.editor.caret(), 4);
    assert!(state.attachments.is_empty());
}

#[test]
fn forward_delete_over_a_pill_removes_it_whole() {
    let mut state = pill_state("see [IMAGE #1] here", 4, &[1]);
    update(&mut state, key(K::Char('d'), M::CONTROL));
    assert_eq!(state.editor.text(), "see  here");
    assert_eq!(state.editor.caret(), 4);
    assert!(state.attachments.is_empty());
}

#[test]
fn a_word_delete_over_a_pill_removes_it_whole() {
    let mut state = pill_state("see [IMAGE #1]", 14, &[1]);
    update(&mut state, key(K::Char('w'), M::CONTROL));
    assert_eq!(state.editor.text(), "see ");
    assert!(state.attachments.is_empty());

    let pasted = "one\ntwo\nthree";
    let mut state = walk(&format!("before {}", paste::label(1, pasted)), &[]);
    state.pastes.insert(1, pasted.to_owned());
    state.paste_counter = 1;
    update(&mut state, key(K::Char('w'), M::CONTROL));
    assert_eq!(state.editor.text(), "before ");
    assert_eq!(update(&mut state, key(K::Enter, M::NONE)).len(), 1);
}

#[test]
fn a_kill_end_inside_a_pill_does_not_leave_half_a_marker() {
    let mut state = pill_state("see [IMAGE #1] here", 6, &[1]);
    update(&mut state, key(K::Char('k'), M::CONTROL));
    assert_eq!(state.editor.text(), "see ");
    assert!(state.attachments.is_empty());
}

#[test]
fn a_word_motion_steps_over_a_pill_in_one_move() {
    let mut state = pill_state("[IMAGE #1] ok", 0, &[1]);
    update(&mut state, key(K::Char('f'), M::ALT));
    assert_eq!(state.editor.caret(), 10);
    update(&mut state, key(K::Char('f'), M::ALT));
    assert_eq!(state.editor.caret(), 13);
    update(&mut state, key(K::Char('b'), M::ALT));
    assert_eq!(state.editor.caret(), 11);
}

#[test]
fn a_caret_never_rests_inside_a_pill() {
    let mut state = pill_state("[IMAGE #1] tail", 4, &[1]);
    update(&mut state, key(K::Char('x'), M::NONE));
    assert_eq!(state.editor.text(), "[IMAGE #1]x tail");
    assert_eq!(pills(state.editor.text()), 1);
    assert_eq!(state.attachments.len(), 1);

    let mut state = pill_state("see [IMAGE #1] x", 14, &[1]);
    update(&mut state, key(K::Left, M::SHIFT));
    assert_eq!(state.editor.selection(), Some(4..14));
    update(&mut state, key(K::Right, M::NONE));
    assert_eq!(state.editor.selection(), None);
    assert_eq!(state.editor.caret(), 14);
    update(&mut state, key(K::Char('x'), M::NONE));
    assert_eq!(state.editor.text(), "see [IMAGE #1]x x");
    assert_eq!(pills(state.editor.text()), 1);
}

#[test]
fn typing_between_adjacent_pills_keeps_both_whole() {
    let mut state = pill_state("[IMAGE #1][IMAGE #2]", 10, &[1, 2]);
    update(&mut state, key(K::Char('x'), M::NONE));
    assert_eq!(state.editor.text(), "[IMAGE #1]x[IMAGE #2]");
    assert_eq!(pills(state.editor.text()), 2);
    assert_eq!(state.attachments.len(), 2);
    update(&mut state, walk_key("backspace"));
    assert_eq!(state.editor.text(), "[IMAGE #1][IMAGE #2]");
    update(&mut state, key(K::Delete, M::NONE));
    assert_eq!(state.editor.text(), "[IMAGE #1]");
    assert_eq!(state.attachments.len(), 1);
}

#[test]
fn a_selection_across_adjacent_pills_deletes_them_whole() {
    let mut state = pill_state("see [IMAGE #1][IMAGE #2] end", 24, &[1, 2]);
    update(&mut state, key(K::Left, M::SHIFT));
    assert_eq!(state.editor.selection(), Some(14..24));
    update(&mut state, key(K::Left, M::SHIFT));
    assert_eq!(state.editor.selection(), Some(4..24));
    update(&mut state, walk_key("backspace"));
    assert_eq!(state.editor.text(), "see  end");
    assert!(state.attachments.is_empty());
}

#[test]
fn a_transpose_next_to_a_pill_leaves_the_marker_alone() {
    let mut state = pill_state("a[IMAGE #1]", 1, &[1]);
    update(&mut state, key(K::Char('t'), M::CONTROL));
    assert_eq!(state.editor.text(), "a[IMAGE #1]");
    assert_eq!(state.attachments.len(), 1);

    let mut state = pill_state("a[IMAGE #1] b", 11, &[1]);
    update(&mut state, key(K::Char('t'), M::CONTROL));
    assert_eq!(state.editor.text(), "a[IMAGE #1] b");
    assert_eq!(state.attachments.len(), 1);
}

#[test]
fn a_transpose_at_the_line_end_does_not_reach_into_a_pill() {
    let mut state = pill_state("[IMAGE #1]x", 11, &[1]);
    update(&mut state, key(K::Char('t'), M::CONTROL));
    assert_eq!(state.editor.text(), "[IMAGE #1]x");
    assert_eq!(state.attachments.len(), 1);

    let mut state = walk("abc", &[]);
    update(&mut state, key(K::Char('t'), M::CONTROL));
    assert_eq!(state.editor.text(), "acb");
}

#[test]
fn a_pill_at_the_right_margin_leaves_room_for_the_caret() {
    let mut state = pill_state("[IMAGE #1]", 10, &[1]);
    let area = Rect::new(0, 0, 14, 4);
    let after = composer::cursor_position(area, &state).unwrap();
    assert_eq!((after.x, after.y), (12, 1));
    update(&mut state, key(K::Char(' '), M::NONE));
    let wrapped = composer::cursor_position(area, &state).unwrap();
    assert_eq!((wrapped.x, wrapped.y), (3, 2));
    assert_eq!(state.editor.text(), "[IMAGE #1] ");
    assert_eq!(state.attachments.len(), 1);
    assert_eq!(
        composer::cursor_position(Rect::new(0, 0, 1, 4), &state)
            .unwrap()
            .x,
        0
    );
}

#[test]
fn word_edits_between_pills_keep_the_neighbors() {
    let text = "[IMAGE #1]żółć[IMAGE #2]";
    let left = "[IMAGE #1]".len();
    let right = left + "żółć".len();
    for (at, code) in [(right, K::Char('w')), (left, K::Delete)] {
        let mut state = pill_state(text, at, &[1, 2]);
        update(&mut state, key(code, M::CONTROL));
        assert_eq!(state.editor.text(), "[IMAGE #1][IMAGE #2]");
        assert_eq!(state.editor.caret(), left);
        assert_eq!(state.attachments.len(), 2);
    }
}

#[test]
fn word_arrows_select_only_the_word_between_pills() {
    let mut state = pill_state("[IMAGE #1]abc[IMAGE #2]", 10, &[1, 2]);
    update(&mut state, key(K::Right, M::CONTROL));
    assert_eq!(state.editor.caret(), 13);
    update(&mut state, key(K::Left, M::SHIFT | M::CONTROL));
    assert_eq!(state.editor.selection(), Some(10..13));
    update(&mut state, Msg::PasteText("x".to_owned()));
    assert_eq!(state.editor.text(), "[IMAGE #1]x[IMAGE #2]");
}

#[test]
fn modified_delete_takes_the_next_pill_not_the_previous_one() {
    let mut state = pill_state("[IMAGE #1][IMAGE #2]", 10, &[1, 2]);
    update(&mut state, key(K::Delete, M::CONTROL));
    assert_eq!(state.editor.text(), "[IMAGE #1]");
    assert_eq!(state.attachments.len(), 1);
    assert_eq!(state.attachments[0].image_number, Some(1));
}

#[test]
fn word_motion_and_deletion_beside_a_pill_stop_at_its_bounds() {
    let mut state = pill_state("x [IMAGE #1] y", 12, &[1]);
    update(&mut state, key(K::Char('b'), M::ALT));
    assert_eq!(state.editor.caret(), 2);
    update(&mut state, key(K::Char('f'), M::ALT));
    assert_eq!(state.editor.caret(), 12);

    let mut state = pill_state("x [IMAGE #1] y", 12, &[1]);
    update(&mut state, key(K::Delete, M::NONE));
    assert_eq!(state.editor.text(), "x [IMAGE #1]y");
    assert_eq!(state.attachments.len(), 1);
}
