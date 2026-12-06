use crossterm::event::{KeyCode, KeyEvent, KeyModifiers as Mod};
use ratatui::{
    Terminal,
    backend::TestBackend,
    layout::{Position, Rect},
    style::Color,
};
use serde_json::{Value, json};
use std::{
    collections::BTreeMap,
    fs,
    path::{Path, PathBuf},
};
use vis_tui::{
    apps::{
        self, Anchor, AppsMsg, AppsState, Effect, Placement, Side, Status,
        diff::{self, Kind},
    },
    dialogs::Metrics,
};
use vis_tui_grid::{Grid, assert_grid, compare};
use vis_tui_theme::{Palette, Theme};
use vis_tui_width::width;

fn root() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("../../golden/apps")
}
fn read(path: impl AsRef<Path>) -> Value {
    serde_json::from_slice(&fs::read(path).unwrap()).unwrap()
}
fn input(name: &str) -> Value {
    read(root().join("inputs").join(format!("{name}.json")))
}
fn at(cols: u16, rows: u16, theme: &Theme) -> AppsState {
    let mut state = AppsState::default();
    apps::update(
        &mut state,
        AppsMsg::Resize {
            area: Rect::new(0, 0, cols, rows),
            metrics: Metrics::from(theme),
        },
    );
    state
}
fn open(state: &mut AppsState, view: Value, placement: Placement) -> Vec<Effect> {
    apps::update(state, AppsMsg::Open { view, placement })
}
fn key(state: &mut AppsState, code: KeyCode) -> Vec<Effect> {
    press(state, code, Mod::NONE)
}
fn ch(state: &mut AppsState, c: char) -> Vec<Effect> {
    key(state, KeyCode::Char(c))
}
fn press(state: &mut AppsState, code: KeyCode, modifiers: Mod) -> Vec<Effect> {
    apps::update(state, AppsMsg::Key(KeyEvent::new(code, modifiers)))
}
fn theme() -> &'static Theme {
    Theme::by_id("blockether-dark").unwrap()
}
fn review(cols: u16) -> AppsState {
    let mut state = at(cols, 24, theme());
    open(
        &mut state,
        input("review-44-0")["view"].clone(),
        Placement::Sidebar,
    );
    state
}
fn patch() -> Value {
    input("diff-116-1")["view"]["nodes"][0].clone()
}

struct GoldenPalette(BTreeMap<String, Color>);
impl Palette for GoldenPalette {
    fn color(&self, role: &str) -> Option<Color> {
        self.0.get(role).copied()
    }
}

#[test]
fn reference_app_grids() {
    let mut matches = 0;
    let mut total = 0;
    let mut errors = BTreeMap::<String, (usize, String)>::new();
    let mut first = None;
    for theme in Theme::all() {
        let mut files: Vec<_> = fs::read_dir(root().join(&theme.name))
            .unwrap()
            .map(|f| f.unwrap().path())
            .collect();
        files.sort();
        for path in files {
            let name = path.file_stem().unwrap().to_str().unwrap();
            let input = input(name);
            let expected: Grid = serde_json::from_slice(&fs::read(&path).unwrap()).unwrap();
            let golden = read(&path);
            let palette = GoldenPalette(
                golden["palette"]
                    .as_object()
                    .unwrap()
                    .iter()
                    .map(|(role, color)| (role.clone(), color.as_str().unwrap().parse().unwrap()))
                    .collect(),
            );
            let cols = expected.cols.try_into().unwrap();
            let rows = expected.rows.try_into().unwrap();
            let mut state = at(cols, rows, theme);
            let surface = input["surface_type"].as_str().unwrap();
            let placement = match surface {
                "sidebar" => Placement::Sidebar,
                "global" => Placement::Global,
                _ => Placement::Chat,
            };
            open(&mut state, input["view"].clone(), placement);
            if surface == "log" {
                apps::update(&mut state, AppsMsg::LocalTimeOffset(0));
                ch(&mut state, 'l');
            }
            for k in input["keys"].as_array().unwrap() {
                let k = k.as_str().unwrap();
                let code = match k {
                    ":up" => KeyCode::Up,
                    ":left" => KeyCode::Left,
                    ":down" => KeyCode::Down,
                    ":end" => KeyCode::End,
                    ":enter" => KeyCode::Enter,
                    ":tab" => KeyCode::Tab,
                    ":escape" => KeyCode::Esc,
                    _ => KeyCode::Char(k.chars().next().unwrap()),
                };
                key(&mut state, code);
            }
            let mut terminal = Terminal::new(TestBackend::new(cols, rows)).unwrap();
            terminal
                .draw(|frame| {
                    if surface == "log" {
                        apps::render_log(frame.area(), frame.buffer_mut(), &state, &palette);
                    } else {
                        apps::render(frame.area(), frame.buffer_mut(), &state, &palette);
                    }
                })
                .unwrap();
            let buffer = terminal.backend().buffer();
            let actual = Grid::from_buffer(buffer, &theme.name);
            let diff = compare(&expected, &actual);
            total += 1;
            if diff.is_empty() {
                matches += 1;
                assert_grid(buffer, path);
            } else {
                if std::env::var_os("VIS_APPS_DIFF").is_some() && theme.name == "blockether-dark" {
                    let path = std::env::temp_dir().join(format!("vis-app-{name}.json"));
                    fs::write(path, serde_json::to_vec(&actual).unwrap()).unwrap();
                }
                let row = errors.entry(name.into()).or_insert_with(|| {
                    (
                        0,
                        format!(
                            "{:?}; {:?}",
                            diff.errors,
                            &diff.cells[..diff.cells.len().min(4)]
                        ),
                    )
                });
                row.0 += 1;
                first.get_or_insert_with(|| (buffer.clone(), path));
            }
        }
    }
    eprintln!("App grids: {matches}/{total} matched");
    for (name, (count, diff)) in errors {
        eprintln!("{name}: {count} themes differ\n{diff}");
    }
    if let Some((buffer, path)) = first {
        assert_grid(&buffer, path);
    }
    assert_eq!(total, 540);
}

#[test]
fn matches_lanterna_width_corpus() {
    let cases = input("cell-width");
    assert_eq!(cases.as_array().unwrap().len(), 7);
    for item in cases.as_array().unwrap() {
        assert_eq!(
            width(item["text"].as_str().unwrap()) as u64,
            item["width"].as_u64().unwrap(),
            "{item}"
        );
    }
}

#[test]
fn patch_rows_number_each_side() {
    let rows = diff::parse_patch(
        input("review-44-0")["view"]["nodes"][0]["patch"]
            .as_str()
            .unwrap(),
    );
    let code: Vec<_> = rows
        .iter()
        .filter(|r| r.kind.code())
        .map(|r| (r.kind, r.old, r.new, r.anchor.as_ref().unwrap().side))
        .collect();
    assert_eq!(
        code,
        [
            (Kind::Context, Some(1), Some(1), Side::New),
            (Kind::Del, Some(2), None, Side::Old),
            (Kind::Add, None, Some(2), Side::New)
        ]
    );
    assert_eq!(rows.iter().filter(|r| r.kind == Kind::File).count(), 1);
    assert!(rows.iter().all(|r| !r.text.starts_with("--- ")));
}

#[test]
fn git_patch_keeps_binary_rename_new_and_deleted_files() {
    let mut rows = diff::parse_patch(concat!(
        "diff --git a/blob.bin b/blob.bin\nindex a..b 100644\nBinary files a/blob.bin and b/blob.bin differ\n",
        "diff --git \"a/old\\040name\" \"b/\\303\\251.clj\"\nsimilarity index 100%\nrename from old name\nrename to é.clj\n",
        "diff --git a/y b/y\nnew file mode 100644\n--- /dev/null\n+++ b/y\n@@ -0,0 +1 @@\n+one\n",
        "diff --git a/z b/z\ndeleted file mode 100644\n--- a/z\n+++ /dev/null\n@@ -1 +0,0 @@\n-two\n"
    ));
    diff::diff_shape(&mut rows);
    let files: Vec<_> = rows.iter().filter(|r| r.kind == Kind::File).collect();
    assert_eq!(
        files.iter().map(|r| r.path.as_str()).collect::<Vec<_>>(),
        ["blob.bin", "é.clj", "y", "z"]
    );
    assert_eq!(files[0].count_label(), None);
    assert_eq!(files[1].old_path, "old name");
    assert_eq!(files[2].count_label().as_deref(), Some("+1"));
    assert_eq!(files[3].count_label().as_deref(), Some("-1 +0"));
}

#[test]
fn word_marks_expand_and_are_indexed_in_utf16() {
    assert_eq!(
        diff::word_span("(defn foo [x])", "(defn bar [x])"),
        Some((6..9, 6..9))
    );
    assert_eq!(
        diff::word_span("let total = 1", "let subtotal = 1"),
        Some((4..4, 4..12))
    );
    assert_eq!(diff::word_span("alpha", "omega"), None);
    assert_eq!(diff::word_span("same", "same"), None);
    assert_eq!(diff::word_span("🚀 a", "🚀 b"), Some((3..4, 3..4)));
}

#[test]
fn thread_rows_follow_the_anchor_and_keep_orphans_after_fold() {
    let mut node = input("review-44-0")["view"]["nodes"][0].clone();
    node["threads"].as_array_mut().unwrap().push(
        json!({"id":"orphan", "anchor":{"path":"gone.clj","side":"old","line":3},"messages":[]}),
    );
    let mut opts = diff::Options::default();
    let rows = diff::layout_diff(&node, 40, &opts);
    let idx = rows.iter().position(|r| r.kind == Kind::Add).unwrap();
    assert_eq!(rows[idx + 1].thread_id.as_deref(), Some("t1"));
    assert_eq!(rows.last().unwrap().thread_id.as_deref(), Some("orphan"));
    opts.folded.insert("x.clj".into());
    let rows = diff::layout_diff(&node, 40, &opts);
    assert!(rows.iter().any(|r| r.kind == Kind::File && r.folded));
    assert!(
        rows.iter().all(|r| !r.kind.code()
            && r.kind != Kind::Hunk
            && r.thread_id.as_deref() != Some("t1"))
    );
}

#[test]
fn wrapping_keeps_wide_code_and_only_first_row_has_anchor() {
    let mut node = patch();
    let s = "界a".repeat(30);
    node["patch"] = json!(format!("--- a/x\n+++ b/x\n@@ -1 +1 @@\n-old\n+{s}\n"));
    let rows = diff::layout_diff(&node, 20, &diff::Options::default());
    let added: Vec<_> = rows.iter().filter(|r| r.kind == Kind::Add).collect();
    assert!(added.len() > 1);
    assert_eq!(added.iter().map(|r| r.text.as_str()).collect::<String>(), s);
    assert!(
        added
            .iter()
            .all(|r| width(&r.parts().0) + width(&r.text) <= 20)
    );
    assert!(
        added[0].selectable
            && added[1..]
                .iter()
                .all(|r| !r.selectable && r.anchor.is_none())
    );
}

#[test]
fn find_ignores_case_wraps_and_skips_noncode() {
    let rows = diff::layout_diff(&patch(), 40, &diff::Options::default());
    let old = diff::find_code(&rows, "SEARCH", None, false).unwrap();
    let new = diff::find_code(&rows, "SEARCH", Some(old), false).unwrap();
    assert_ne!(old, new);
    assert_eq!(
        diff::find_code(&rows, "SEARCH", Some(new), false),
        Some(old)
    );
    assert_eq!(diff::find_code(&rows, "SEARCH", Some(old), true), Some(new));
    assert_eq!(diff::find_code(&rows, "Changes", None, false), None);
}

#[test]
fn split_tab_changes_the_side_of_a_new_comment() {
    let mut s = at(116, 24, theme());
    open(
        &mut s,
        input("diff-116-1")["view"].clone(),
        Placement::Sidebar,
    );
    ch(&mut s, 'u');
    key(&mut s, KeyCode::Down);
    key(&mut s, KeyCode::Tab);
    key(&mut s, KeyCode::Enter);
    assert_eq!(
        s.editor
            .as_ref()
            .unwrap()
            .target
            .anchor
            .as_ref()
            .map(|a| a.side),
        Some(Side::Old)
    );
}

#[test]
fn read_only_still_folds_but_never_opens_the_editor() {
    let mut s = at(44, 24, theme());
    open(
        &mut s,
        input("closed-44-0")["view"].clone(),
        Placement::Sidebar,
    );
    key(&mut s, KeyCode::Down);
    assert!(key(&mut s, KeyCode::Enter).is_empty());
    assert!(s.editor.is_none());
    key(&mut s, KeyCode::Home);
    key(&mut s, KeyCode::Enter);
    assert!(s.diff.folded.contains("x.clj"));
}

#[test]
fn saved_ack_needs_seq_and_does_not_restore_a_closed_editor() {
    let mut s = review(44);
    for _ in 0..3 {
        key(&mut s, KeyCode::Down);
    }
    key(&mut s, KeyCode::Enter);
    ch(&mut s, 'x');
    let save = |s: &mut AppsState| {
        let out = press(s, KeyCode::Char('s'), Mod::CONTROL);
        let Effect::Save {
            request, action, ..
        } = &out[0]
        else {
            panic!("{out:?}");
        };
        assert_eq!(action["base_seq"], 4);
        assert_eq!(action["thread_id"], "t1");
        assert_eq!(action["revision"], "b2");
        assert_eq!(action["body"], "x");
        *request
    };
    let first = save(&mut s);
    apps::update(
        &mut s,
        AppsMsg::Saved {
            request: first,
            outcome: json!({"is_accepted":true}),
        },
    );
    assert!(s.editor.as_ref().unwrap().target.draft.is_none());
    let second = save(&mut s);
    key(&mut s, KeyCode::Esc);
    apps::update(
        &mut s,
        AppsMsg::Saved {
            request: second,
            outcome: json!({"is_accepted":true,"seq":5,"thread_id":"t1"}),
        },
    );
    assert!(s.editor.is_none());
}

#[test]
fn blank_comment_with_messages_attaches_them_without_a_note() {
    let mut s = review(44);
    for _ in 0..3 {
        key(&mut s, KeyCode::Down);
    }
    key(&mut s, KeyCode::Enter);
    let save = press(&mut s, KeyCode::Enter, Mod::CONTROL);
    assert!(matches!(&save[..], [Effect::Save { action, .. }] if action["body"] == ""));
}

#[test]
fn send_reuses_key_until_receipt_and_saves_empty_values_as_object() {
    let mut s = review(44);
    assert!(matches!(&ch(&mut s, 's')[..], [Effect::NeedSendKey]));
    let first = apps::update(&mut s, AppsMsg::SendKey("tui-key-123".into()));
    let Effect::Send {
        request, action, ..
    } = &first[0]
    else {
        panic!("{first:?}");
    };
    assert_eq!(action["values"], json!({}));
    apps::update(
        &mut s,
        AppsMsg::Sent {
            request: *request,
            outcome: json!({"reason":"offline"}),
        },
    );
    let next = ch(&mut s, 's');
    let Effect::Send {
        request, action, ..
    } = &next[0]
    else {
        panic!("{next:?}");
    };
    assert_eq!(action["idempotency_key"], "tui-key-123");
    apps::update(
        &mut s,
        AppsMsg::Sent {
            request: *request,
            outcome: json!({"is_accepted":true,"submission":{"id":"a"}}),
        },
    );
    assert!(matches!(&ch(&mut s, 's')[..], [Effect::NeedSendKey]));
}

#[test]
fn resolve_picker_order_layers_and_closed_lifecycle() {
    let session = [
        json!({"id":"b","title":"bee"}),
        json!({"id":"a","title":"A"}),
        json!({"id":"off","surfaces":{"session":"off"}}),
        json!({"id":"lost","is_stale":true}),
        json!({"id":"done","is_closed":true}),
    ];
    let global = [
        json!({"id":"z","title":"0","is_stale":true,"is_reconnectable":true}),
        json!({"id":"old","is_archived":true}),
    ];
    let list = apps::picker_views(&session, &global);
    assert_eq!(
        list.iter()
            .map(|(v, _)| v["id"].as_str().unwrap())
            .collect::<Vec<_>>(),
        ["a", "b", "z"]
    );
    assert_eq!(list[2].1, Placement::Global);
    assert_eq!(
        Status::from_wire(&json!({"is_closed":true,"is_stale":true})),
        Status::Closed
    );
    assert_eq!(
        apps::picker_state(true, 1, true, Some("s")),
        apps::PickerState::Blocked
    );
    assert_eq!(
        apps::picker_state(false, 1, true, None),
        apps::PickerState::Empty
    );
    assert_eq!(
        apps::picker_state(false, 1, false, None),
        apps::PickerState::Ready
    );
    let mut state = review(44);
    let view = state.view.clone().unwrap();
    assert!(matches!(
        &open(&mut state, view, Placement::Sidebar)[..],
        [Effect::Close]
    ));
}

#[test]
fn reveal_waits_for_matching_session_owner_and_placement() {
    let reveal = apps::Reveal::new(
        "s1",
        &json!({"extension":"live-apps"}),
        &json!({"reveals":" todo "}),
        1000,
    )
    .unwrap();
    assert_eq!(reveal.until_ms, 11_000);
    let other = json!({"id":"todo","extension":"other","key":"todo"});
    let right =
        json!({"id":"todo","extension":"live-apps","key":"todo","surfaces":{"session":"chat"}});
    assert_eq!(reveal.step("s1", &[other], 2000), apps::RevealStep::Wait);
    assert_eq!(
        reveal.step("s2", std::slice::from_ref(&right), 2000),
        apps::RevealStep::Wait
    );
    assert_eq!(
        reveal.step("s1", std::slice::from_ref(&right), 2000),
        apps::RevealStep::Show("todo".into(), Placement::Chat)
    );
    assert_eq!(reveal.step("s1", &[right], 11_001), apps::RevealStep::Drop);
}

#[test]
fn editor_cursor_keeps_last_line_visible_in_short_rect() {
    let mut s = review(80);
    key(&mut s, KeyCode::Down);
    key(&mut s, KeyCode::Enter);
    apps::update(&mut s, AppsMsg::Paste("0\n1\n2\n3\n4\n5\n6\n7\n8".into()));
    for (cols, rows) in [(80, 24), (20, 10)] {
        let metrics = s.metrics;
        apps::update(
            &mut s,
            AppsMsg::Resize {
                area: Rect::new(0, 0, cols, rows),
                metrics,
            },
        );
        let geom = apps::geometry(s.area, &s);
        let c = apps::cursor(s.area, &s).unwrap();
        assert!(c.x < geom.layout.bounds.right() && c.y < geom.layout.hint_row);
    }
}

#[test]
fn log_filters_millisecond_columns_expansion_and_mouse_hit() {
    use apps::log::{Level, LogState, chip_label, entry_columns, entry_text, rows};
    let mut s = at(116, 24, theme());
    open(
        &mut s,
        input("log-44-0")["view"].clone(),
        Placement::Sidebar,
    );
    let hit = apps::hits(s.area, &s)
        .into_iter()
        .find(|h| h.kind == apps::HitKind::Log)
        .unwrap();
    apps::update(
        &mut s,
        AppsMsg::Click(Position::new(hit.area.x, hit.area.y)),
    );
    assert!(s.log.is_some());
    key(&mut s, KeyCode::Down);
    key(&mut s, KeyCode::Enter);
    assert!(s.log.as_ref().unwrap().expanded.contains(&2));
    ch(&mut s, 'f');
    ch(&mut s, 'f');
    assert_eq!(s.log.as_ref().unwrap().minimum, Level::Warn);
    let view = s.view.as_ref().unwrap();
    let entries = view["log"].as_array().unwrap();
    assert_eq!(chip_label(entries).as_deref(), Some(" Log (1 error) "));
    assert_eq!(entry_columns(120), (true, 5));
    assert_eq!(entry_columns(36), (false, 5));
    assert_eq!(entry_columns(33), (false, 1));
    assert!(
        entry_text(&json!({"at":1042,"message":"m"}), 120, Some(0)).starts_with("00:00:01.042")
    );
    assert_eq!(rows(entries, &LogState::default(), 40, Some(0)).len(), 4);
    key(&mut s, KeyCode::Esc);
    assert!(s.log.is_none());
}

#[test]
fn picture_open_delegates_decode_and_keeps_comparison() {
    let mut s = at(44, 24, theme());
    open(
        &mut s,
        input("picture-44-0")["view"].clone(),
        Placement::Sidebar,
    );
    let effects = key(&mut s, KeyCode::Enter);
    let [Effect::Picture(panel)] = &effects[..] else {
        panic!("{effects:?}");
    };
    assert_eq!(panel.after.width, Some(3));
    assert_eq!(panel.before.as_ref().unwrap().width, Some(2));
}

#[test]
fn refusal_actions_and_threads_share_wire_shape() {
    let view = input("review-44-0")["view"].clone();
    let anchor = Anchor {
        path: "x.clj".into(),
        side: Side::Old,
        line: 2,
    };
    let target = apps::Target {
        node_id: "diff".into(),
        anchor: Some(anchor),
        ..Default::default()
    };
    assert_eq!(
        apps::draft_action(&view, &target, Some("x"), None),
        json!({"action":"draft","node_id":"diff","body":"x","base_seq":4,"anchor":{"path":"x.clj","side":"old","line":2},"revision":"b2"})
    );
    for (reason, result) in [
        ("offline", apps::Outcome::Offline),
        ("conflict", apps::Outcome::Conflict),
        ("stale_revision", apps::Outcome::Conflict),
        ("closed", apps::Outcome::Closed),
        ("invalid", apps::Outcome::Invalid),
        ("other", apps::Outcome::Failed),
    ] {
        assert_eq!(apps::Outcome::from_wire(&json!({"reason":reason})), result);
    }
}

#[test]
fn picker_labels_show_placement_and_inline_preview_keeps_tree_order() {
    let one = json!({"id":"a", "title":"Alpha", "surfaces":{"inline":false,"session":"chat"}, "nodes":[
        {"label":"First\nsecond", "children":[{"text":"  Child  "}]},
        {"label":" ", "text":"skipped"}, {"body":"Last"}
    ]});
    let global = json!({"id":"b","title":"Beta"});
    assert!(!apps::inline(&one));
    assert_eq!(apps::preview_lines(&one, 2), ["First", "Child"]);
    let rows = apps::picker_items(&[one], &[global]);
    assert_eq!(rows[0].label, "[]  Alpha");
    assert_eq!(rows[0].description, "Opens in the chat area");
    assert_eq!(rows[1].hint, "global");
    assert_eq!(rows[1].description, "Opens over the terminal");
}

#[test]
fn owner_reconnects_and_form_dismissal_sends_only_its_action() {
    let mut s = at(116, 24, theme());
    let away = input("away-116-0")["view"].clone();
    assert!(
        matches!(&open(&mut s, away, Placement::Sidebar)[..], [Effect::OpenOwner(id)] if id == "empty")
    );
    let form = input("form-116-0")["view"].clone();
    open(&mut s, form, Placement::Chat);
    assert_eq!(apps::geometry(s.area, &s).form_id.as_deref(), Some("form"));
    assert!(
        matches!(&key(&mut s, KeyCode::Enter)[..], [Effect::EditField(node)] if node["id"] == "name")
    );
    key(&mut s, KeyCode::Tab);
    assert!(
        key(&mut s, KeyCode::Enter)
            .iter()
            .any(|e| matches!(e, Effect::NeedSendKey))
    );
    let close = key(&mut s, KeyCode::Esc);
    assert!(
        matches!(&close[..], [Effect::Action { action, .. }] if action == &json!({"action":"activate","node_id":"form"}))
    );
    assert!(apps::geometry(s.area, &s).form_id.is_none());
}

#[test]
fn canvas_map_click_focuses_a_card_and_enter_edits_its_thread() {
    let mut s = at(44, 24, theme());
    let mut view = input("map-44-0")["view"].clone();
    view["nodes"][0]["threads"] = json!([{"id":"t", "item_id":"b", "draft":"Check this"}]);
    open(&mut s, view, Placement::Sidebar);
    ch(&mut s, 'm');
    let map = apps::hits(s.area, &s)
        .into_iter()
        .find(|h| h.kind == apps::HitKind::Map)
        .unwrap();
    assert!(map.area.contains(Position::new(26, 10)));
    apps::update(&mut s, AppsMsg::Click(Position::new(26, 10)));
    assert_eq!(s.map.as_ref().unwrap().focus, 1);
    key(&mut s, KeyCode::Enter);
    let editor = s.editor.as_ref().unwrap();
    assert_eq!(editor.target.item_id.as_deref(), Some("b"));
    assert_eq!(editor.target.thread_id.as_deref(), Some("t"));
    assert_eq!(editor.input.text(), "Check this");
}

#[test]
fn full_body_wins_over_summary_and_closed_wins_at_equal_sequence() {
    let mut s = at(44, 24, theme());
    let mut view = input("review-44-0")["view"].clone();
    let mut summary = view.clone();
    summary["seq"] = json!(5);
    summary["is_summary"] = json!(true);
    summary["nodes"] = json!([]);
    open(&mut s, summary.clone(), Placement::Sidebar);
    apps::update(&mut s, AppsMsg::Sync(view.clone()));
    assert_eq!(s.view.as_ref(), Some(&view));
    view["is_closed"] = json!(true);
    apps::update(&mut s, AppsMsg::Sync(view.clone()));
    let mut replay = view.clone();
    replay["is_closed"] = json!(false);
    apps::update(&mut s, AppsMsg::Sync(replay));
    apps::update(&mut s, AppsMsg::Sync(summary));
    assert_eq!(s.view.as_ref(), Some(&view));
}

#[cfg(unix)]
#[test]
fn app_log_clock_matches_reference_in_two_zones() {
    use apps::log::entry_text;
    use std::process::Command;

    let cases = input("log-clock");
    let cases = cases.as_array().unwrap();
    if let Some(zone) = std::env::var_os("VIS_TUI_LOG_CLOCK_TEST_ZONE") {
        let local: Vec<_> = cases
            .iter()
            .filter(|case| case["zone"] == zone.to_str().unwrap())
            .collect();
        assert_eq!(local.len(), 2);
        for case in local {
            assert_eq!(
                entry_text(&case["entry"], 80, None),
                case["text"].as_str().unwrap(),
                "{case}"
            );
        }
        return;
    }
    for zone in ["Europe/Warsaw", "America/Los_Angeles"] {
        let output = Command::new(std::env::current_exe().unwrap())
            .args(["--exact", "app_log_clock_matches_reference_in_two_zones"])
            .env("TZ", zone)
            .env("VIS_TUI_LOG_CLOCK_TEST_ZONE", zone)
            .output()
            .unwrap();
        assert!(
            output.status.success(),
            "{zone}: {}",
            String::from_utf8_lossy(&output.stdout)
        );
    }
}
