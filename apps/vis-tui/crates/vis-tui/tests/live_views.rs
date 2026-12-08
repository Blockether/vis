#[path = "support/live_fixture.rs"]
mod live_fixture;
#[path = "support/render.rs"]
mod render_check;

use live_fixture::render_fixture;
use serde_json::{Value, json};
use std::{
    fs,
    path::{Path, PathBuf},
};
use vis_tui::live_views::model::{count, items, text};
use vis_tui::live_views::{
    self, Pane,
    form::{Answer, FormKey, FormState},
};
use vis_tui_theme::Theme;

fn fixture_root() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("../../fixtures")
}
fn read(path: &Path) -> Value {
    serde_json::from_slice(&fs::read(path).unwrap_or_else(|e| panic!("{}: {e}", path.display())))
        .unwrap()
}
#[test]
fn live_views_keep_status_and_form_labels_visible() {
    for (family, cases) in [
        (
            "gallery",
            &[
                ("docs-ask", "Pick a target"),
                ("docs-live-running", "Watching"),
                ("docs-live-stop", "Watching"),
                ("live-ci-short", "job-1"),
                ("live-ci-tail", "job-9"),
                ("live-progress", "Finished"),
            ][..],
        ),
        (
            "live_views",
            &[
                ("active-44", "Build verification"),
                ("active-96", "Build verification"),
                ("otp-44", "Confirm the code"),
                ("otp-96", "Confirm the code"),
                ("panel-44", "Shared SDK"),
                ("panel-96", "Shared SDK"),
                ("primitives-44", "after"),
                ("primitives-96", "after"),
                ("canvas-44", "Shared SDK"),
                ("canvas-96", "Shared SDK"),
                ("picture-44", "Shared SDK"),
                ("picture-96", "Shared SDK"),
                ("recorded-44", "Completed"),
                ("recorded-96", "Completed"),
                ("inline-44", "Build verification"),
                ("inline-96", "Build verification"),
                ("recorded-inline-44", "Recorded"),
                ("recorded-inline-96", "Recorded"),
            ][..],
        ),
    ] {
        for &(id, expected) in cases {
            let input = read(
                &fixture_root()
                    .join(family)
                    .join("inputs")
                    .join(format!("{id}.json")),
            );
            for theme in Theme::all() {
                let term = render_fixture(&input, theme);
                let buffer = term.backend().buffer();
                render_check::assert_text(buffer, id, &[expected]);
                if id == "docs-ask" {
                    assert!(
                        !render_check::rows(buffer)
                            .join("\n")
                            .contains("example-only")
                    );
                }
            }
        }
    }
}

#[test]
fn panel_docks_only_when_chat_has_sixty_columns() {
    for (cols, left, width, docked, chat_cols) in [
        (200, 100, 100, true, 100),
        (90, 42, 48, false, 90),
        (120, 60, 60, true, 60),
        (30, 0, 30, false, 30),
    ] {
        let got = live_views::panel_geometry(cols);
        assert_eq!(
            (got.left, got.width, got.docked, got.chat_cols),
            (left, width, docked, chat_cols)
        );
    }
}

#[test]
fn stage_choice_space_picks_and_enter_submits() {
    let mut f = FormState::new(
        json!({"id":"ask","nodes":[{"id":"env","type":"select","options":[{"value":"prod","label":"Prod"},{"value":"stage","label":"Stage"}]}]}),
    );
    assert_eq!(f.values["env"], "prod");
    assert_eq!(f.handle(FormKey::Next), None);
    assert_eq!(f.handle(FormKey::Char(' ')), None);
    assert_eq!(f.values["env"], "stage");
    assert_eq!(
        f.handle(FormKey::Enter),
        Some(Answer::Submit(f.values.clone()))
    );
    assert_eq!(f.handle(FormKey::Cancel), Some(Answer::Cancel));
}

#[test]
fn otp_paste_filters_and_limits_digits() {
    let mut f = FormState::new(
        json!({"id":"ask","nodes":[{"id":"otp","type":"otp","label":"Code","min_length":4,"max_length":6}]}),
    );
    f.handle(FormKey::Paste("Code: 123-456, ref: 999".into()));
    assert_eq!(f.values["otp"], "123456");
    f.handle(FormKey::Backspace);
    assert_eq!(f.values["otp"], "12345");
    f.set_errors(serde_json::from_value(json!({"otp":"Wrong code"})).unwrap());
    assert_eq!(f.focus, 0);
    f.handle(FormKey::Char('7'));
    assert!(f.errors.is_empty());
    assert_eq!(f.values["otp"], "123457");
}

#[test]
fn scene_wraps_and_turns_the_short_way() {
    use live_views::scene_motion::{ease_pose, pose};
    let a = pose(&json!({"x":15.5,"rz":350}));
    let b = pose(&json!({"x":0.5,"rz":10}));
    let mid = ease_pose(
        a,
        b,
        0.5,
        &json!({"width":16,"height":9,"is_wrapping":true}),
    );
    assert!((mid[0] - 0.).abs() < 1e-9);
    assert!((mid[5] - 360.).abs() < 1e-9);
    assert!((ease_pose(a, b, 0.5, &json!({"width":16,"height":9}))[0] - 8.).abs() < 1e-9);
}

#[test]
fn scene_patch_retargets_only_the_object_that_moves() {
    use live_views::scene_motion::Motion;
    fn scene(x: i64, shot: i64) -> Value {
        json!({"width":16,"height":9,"tick_ms":100,"objects":[{"id":"rock","x":x},{"id":"shot","x":shot}]})
    }
    let mut m = Motion::default();
    m.step(&scene(0, 0), 0.);
    m.step(&scene(10, 0), 100.);
    let (half, moving) = m.step(&scene(10, 4), 157.5);
    assert!(moving);
    assert!((half["objects"][0]["x"].as_f64().unwrap() - 5.).abs() < 1e-9);
    let (later, moving) = m.step(&scene(10, 4), 186.25);
    assert!(moving);
    assert!((later["objects"][0]["x"].as_f64().unwrap() - 7.5).abs() < 1e-9);
    assert!(!m.step(&scene(10, 4), 500.).1);
}

#[test]
fn replay_fills_log_history_without_jumping_in_sequence() {
    let view = json!({"id":"v","seq":0,"nodes":[{"id":"out","type":"log","total_lines":4,"lines":["newest"],"line_tones":["ok"]}]});
    let mut pane = Pane::opened(view);
    assert_eq!(pane.log_fill_request(), Some(("out", 0, 3)));
    pane.log_fill = Some(("out".into(), 12));
    pane.log_filled(11, Some(&json!({"lines":["stale"]})));
    assert_eq!(pane.view["nodes"][0]["lines"], json!(["newest"]));
    pane.log_filled(12, Some(&json!({"lines":["3"],"line_tones":["warn"]})));
    assert_eq!(pane.view["nodes"][0]["lines"], json!(["3", "newest"]));
    assert_eq!(pane.view["nodes"][0]["line_tones"], json!(["warn", "ok"]));
    assert_eq!(pane.log_fill_request(), Some(("out", 0, 2)));
    assert_eq!(pane.view["seq"], 0);
}

#[test]
fn no_cancel_control_in_uncancellable_ask() {
    let mut f = FormState::new(json!({"id":"ask","is_cancellable":false,"nodes":[]}));
    assert_eq!(f.handle(FormKey::Cancel), None);
    assert_eq!(f.handle(FormKey::Prev), None);
    assert_eq!(f.focus, 0);
    assert_eq!(
        f.handle(FormKey::Enter),
        Some(Answer::Submit(f.values.clone()))
    );
}

#[test]
fn scene_raster_preserves_depth_shading_winding_and_wrap() {
    let cases = read(&fixture_root().join("live_views/inputs/scene-raster.json"));
    let cases = cases.as_array().unwrap();
    assert_eq!(cases.len(), 8);
    for c in cases {
        let cols = count(&c["cols"]);
        let rows = count(&c["rows"]);
        let actual = live_views::scene_raster::raster(&c["scene"], cols, rows);
        let id = c["id"].as_str().unwrap();
        assert_eq!(actual.len(), cols * rows, "{id}");
        let at = |x: usize, y: usize| actual[y * cols + x];
        let background = at(0, 0);
        let center = at(cols / 2, rows / 2);
        for (x, y) in [(0, rows - 1), (cols - 1, 0), (cols - 1, rows - 1)] {
            assert_eq!(at(x, y), background, "{id}");
        }
        match id {
            "shade" => {
                assert_ne!(center, background);
                assert!(center < 0xff0000);
                assert_eq!(center & 0x00ffff, 0);
            }
            "emissive" => assert_eq!(center, 0x123456),
            "depth" | "reverse-depth" => {
                assert_eq!(center, 0x0000ff);
                assert!(actual.contains(&0x00ff00));
            }
            "front" => assert_eq!(center, 0xffffff),
            "back" => assert!(actual.iter().all(|&pixel| pixel == background)),
            "wrap" => assert_ne!(center, background),
            "rotation" => {
                assert_ne!(center, background);
                assert_ne!(at(4, rows / 2), background);
                assert_eq!(at(cols / 2, 4), background);
            }
            _ => panic!("Unknown scene: {id}"),
        }
    }
}

#[test]
fn live_view_text_has_the_expected_cell_width() {
    let cases = read(&fixture_root().join("live_views/inputs/cell-width.json"));
    let cases = cases.as_array().unwrap();
    assert_eq!(cases.len(), 9);
    for c in cases {
        assert_eq!(
            vis_tui_width::width(text(&c["text"])),
            count(&c["width"]),
            "{}",
            c["text"]
        );
    }
}

#[test]
fn canvas_keeps_nested_details_and_moves_marks_without_changing_row_widths() {
    let mut pane = Pane::opened(json!({"id":"v", "nodes":[{
        "id":"g","type":"canvas","cards":[
            {"id":"comment","title":"Review","parent":"frame","caption":"Ready to ship","progress":0.25,
             "picture":{"alt":"Layout"},"media":{"kind":"audio","url":"https://example.com/a","alt":"Notes"},
             "edges":[{"from":"frame","line":"none","label":"Hidden"},{"from":"frame","label":"Shown","is_active":true,"animation":"dot"}]},
            {"id":"frame","title":"Group","kind":"frame"},
            {"id":"a","title":"Cycle A","kind":"frame","parent":"b"},
            {"id":"b","title":"Cycle B","kind":"frame","parent":"a"},
            {"id":"missing","title":"Unknown parent","kind":"note","parent":"absent"}
        ],
        "threads":[{"id":"review","item_id":"comment","is_resolved":true,"draft":"Saved text",
          "messages":[{"author":{"name":"Ada"},"body":"Check the layout"}]}]
    }]}));
    let plan = live_views::layout::plan(&pane, 32, 1000);
    let mut ids = plan
        .rows
        .iter()
        .filter_map(|row| row.anchor.as_ref()?.item_id.as_deref())
        .collect::<Vec<_>>();
    ids.dedup();
    assert_eq!(ids, ["frame", "comment", "a", "b", "missing"]);
    let comment = plan
        .rows
        .iter()
        .filter(|row| {
            row.anchor
                .as_ref()
                .is_some_and(|a| a.item_id.as_deref() == Some("comment"))
        })
        .map(live_views::layout::Row::text)
        .collect::<Vec<_>>()
        .join("\n");
    assert!(comment.starts_with("  "));
    for detail in [
        "Ada",
        "Resolved thread",
        "Ready to ship",
        "Check the layout",
        "Draft: Saved text",
        "25%",
        "Layout",
        "audio",
        "https://example.com/a",
        "Notes",
        "Shown",
    ] {
        assert!(comment.contains(detail), "Missing {detail}");
    }
    assert!(!comment.contains("Hidden"));
    let lines = |p: &Pane, cols, t| {
        live_views::layout::plan(p, cols, t)
            .rows
            .iter()
            .map(live_views::layout::Row::text)
            .collect::<Vec<_>>()
    };
    for cols in [20, 32, 40, 60, 80, 120, 200] {
        let at = lines(&pane, cols, 1000);
        assert_eq!(at, lines(&pane, cols, 1099));
        let later = lines(&pane, cols, 1200);
        assert_ne!(at, later);
        let widths = |ls: &[String]| {
            ls.iter()
                .map(|s| vis_tui_width::width(s))
                .collect::<Vec<_>>()
        };
        assert_eq!(widths(&at), widths(&later));
        assert!(widths(&at).iter().all(|w| *w <= cols));
    }
    let selected = plan
        .rows
        .iter()
        .position(|row| row.text().contains("Check the layout"))
        .unwrap();
    pane.following = false;
    pane.measured(&plan, selected, 1);
    pane.view["nodes"][0]["cards"][1]["text"] = json!("A note above the thread.");
    let revised = live_views::layout::plan(&pane, 32, 1000);
    let offset = pane.offset_for(&revised, 1);
    assert_eq!(offset, selected + 1);
    assert!(revised.rows[offset].text().contains("Check the layout"));
}

#[test]
fn accepted_thread_updates_and_canvas_remove() {
    let mut pane = Pane::opened(json!({"id":"v", "seq":0, "nodes":[
        {"id":"diff", "type":"diff"},
        {"id":"single", "type":"thread", "draft":"old", "is_resolved":true},
        {"id":"canvas", "type":"canvas", "cards":[{"id":"a"},{"id":"b"}],
         "threads":[{"id":"discussion-a", "item_id":"a"},{"id":"discussion-b", "item_id":"b"}]}
    ]}));
    let message = json!({"id":"m", "author":{"kind":"agent"}, "body":"Hi", "created_at":5});
    let anchor = json!({"path":"a.py", "side":"new", "start_line":2, "line":4});
    pane.patch(&json!({"view_id":"v", "seq":1, "ops":[
        {"op":"thread", "node_id":"diff", "thread":{"id":"t", "anchor":anchor, "messages":[message]}},
        {"op":"thread", "node_id":"single", "thread":{"id":"single", "messages":[message]}},
        {"op":"remove", "node_id":"canvas", "item_ids":["a"]}
    ]})).unwrap();
    let nodes = items(&pane.view["nodes"]);
    assert_eq!(nodes[0]["threads"][0]["anchor"], anchor);
    assert_eq!(
        nodes[1],
        json!({"id":"single", "type":"thread", "messages":[message]})
    );
    assert_eq!(
        nodes[2]["threads"],
        json!([{"id":"discussion-b", "item_id":"b"}])
    );
    pane.patch(&json!({"view_id":"v", "seq":2, "ops":[
        {"op":"remove", "node_id":"diff", "item_ids":["t"]}
    ]}))
    .unwrap();
    assert_eq!(pane.view["nodes"][0]["threads"], json!([]));
}

#[test]
fn live_scene_paint_samples_the_held_pose_between_updates() {
    let mut state = live_views::LiveViewsState::default();
    let scene = json!({"id":"scene", "type":"scene", "width":10, "height":10, "fov":0, "tick_ms":100,
        "objects":[{"id":"box", "mesh":"box", "scale":2, "x":2, "y":5, "color":"#ff0000", "is_emissive":true}]});
    let send = live_views::update;
    use live_views::{LiveViewsMsg as Msg, layout::Body};
    send(&mut state, Msg::Tick(1000));
    send(
        &mut state,
        Msg::Open(json!({"id":"v", "seq":0, "nodes":[scene]})),
    );
    send(&mut state, Msg::Tick(1100));
    assert!(
        send(
            &mut state,
            Msg::Patch(json!({"view_id":"v", "seq":1, "ops":[
                {"op":"append", "node_id":"scene", "objects":[{"id":"box", "x":8}]}
            ]}))
        )
        .is_empty()
    );
    let pane = &state.panes[0];
    let pixels = |at| {
        live_views::layout::plan(pane, 20, at)
            .rows
            .into_iter()
            .filter_map(|row| {
                if let Body::Scene(pixels) = row.body {
                    Some(pixels)
                } else {
                    None
                }
            })
            .flatten()
            .collect::<Vec<_>>()
    };
    assert!(pane.scene_is_moving(1150));
    assert!(!pane.scene_is_moving(1250));
    assert_eq!(pixels(1099), pixels(1100));
    assert_ne!(pixels(1100), pixels(1150));
    assert_ne!(pixels(1150), pixels(1250));
    assert_eq!(pane.view["nodes"][0]["objects"][0]["x"], 8);
}

#[test]
fn accepted_patches_match_shared_engine_cases() {
    let source = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../../../../contract/fixtures/live-view-checks.json");
    let checks = read(&source);
    let frames = read(&fixture_root().join("live_views/inputs/accepted-patches.json"));
    let cases: Vec<_> = items(&checks["applies"])
        .iter()
        .filter(|case| case["expect"]["at"].is_array())
        .collect();
    assert_eq!(cases.len(), 45);
    assert_eq!(items(&frames).len(), cases.len());
    let mut failures = Vec::new();
    for (case, frame) in cases.into_iter().zip(items(&frames)) {
        assert_eq!(case["name"], frame["name"]);
        let mut pane = Pane::opened(frame["opened"].clone());
        let result = pane.patch(&frame["patch"]);
        let actual = items(&case["expect"]["at"])
            .iter()
            .fold(&pane.view, |v, part| {
                if let Some(i) = part
                    .as_u64()
                    .or_else(|| v.is_array().then(|| text(part).parse().ok()).flatten())
                {
                    &v[i as usize]
                } else {
                    &v[text(part)]
                }
            });
        let expected = &case["expect"]["value"];
        if result.is_err() || actual != expected {
            failures.push(format!(
                "{}: {result:?}, {actual} != {expected}",
                case["name"]
            ));
        }
    }
    assert!(failures.is_empty(), "{}", failures.join("\n"));
}
