#![allow(dead_code, unused_imports)]
#[path = "../src/dialogs.rs"]
mod dialogs;
use dialogs::*;
use ratatui::{
    Terminal,
    backend::TestBackend,
    layout::{Position, Rect},
    style::{Color, Modifier},
};
use serde::Deserialize;
use serde_json::{Value, json};
use std::{collections::BTreeMap, path::PathBuf};
use vis_tui_theme::{Palette, Theme};

#[derive(Deserialize)]
#[serde(rename_all = "kebab-case")]
struct Case {
    id: String,
    kind: String,
    title: String,
    cols: u16,
    rows: u16,
    frames: usize,
    keys: Vec<String>,
    result: Value,
    #[serde(default)]
    items: Vec<Item>,
    #[serde(default)]
    filter: bool,
    #[serde(default)]
    content_height: bool,
    mode: Option<PickMode>,
    placeholder: Option<String>,
    enter_label: Option<String>,
    #[serde(default)]
    initial: Value,
    #[serde(default)]
    lines: Vec<String>,
    #[serde(default)]
    fresh: Vec<Vec<String>>,
    #[serde(default)]
    label: String,
    #[serde(default)]
    body: Vec<String>,
    #[serde(default)]
    flat: bool,
    mask: Option<char>,
    #[serde(default)]
    message: Vec<String>,
    #[serde(default)]
    csv: String,
    spec: Option<Value>,
    #[serde(flatten)]
    extra: BTreeMap<String, Value>,
}

impl Case {
    fn modal(&self) -> Modal {
        let dialog = match self.kind.as_str() {
            "list" | "check" => Dialog::Picker(Picker::new(
                self.items.clone(),
                PickerOptions {
                    filter: self.filter,
                    content_height: self.content_height,
                    placeholder: self.placeholder.clone(),
                    enter_label: self.enter_label.clone(),
                    mode: if self.kind == "check" {
                        PickMode::Check
                    } else {
                        self.mode.unwrap_or_default()
                    },
                    checked: self.initial.as_array().cloned().unwrap_or_default(),
                    ..PickerOptions::default()
                },
            )),
            "text" | "nested" => Dialog::Text(TextView::new(
                self.lines.clone(),
                !self.fresh.is_empty() || self.kind == "nested",
                false,
            )),
            "viewer" => Dialog::Text(TextView::verbatim(&self.lines.join("\n"))),
            "log" => Dialog::Text(TextView::log(self.lines.clone(), false, true)),
            "markdown" => Dialog::Text(TextView::markdown(self.lines.join("\n"))),
            "transient" => {
                let mut spec = transient::Spec::from_wire(self.spec.clone().unwrap()).unwrap();
                spec.title.get_or_insert_with(|| self.title.clone());
                Dialog::Transient(transient::Transient::new(spec, self.body.clone()).unwrap())
            }
            "buttons" | "find" | "band" | "fields" | "help" | "context" => Dialog::Custom,
            "input" => {
                let mut input = TextInput::new(&self.label, self.initial.as_str().unwrap_or(""));
                input.body = self.body.clone();
                input.mask = self.mask;
                Dialog::Input(input)
            }
            "confirm" => Dialog::Confirm(Confirm {
                message: self.message.clone(),
                no: false,
            }),
            "table" => Dialog::Table(Table::from_csv(&self.csv)),
            kind => panic!("Unknown dialog case {kind}"),
        };
        let mut modal = Modal::new(&self.id, &self.title, dialog);
        if self.flat {
            modal.host.chrome = Chrome::Flat;
        }
        if self.extra.get("pane").and_then(Value::as_bool) == Some(true) {
            let x = self.cols / 4;
            modal.columns = Some((x, self.cols - x));
        }
        modal
    }
}

fn paint_component(
    case: &Case,
    area: Rect,
    buf: &mut ratatui::buffer::Buffer,
    metrics: Metrics,
    palette: &dyn Palette,
) -> Value {
    use dialogs::components::*;
    match case.kind.as_str() {
        "band" => {
            let spec = transient::Spec::from_wire(case.spec.clone().unwrap()).unwrap();
            let region = transient::BandRegion::over_prompt(area, 3, 3);
            let mut band = transient::Transient::new(spec, Vec::new()).unwrap();
            assert_eq!(band.step(Key::from('v')), transient::Outcome::Stay);
            band.set_option("name", "Ada".into()).unwrap();
            transient::render_band(area, buf, region, &band.spec, &band.state, palette);
            return Value::Null;
        }
        "fields" => {
            let row = |y| Rect::new(3, y, area.width - 8, 1);
            render_field(
                area,
                buf,
                row(3),
                Field {
                    kind: FieldKind::Typed,
                    text: "Ada",
                    focused: false,
                    placeholder: None,
                    cursor: None,
                },
                palette,
            );
            render_field(
                area,
                buf,
                row(5),
                Field {
                    kind: FieldKind::Toggle,
                    text: "[✓] Include files",
                    focused: true,
                    placeholder: None,
                    cursor: None,
                },
                palette,
            );
            let cursor = render_field(
                area,
                buf,
                row(7),
                Field {
                    kind: FieldKind::Typed,
                    text: "",
                    focused: true,
                    placeholder: Some("Name"),
                    cursor: Some(0),
                },
                palette,
            )
            .unwrap();
            return json!([cursor.x, cursor.y]);
        }
        "help" => {
            let sections: Vec<HelpSection> =
                serde_json::from_value(case.extra["sections"].clone()).unwrap();
            let (_, scroll) = render_help(
                area,
                buf,
                &sections,
                case.extra["scroll"].as_u64().unwrap() as usize,
                HelpChrome {
                    hovered: false,
                    metrics,
                    paper_ink: palette.color("dialog-hint").unwrap(),
                },
                palette,
            );
            return json!({"scroll":scroll.start,"max-scroll":scroll.maximum});
        }
        "context" => {
            render_context(area, buf, false, metrics, palette);
            return json!({"scroll":0,"max-scroll":0});
        }
        _ => {}
    }
    if case.kind == "find" {
        let find: Find = serde_json::from_value(
            json!({"active":true,"query":case.extra["query"],"hits":case.extra["hits"],
            "index":case.extra["index"],"total":case.extra["total"],"case":case.extra["case"]}),
        )
        .unwrap();
        let paint = render_find(area, buf, 3, &find, None, palette).unwrap();
        assert_eq!(paint.buttons.len(), 4);
        assert_eq!(find_cursor(area, 3, &find), Some(paint.cursor));
        json!([paint.cursor.x, paint.cursor.y])
    } else {
        for (x, label, button) in [
            (2, " Normal ", Button::default()),
            (
                12,
                " Accent ",
                Button {
                    accent: true,
                    ..Button::default()
                },
            ),
            (
                22,
                " Warn ",
                Button {
                    tint: Tint::Warning,
                    ..Button::default()
                },
            ),
            (
                32,
                " Plain ",
                Button {
                    plain: true,
                    ..Button::default()
                },
            ),
        ] {
            let hit = render_button(area, buf, Position::new(x, 3), label, button, palette);
            assert_eq!(hit, Rect::new(x, 3, label.len() as u16, 1));
        }
        for (x, label, primary, focused) in [
            (2, "Primary", true, false),
            (14, "Focused", false, true),
            (26, "Secondary", false, false),
        ] {
            let hit = render_action_button(
                area,
                buf,
                Position::new(x, 5),
                label,
                ActionButton { primary, focused },
                palette,
            );
            assert_eq!(hit, Rect::new(x, 5, (label.len() + 2) as u16, 1));
        }
        Value::Null
    }
}

fn result_value(result: DialogResult) -> Value {
    match result {
        DialogResult::Cancelled | DialogResult::Closed => Value::Null,
        DialogResult::Item(item) => item.id,
        DialogResult::Items(items) => Value::Array(items.into_iter().map(|i| i.id).collect()),
        DialogResult::Confirmed(yes) => json!(yes),
        DialogResult::Text(text) => json!(text),
        DialogResult::Row(row) => json!(row),
        DialogResult::Transient { action, state } => {
            json!({"action":action,"switches":state.switches,"options":state.options})
        }
    }
}

fn key(raw: &str) -> Key {
    match raw {
        "up" => Key::Up,
        "down" => Key::Down,
        "left" => Key::Left,
        "right" => Key::Right,
        "page-up" => Key::PageUp,
        "page-down" => Key::PageDown,
        "enter" => Key::Enter,
        "esc" => Key::Escape,
        "home" => Key::Home,
        "end" => Key::End,
        "tab" => Key::Tab,
        "backspace" => Key::Backspace,
        other => Key::from(other.strip_prefix("char:").unwrap().chars().next().unwrap()),
    }
}

struct CapturedPalette(BTreeMap<String, vis_tui_grid::Color>);
impl Palette for CapturedPalette {
    fn color(&self, role: &str) -> Option<Color> {
        self.0.get(role).and_then(|color| match color {
            vis_tui_grid::Color::Rgb(r, g, b) => Some(Color::Rgb(*r, *g, *b)),
            _ => None,
        })
    }
}

fn backdrop(buffer: &mut ratatui::buffer::Buffer, palette: &dyn Palette) {
    use ratatui::style::Style;
    let area = buffer.area;
    let ink = Style::default()
        .fg(palette.color("dialog-hint").unwrap())
        .bg(palette.color("terminal-bg").unwrap());
    for pos in area.positions() {
        buffer[pos].reset();
        buffer[pos].set_style(ink);
    }
    for (row, msg) in [
        (1, "Chat above the compact dialog"),
        (area.height - 2, "Chat below the compact dialog"),
    ] {
        buffer.set_string(2, row, msg, ink.add_modifier(Modifier::BOLD));
    }
}

fn read_grid(path: &std::path::Path) -> vis_tui_grid::Grid {
    serde_json::from_slice(&std::fs::read(path).unwrap()).unwrap()
}

#[test]
fn reference_dialog_walks() {
    let dir = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../golden/dialogs");
    let mut matched = 0;
    let mut total = 0;
    let mut failures = Vec::new();
    let only = std::env::var("VIS_DIALOG_CASE").ok();
    let only_theme = std::env::var("VIS_DIALOG_THEME").ok();
    for path in std::fs::read_dir(dir.join("inputs")).unwrap() {
        let path = path.unwrap().path();
        let case: Case = serde_json::from_slice(&std::fs::read(&path).unwrap())
            .unwrap_or_else(|e| panic!("{}: {e}", path.display()));
        if only.as_ref().is_some_and(|id| id != &case.id) {
            continue;
        }
        for theme in Theme::all() {
            if only_theme.as_ref().is_some_and(|name| name != &theme.name) {
                continue;
            }
            let base = format!("{}-{}-{}", case.id, case.cols, theme.name);
            let first = read_grid(&dir.join(format!("{base}-0.json")));
            let palette = CapturedPalette(first.palette.unwrap_or_default());
            let area = Rect::new(0, 0, case.cols, case.rows);
            let mut terminal = Terminal::new(TestBackend::new(case.cols, case.rows)).unwrap();
            let mut state = DialogsState::default();
            state.metrics = Metrics::from(theme);
            update(&mut state, DialogsMsg::Resize(area));
            let component = matches!(
                case.kind.as_str(),
                "find" | "buttons" | "band" | "fields" | "help" | "context"
            );
            if !component {
                update(&mut state, DialogsMsg::Open(case.modal()));
            }
            let mut fresh = case.fresh.iter();
            let mut outcome = None;
            for i in 0..=case.keys.len() {
                let path = dir.join(format!("{base}-{i}.json"));
                terminal
                    .draw(|frame| {
                        let buf = frame.buffer_mut();
                        backdrop(buf, &palette);
                        if component {
                            outcome =
                                Some(paint_component(&case, area, buf, state.metrics, &palette));
                        } else {
                            render(area, buf, &state, &palette);
                        }
                    })
                    .unwrap();
                total += 1;
                let buffer = terminal.backend().buffer();
                let expected = read_grid(&path);
                let actual = vis_tui_grid::Grid::from_buffer(buffer, &expected.theme);
                let diff = vis_tui_grid::compare(&expected, &actual);
                if diff.is_empty() {
                    vis_tui_grid::assert_grid(buffer, &path);
                    matched += 1;
                } else if failures.len() < 20 {
                    let first = diff.cells.iter().take(6).collect::<Vec<_>>();
                    failures.push(format!(
                        "{base}-{i}: {} differences; first: {first:?}",
                        diff.cells.len()
                    ));
                }
                if let Some(raw) = case.keys.get(i) {
                    for effect in update(&mut state, DialogsMsg::Key(key(raw))) {
                        match effect {
                            Effect::Finished { result, .. } => outcome = Some(result_value(result)),
                            Effect::RefreshText { .. } if case.kind == "nested" => {
                                let lines =
                                    serde_json::from_value(case.extra["child"].clone()).unwrap();
                                update(
                                    &mut state,
                                    DialogsMsg::Open(Modal::new(
                                        "child",
                                        "Child",
                                        Dialog::Text(TextView::new(lines, false, false)),
                                    )),
                                );
                            }
                            Effect::RefreshText { id } => {
                                update(
                                    &mut state,
                                    DialogsMsg::RefreshText {
                                        id,
                                        lines: fresh.next().unwrap().clone(),
                                    },
                                );
                            }
                            _ => {}
                        }
                    }
                }
            }
            assert_eq!(case.frames, case.keys.len() + 1, "{base}");
            assert_eq!(outcome, Some(case.result.clone()), "{base}");
        }
    }
    println!("Dialog grids matched: {matched}/{total}");
    assert!(total > 0);
    assert_eq!(matched, total, "{}", failures.join("\n"));
}

#[test]
fn gallery_dialog_grids_match() {
    use ratatui::buffer::Buffer;
    use serde_json::from_slice;
    use std::{fs, path::Path};
    use vis_tui_grid::{Grid, compare};

    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../golden/gallery");
    let mut failures = Vec::new();
    let mut total = 0;
    for theme in Theme::all() {
        let mut files: Vec<_> = fs::read_dir(root.join(&theme.name))
            .unwrap()
            .map(|entry| entry.unwrap().path())
            .filter(|path| {
                path.file_stem()
                    .unwrap()
                    .to_string_lossy()
                    .starts_with("dialog-")
            })
            .collect();
        files.sort();
        for path in files {
            let id = path.file_stem().unwrap().to_str().unwrap();
            let expected: Grid = from_slice(&fs::read(&path).unwrap()).unwrap();
            let input: Value =
                from_slice(&fs::read(root.join("inputs").join(path.file_name().unwrap())).unwrap())
                    .unwrap();
            let area = Rect::new(0, 0, expected.cols as u16, expected.rows as u16);
            let mut cells = Buffer::empty(area);
            if let Some(text) = input["underlay"]["text"].as_str() {
                for y in 0..input["underlay"]["repeat_rows"].as_u64().unwrap() as u16 {
                    cells.set_string(0, y, text, ratatui::style::Style::default());
                }
            }
            let picker = |items: &Value, options| {
                Dialog::Picker(Picker::new(
                    serde_json::from_value(items.clone()).unwrap(),
                    options,
                ))
            };
            let check = |items, checked| {
                Dialog::Picker(Picker::new(
                    items,
                    PickerOptions {
                        mode: PickMode::Check,
                        checked,
                        ..PickerOptions::default()
                    },
                ))
            };
            let node = &input["node"];
            let (title, dialog) = match id {
                "dialog-confirm-in-band" => (
                    input["title"].as_str().unwrap(),
                    Dialog::Confirm(Confirm {
                        message: vec![input["question"].as_str().unwrap().into()],
                        no: false,
                    }),
                ),
                "dialog-session-page" => (
                    "Sessions",
                    Dialog::Sessions(SessionPicker::new(
                        input["sessions"].as_array().unwrap().clone(),
                        None,
                    )),
                ),
                "dialog-multi-select-page" => (
                    input["title"].as_str().unwrap(),
                    check(
                        input["items"]
                            .as_array()
                            .unwrap()
                            .iter()
                            .map(|value| Item {
                                id: value.clone(),
                                label: value.as_str().unwrap().into(),
                                ..Item::default()
                            })
                            .collect(),
                        vec![],
                    ),
                ),
                "dialog-live-choice" => (
                    node["label"].as_str().unwrap(),
                    check(
                        node["options"]
                            .as_array()
                            .unwrap()
                            .iter()
                            .map(|option| Item {
                                id: option["value"].clone(),
                                label: option["label"].as_str().unwrap().into(),
                                ..Item::default()
                            })
                            .collect(),
                        node["value"].as_array().unwrap().clone(),
                    ),
                ),
                "dialog-list" | "dialog-list-in-band" | "dialog-select-shadow" => (
                    input["title"].as_str().unwrap(),
                    picker(&input["items"], PickerOptions::default()),
                ),
                _ => panic!("Unknown gallery dialog {id}"),
            };
            let mut modal = Modal::new(id, title, dialog);
            if let Some(width) = input["region"]["width"].as_u64() {
                modal.columns = Some((0, width as u16));
                modal.host.region = Some(Region {
                    anchor_row: input["region"]["anchor_row"].as_u64().map(|y| y as u16),
                });
            }
            let mut state = DialogsState::default();
            state.metrics = Metrics::from(theme);
            update(&mut state, DialogsMsg::Resize(area));
            update(&mut state, DialogsMsg::Open(modal));
            let keys = input["keys"].as_array().unwrap();
            for k in keys.iter().take(keys.len().saturating_sub(1)) {
                let k = k.as_str().unwrap();
                assert!(
                    update(
                        &mut state,
                        DialogsMsg::Key(if k == " " { Key::from(' ') } else { key(k) })
                    )
                    .is_empty()
                );
            }
            render(
                area,
                &mut cells,
                &state,
                &CapturedPalette(expected.palette.clone().unwrap()),
            )
            .unwrap();
            let actual = Grid::from_buffer(&cells, &theme.name);
            let diff = compare(&expected, &actual);
            total += 1;
            if !diff.is_empty() {
                failures.push(format!(
                    "{}: {} cells, first {:?}",
                    expected.id,
                    diff.cells.len(),
                    diff.cells.first()
                ));
            }
        }
    }
    assert_eq!(total, 70);
    assert!(failures.is_empty(), "{}", failures.join("\n"));
}

#[test]
fn snapshot_restores_only_claimed_cells_and_invalidates_after_resize() {
    use ratatui::buffer::Buffer;
    let size = Rect::new(0, 0, 12, 10);
    let mut cells = Buffer::empty(size);
    cells[(1, 1)]
        .set_symbol("a")
        .set_fg(Color::Red)
        .set_bg(Color::Black)
        .set_style(ratatui::style::Modifier::BOLD);
    let original = cells[(1, 1)].clone();
    let mut saved = Backdrop::capture(&cells, Some(Position::new(4, 3)));
    saved.claim(&mut cells, Rect::new(1, 1, 6, 6));
    cells[(1, 1)].set_symbol("x");
    cells[(10, 1)].set_symbol("b");
    saved.claim(&mut cells, Rect::new(5, 5, 4, 4));
    assert_eq!(cells[(1, 1)], original);
    assert_eq!(cells[(10, 1)].symbol(), "b");
    assert_eq!(saved.finish(&mut cells), Some(Position::new(4, 3)));
    let saved = Backdrop::capture(&cells, Some(Position::new(4, 3)));
    cells.resize(Rect::new(0, 0, 14, 10));
    assert_eq!(saved.finish(&mut cells), None);
}

#[test]
fn nested_stack_repaints_parent_and_routes_only_top_keys() {
    use crossterm::event::{KeyCode, KeyEvent, KeyModifiers};
    use ratatui::buffer::Buffer;
    let theme = Theme::by_id(vis_tui_theme::DEFAULT_ID).unwrap();
    let area = Rect::new(0, 0, 110, 42);
    let mut state = DialogsState::default();
    update(&mut state, DialogsMsg::Resize(area));
    let mut parent = Modal::new(
        "parent",
        "Parent",
        Dialog::Input(TextInput::new("Name", "abc")),
    );
    parent.columns = Some((33, 70));
    update(&mut state, DialogsMsg::Open(parent));
    let mut cells = Buffer::empty(area);
    backdrop(&mut cells, theme);
    let first = render(area, &mut cells, &state, theme).unwrap();
    let reference = cells.clone();
    assert!(first.footprint.x >= 33 && first.footprint.right() <= 103);
    update(
        &mut state,
        DialogsMsg::Open(Modal::new(
            "child",
            "Child",
            Dialog::Confirm(Confirm {
                message: vec!["Continue?".into()],
                no: false,
            }),
        )),
    );
    update(&mut state, DialogsMsg::Key(Key::Right));
    let cancel =
        Key::from_terminal(KeyEvent::new(KeyCode::Char('g'), KeyModifiers::CONTROL)).unwrap();
    assert_eq!(
        update(&mut state, DialogsMsg::Key(cancel)),
        vec![Effect::Finished {
            id: "child".into(),
            result: DialogResult::Cancelled
        }]
    );
    backdrop(&mut cells, theme);
    assert_eq!(render(area, &mut cells, &state, theme), Some(first));
    assert_eq!(cells, reference);
    let outside = Pointer {
        point: Position::new(0, 0),
        kind: PointerKind::Down,
    };
    assert!(
        update(
            &mut state,
            DialogsMsg::Pointer {
                pointer: outside,
                painted: first
            }
        )
        .is_empty()
    );
    let close = Pointer {
        point: Position::new(first.close.x, first.close.y),
        kind: PointerKind::Up,
    };
    assert_eq!(
        update(
            &mut state,
            DialogsMsg::Pointer {
                pointer: close,
                painted: first
            }
        ),
        vec![Effect::Finished {
            id: "parent".into(),
            result: DialogResult::Cancelled
        }]
    );
}

#[test]
fn palette_groups_filter_and_query_results_do_not_overwrite_newer_keys() {
    let command = |label, group, desc, show_when| Command {
        item: Item {
            description: Some(String::from(desc)),
            ..Item::from_label(label)
        },
        group: Some(String::from(group)),
        show_when,
    };
    let picker = command_palette(
        [
            command("Run", "Tools", "Execute", CommandWhen::Always),
            command("Fork chat", "Session", "Split", CommandWhen::HasTurns),
            command(
                "Thinking summary",
                "Tools",
                "Show thought",
                CommandWhen::ThinkingSummary,
            ),
            command("Open", "Session", "Switch", CommandWhen::Always),
            command("Help", "Tools", "List key bindings", CommandWhen::Always),
        ],
        false,
        false,
    );
    let labels: Vec<_> = picker
        .items
        .iter()
        .map(|item| item.label.as_str())
        .collect();
    assert_eq!(labels, ["Tools", "Run", "Help", "Session", "Open"]);
    let labels: Vec<_> = filter_items(&picker.items, "bindings")
        .into_iter()
        .map(|item| item.label.as_str())
        .collect();
    assert_eq!(labels, ["Tools", "Help"]);
    let mut state = DialogsState::default();
    update(&mut state, DialogsMsg::Resize(Rect::new(0, 0, 110, 42)));
    update(
        &mut state,
        DialogsMsg::Open(Modal::new("pick", "Commands", Dialog::Picker(picker))),
    );
    for (ch, query) in [('h', "h"), ('e', "he")] {
        assert_eq!(
            update(&mut state, DialogsMsg::Key(Key::from(ch))),
            vec![Effect::QueryChanged {
                id: "pick".into(),
                query: query.into()
            }]
        );
    }
    update(
        &mut state,
        DialogsMsg::QueryItems {
            id: "pick".into(),
            query: "he".into(),
            items: vec![Item::from_label("Remote")],
        },
    );
    update(
        &mut state,
        DialogsMsg::QueryItems {
            id: "pick".into(),
            query: "h".into(),
            items: vec![Item::from_label("Old")],
        },
    );
    update(&mut state, DialogsMsg::Key(Key::Home));
    assert_eq!(
        update(&mut state, DialogsMsg::Key(Key::Enter)),
        vec![Effect::Finished {
            id: "pick".into(),
            result: DialogResult::Item(Item::from_label("Remote"))
        }]
    );
}

#[test]
fn transient_validates_before_paint_and_keeps_secret_options_out_of_debug() {
    use transient::*;
    let good = json!({"groups":[{"items":[{"key":"p","type":"option","id":"pass","label":"Password","secret":true,"mask":"*"},
        {"key":"b","type":"switch","id":"bell","label":"Bell"},{"key":"r","type":"action","id":"run","label":"Run"}]}]});
    for (path, bad) in [
        ("/groups", json!([])),
        ("/groups/0/items/1/key", json!("p")),
        ("/groups/0/items/1/id", json!("pass")),
        ("/groups/0/items/0/mask", json!("**")),
        ("/groups/0/items/0/type", json!("switch")),
        ("/groups/0/items/0/key", json!("🚀")),
    ] {
        let mut value = good.clone();
        *value.pointer_mut(path).unwrap() = bad;
        assert!(Spec::from_wire(value).is_err(), "{path}");
    }
    let mut band = Transient::new(Spec::from_wire(good).unwrap(), vec![]).unwrap();
    assert_eq!(band.step(Key::from('B')), Outcome::Stay);
    assert!(band.state.switches.is_empty());
    assert_eq!(band.step(Key::from('b')), Outcome::Stay);
    assert!(band.state.switches.contains("bell"));
    assert_eq!(band.step(Key::from('b')), Outcome::Stay);
    assert!(band.state.switches.is_empty());
    assert!(matches!(band.step(Key::from('p')), Outcome::ReadOption(_)));
    assert!(band.set_option("pass", "   ".into()).is_err());
    band.set_option("pass", "sample-only".into()).unwrap();
    assert_eq!(
        band.spec
            .by_id("pass")
            .unwrap()
            .argument(Some("sample-only"))
            .unwrap(),
        "(••••••)"
    );
    assert!(!format!("{:?}", band.state).contains("sample-only"));
    assert_eq!(
        band.step(Key::from('r')),
        Outcome::Action("run".into(), band.state.clone())
    );
    assert_eq!(band.step(Key::Escape), Outcome::Cancel);
    let region = BandRegion {
        left: 0,
        inner_width: 40,
        hint_row: 15,
        min_row: 6,
        sideless: false,
        grid: true,
    };
    assert!(
        BandRegion {
            inner_width: 0,
            ..region
        }
        .check()
        .is_err()
    );
    assert_eq!(band_geometry(region, 100, false).wipe_top, region.min_row);
}

#[test]
fn picker_pointer_hover_and_wheel_move_but_only_matching_release_submits() {
    use ratatui::buffer::Buffer;
    let theme = Theme::by_id(vis_tui_theme::DEFAULT_ID).unwrap();
    let area = Rect::new(0, 0, 80, 30);
    let mut state = DialogsState::default();
    update(&mut state, DialogsMsg::Resize(area));
    let items = (0..6)
        .map(|id| Item {
            id: json!(id),
            label: format!("Item {id}"),
            ..Item::default()
        })
        .collect();
    update(
        &mut state,
        DialogsMsg::Open(Modal::new(
            "items",
            "Items",
            Dialog::Picker(Picker::new(
                items,
                PickerOptions {
                    content_height: true,
                    ..PickerOptions::default()
                },
            )),
        )),
    );
    let mut canvas = Buffer::empty(area);
    let painted = render(area, &mut canvas, &state, theme).unwrap();
    let point = |i| {
        let label = format!("Item {i}");
        (0..area.height)
            .find_map(|y| {
                let row = (0..area.width)
                    .map(|x| canvas[(x, y)].symbol())
                    .collect::<String>();
                row.find(&label)
                    .map(|byte| Position::new(vis_tui_width::width(&row[..byte]) as u16, y))
            })
            .unwrap()
    };
    let event = |index, kind| DialogsMsg::Pointer {
        pointer: Pointer {
            point: point(index),
            kind,
        },
        painted,
    };
    let index = |state: &DialogsState| match &state.top().unwrap().dialog {
        Dialog::Picker(picker) => picker.selected,
        _ => unreachable!(),
    };
    update(&mut state, event(2, PointerKind::Move));
    assert_eq!(index(&state), 2);
    update(&mut state, event(2, PointerKind::Wheel(3)));
    assert_eq!(index(&state), 5);
    update(&mut state, event(3, PointerKind::Down));
    assert_eq!(index(&state), 3);
    assert!(update(&mut state, event(4, PointerKind::Up)).is_empty());
    update(&mut state, event(3, PointerKind::Down));
    assert!(
        matches!(update(&mut state,event(3,PointerKind::Up)).as_slice(),[Effect::Finished {result:DialogResult::Item(item),..}] if item.id==3)
    );
}
