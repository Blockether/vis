//! Run the settings list without starting a gateway or changing local preferences.
#![allow(dead_code)] // Some of the feature API is called only by the shell.
#[path = "../src/settings.rs"]
mod settings;

use ratatui::{Terminal, backend::TestBackend, style::Style};
use serde_json::{Value, json};
use settings::{Editor, Effect, SettingsMsg, SettingsState, Target, update};
use vis_tui_grid::{Grid, assert_grid};
use vis_tui_theme::{Palette, Theme};

fn from_key(key: &str) -> SettingsMsg {
    match key {
        "left" => SettingsMsg::Left,
        "right" => SettingsMsg::Right,
        "up" => SettingsMsg::Up,
        "down" => SettingsMsg::Down,
        "page-down" => SettingsMsg::PageDown,
        "page-up" => SettingsMsg::PageUp,
        "home" => SettingsMsg::Home,
        "end" => SettingsMsg::End,
        "enter" => SettingsMsg::Enter,
        "esc" => SettingsMsg::Escape,
        "backspace" => SettingsMsg::Backspace,
        other => {
            assert_eq!(other.chars().count(), 1, "Unknown test key");
            SettingsMsg::Search(other.chars().next().unwrap())
        }
    }
}

#[test]
fn settings_grid_walks() {
    let root = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../golden/settings");
    let mut paths: Vec<_> = std::fs::read_dir(&root)
        .expect("Exported grid files")
        .map(|entry| entry.unwrap().path())
        .filter(|p| p.extension().and_then(|ext| ext.to_str()) == Some("json"))
        .collect();
    paths.sort();
    let mut checked = 0;
    for path in &paths {
        let grid: Grid = serde_json::from_slice(&std::fs::read(path).unwrap()).unwrap();
        let input: Value = serde_json::from_slice(
            &std::fs::read(root.join("inputs").join(path.file_name().unwrap())).unwrap(),
        )
        .unwrap();
        let theme = Theme::by_id(&grid.theme).unwrap();
        for (role, color) in grid.palette.as_ref().unwrap() {
            assert_eq!(
                theme.color(role),
                color.to_string().parse::<ratatui::style::Color>().unwrap()
            );
        }
        let mut state = SettingsState::default();
        let target = Target::default();
        update(
            &mut state,
            SettingsMsg::Open {
                target: target.clone(),
                session: None,
                focus: input["focus"].as_str().map(str::to_owned),
            },
        );
        let (width, height) = (
            u16::try_from(grid.cols).unwrap(),
            u16::try_from(grid.rows).unwrap(),
        );
        update(
            &mut state,
            SettingsMsg::Resize {
                width,
                height,
                indent: u16::try_from(input["indent"].as_u64().unwrap()).unwrap(),
            },
        );
        let reply = if input["router"].is_object() {
            state.preferences = settings::config::defaults();
            SettingsMsg::Loaded {
                target,
                session: None,
                catalog: json!({"groups":input["groups"]}),
                router: Some(Ok(input["router"].clone())),
                mcp: Ok(input["servers"].clone()),
                agent: Some(input["agent"].clone()),
            }
        } else {
            SettingsMsg::Inventory {
                target,
                session: None,
                inventory: input["groups"].clone(),
            }
        };
        update(&mut state, reply);
        for key in input["keys"].as_array().unwrap() {
            update(&mut state, from_key(key.as_str().unwrap()));
        }
        let mut terminal = Terminal::new(TestBackend::new(width, height)).unwrap();
        terminal
            .draw(|frame| {
                let area = frame.area();
                frame.buffer_mut().set_style(
                    area,
                    Style::default().bg(Palette::color(theme, "dialog-bg").unwrap()),
                );
                settings::render(area, frame.buffer_mut(), &state, theme);
            })
            .unwrap();
        assert_grid(terminal.backend().buffer(), path);
        checked += 1;
    }
    assert_eq!(checked, 240);
    assert_eq!(settings::hints(29).len(), 3);
    assert_eq!(settings::hints(90).len(), 6);
    println!("{checked}/{} settings list grids match", paths.len());
}

fn sample() -> Value {
    json!([
        {"id":"first","title":"First","toggles":[{"id":"one","type":"boolean","enabled":false,"label":"One"}]},
        {"id":"second","title":"Second","toggles":[{"id":"two","type":"string","value":"saved","label":"Two","description":"Description only"}]},
        {"id":"third","title":"Third","toggles":[{"id":"three","type":"enum","value":"auto","label":"Three","choices":["off","auto","on"]}]}
    ])
}

#[test]
fn fold_search_focus_and_escape_do_not_change_settings() {
    let mut state = SettingsState::from_catalog(&sample(), Target::default(), Default::default());
    assert_eq!(state.selected().unwrap().id, "one");
    assert!(update(&mut state, SettingsMsg::Left).is_empty());
    assert_eq!(state.selected().unwrap().id, "first");
    assert!(update(&mut state, SettingsMsg::Enter).is_empty());
    assert_eq!(state.selected().unwrap().id, "one");
    update(&mut state, SettingsMsg::Down);
    assert_eq!(state.selected().unwrap().id, "two");
    update(&mut state, SettingsMsg::Left);
    assert_eq!(state.selected().unwrap().id, "second");
    for c in "description".chars() {
        update(&mut state, SettingsMsg::Search(c));
    }
    assert_eq!(state.selected().unwrap().id, "two");
    assert!(update(&mut state, SettingsMsg::Escape).is_empty());
    assert_eq!(state.query(), "");
    assert_eq!(update(&mut state, SettingsMsg::Escape), vec![Effect::Close]);
}

#[test]
fn edits_use_stable_ids_and_only_send_changed_enum_values() {
    let mut state = SettingsState::from_catalog(&sample(), Target::default(), Default::default());
    let result = update(&mut state, SettingsMsg::Enter);
    assert!(matches!(&result[..], [Effect::ChangeSetting{id,action:"toggle",..}] if id == "one"));
    update(&mut state, SettingsMsg::End);
    let result = update(&mut state, SettingsMsg::Enter);
    let [Effect::OpenEditor(editor)] = &result[..] else {
        panic!("No enum editor")
    };
    let Editor::Choice {
        row,
        choices,
        initial,
    } = editor.as_ref()
    else {
        panic!("No enum choice")
    };
    assert_eq!(choices, &["off", "auto", "on"]);
    assert_eq!(*initial, 1);
    let row = Box::new(row.clone());
    assert!(
        update(
            &mut state,
            SettingsMsg::SetValue {
                row: row.clone(),
                value: json!("extra")
            }
        )
        .is_empty()
    );
    assert!(
        update(
            &mut state,
            SettingsMsg::SetValue {
                row: row.clone(),
                value: json!("auto")
            }
        )
        .is_empty()
    );
    assert!(
        matches!(&update(&mut state,SettingsMsg::SetValue {row,value:json!("on")})[..], [Effect::ChangeSetting{id,action:"value",value:Some(v),..}] if id == "three" && *v == "on")
    );
}

#[test]
fn replies_for_a_different_settings_target_cannot_replace_the_open_catalog() {
    let target = Target {
        scope: "project".into(),
        id: "p1".into(),
        label: "Example".into(),
    };
    let mut state = SettingsState::from_catalog(&sample(), target.clone(), Default::default());
    update(
        &mut state,
        SettingsMsg::Open {
            target: target.clone(),
            session: Some("session-a".into()),
            focus: None,
        },
    );
    update(
        &mut state,
        SettingsMsg::Inventory {
            target: target.clone(),
            session: Some("session-b".into()),
            inventory: sample(),
        },
    );
    assert!(state.rows.is_empty());
    update(
        &mut state,
        SettingsMsg::Inventory {
            target,
            session: Some("session-a".into()),
            inventory: sample(),
        },
    );
    assert_eq!(state.rows.len(), 6);
    assert_eq!(state.title(), "Project settings: Example");
}
