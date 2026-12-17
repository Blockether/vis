//! Run the settings list without starting a gateway or changing local preferences.
use crate::{render_check, workspace};

use ratatui::{
    Terminal,
    backend::TestBackend,
    layout::{Position, Rect},
    style::Style,
};
use serde_json::{Value, json};
use vis_tui::{
    dialogs,
    settings::{self, Editor, Effect, SettingsMsg, SettingsState, Target, update},
};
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

fn settings_input(folder: &str, case: &str, cols: u16, theme: &str) -> Value {
    let path = workspace::current_workspace()
        .unwrap()
        .join("apps/vis-tui/fixtures/settings")
        .join(folder)
        .join(format!("{case}-{cols}-{theme}.json"));
    serde_json::from_slice(
        &std::fs::read(&path).unwrap_or_else(|e| panic!("{}: {e}", path.display())),
    )
    .unwrap()
}

#[test]
fn settings_list_walks_show_search_and_results() {
    for (case, cols, theme, expected) in [
        ("empty", 40, "vis-dark", "No matching settings"),
        ("fold", 100, "vis-light", "Search settings"),
        ("initial", 40, "vis-light", "Search settings"),
        ("models", 100, "vis-dark", "Search settings"),
        ("no-provider", 40, "vis-dark", "Search settings"),
        ("page", 100, "vis-dark", "Search settings"),
        ("providers", 100, "vis-light", "Search settings"),
        ("reload", 40, "vis-dark", "Search settings"),
        ("reopen", 100, "vis-dark", "Search settings"),
        ("search", 40, "vis-light", "Show reasoning"),
        ("servers", 100, "vis-dark", "Search settings"),
        ("tools", 40, "vis-dark", "Search settings"),
    ] {
        let input = settings_input("inputs", case, cols, theme);
        let theme = Theme::by_id(theme).unwrap();
        let width = if cols == 40 { 30 } else { 88 };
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
        let height = 17;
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
        render_check::assert_text(terminal.backend().buffer(), case, &[expected]);
    }
    assert_eq!(settings::hints(29).len(), 3);
    assert_eq!(settings::hints(90).len(), 5);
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

#[test]
fn session_model_walks_keep_selection_and_cursor() {
    use dialogs::{DialogsMsg, DialogsState, Key};
    let key = |key: &str| match key {
        "esc" => Key::Escape,
        "enter" => Key::Enter,
        "down" => Key::Down,
        ch => Key::from(ch.chars().next().unwrap()),
    };
    for (case, cols, theme) in [
        ("clear", 124, "vis-dark"),
        ("current", 124, "vis-light"),
        ("default", 40, "vis-dark"),
        ("filter", 40, "vis-light"),
    ] {
        let input = settings_input("session-model/inputs", case, cols, theme);
        let theme = Theme::by_id(theme).unwrap();
        let rows = 34;
        let offset = u16::try_from(input["offset"].as_u64().unwrap()).unwrap();
        let mut terminal = Terminal::new(TestBackend::new(cols, rows)).unwrap();
        let mut state = DialogsState::default();
        state.metrics = dialogs::Metrics::from(theme);
        dialogs::update(
            &mut state,
            DialogsMsg::Resize(ratatui::layout::Rect::new(0, 0, cols, rows)),
        );
        let entries = settings::provider::session_model_entries(&input["router"], &input["answer"]);
        dialogs::update(
            &mut state,
            DialogsMsg::Open(settings::dialog::session_model(
                "session-a",
                entries,
                Some((offset, cols - offset)),
            )),
        );
        for k in input["keys"].as_array().unwrap() {
            dialogs::update(&mut state, DialogsMsg::Key(key(k.as_str().unwrap())));
        }
        let mut cursor = None;
        terminal
            .draw(|frame| {
                let area = frame.area();
                for row in 0..rows {
                    for col in 0..offset {
                        frame.buffer_mut()[(col, row)].set_symbol("R");
                    }
                }
                cursor = dialogs::render(area, frame.buffer_mut(), &state, theme)
                    .and_then(|paint| paint.cursor);
            })
            .unwrap();
        let coord = |i| u16::try_from(input["cursor"][i].as_u64().unwrap()).unwrap();
        assert_eq!(
            cursor,
            Some(Position::new(coord(0usize), coord(1usize))),
            "{case}"
        );
        render_check::assert_text(terminal.backend().buffer(), case, &["Session model"]);
        let buffer = terminal.backend().buffer();
        assert!((0..rows).all(|y| (0..offset).all(|x| buffer[(x, y)].symbol() == "R")));
        let effects = dialogs::update(
            &mut state,
            DialogsMsg::Key(key(input["finish"].as_str().unwrap())),
        );
        let selection = effects
            .first()
            .and_then(settings::dialog::session_model_result);
        let reference = &input["choice"];
        if reference.is_null() {
            assert_eq!(selection, None);
        } else {
            let selection = selection.expect("The modal returned a choice");
            assert_eq!(selection.session, "session-a");
            if reference["reset?"] == true {
                assert_eq!(selection.choice, None);
            } else {
                let model = selection.choice.unwrap();
                assert_eq!(reference["provider"], model.provider);
                assert_eq!(reference["model"], model.model);
            }
        }
    }
}

#[test]
fn settings_host_walks_show_the_dialog() {
    use dialogs::{DialogsMsg, DialogsState, Key};
    for (folder, case, cols, theme) in [
        ("inputs", "no-provider", 40, "vis-dark"),
        ("inputs", "providers", 100, "vis-light"),
        ("host/inputs", "search", 40, "vis-light"),
    ] {
        let input = settings_input(folder, case, cols, theme);
        let theme = Theme::by_id(theme).unwrap();
        let rows = 34;
        let area = Rect::new(0, 0, cols, rows);
        let mut host = DialogsState::default();
        host.metrics = dialogs::Metrics::from(theme);
        let mut settings = SettingsState::default();
        settings.preferences = settings::config::defaults();
        let target = Target::default();
        update(
            &mut settings,
            SettingsMsg::Open {
                target: target.clone(),
                session: None,
                focus: input["focus"].as_str().map(str::to_owned),
            },
        );
        let modal = settings::dialog::settings(&settings);
        let layout = dialogs::measure_dialog(area, modal.host, host.metrics);
        dialogs::update(&mut host, DialogsMsg::Resize(area));
        dialogs::update(&mut host, DialogsMsg::Open(modal));
        update(
            &mut settings,
            SettingsMsg::Resize {
                width: layout.content.width,
                height: layout.content.height,
                indent: u16::try_from(input["indent"].as_u64().unwrap()).unwrap(),
            },
        );
        update(
            &mut settings,
            SettingsMsg::Loaded {
                target,
                session: None,
                catalog: json!({"groups":input["groups"]}),
                router: Some(Ok(input["router"].clone())),
                mcp: Ok(input["servers"].clone()),
            },
        );
        for k in input["keys"].as_array().unwrap() {
            let key = match k.as_str().unwrap() {
                "down" => Key::Down,
                ch => Key::from(ch.chars().next().unwrap()),
            };
            let effects = dialogs::update(&mut host, DialogsMsg::Key(key));
            let [dialogs::Effect::CustomKey { id, key }] = effects.as_slice() else {
                panic!("No custom key")
            };
            assert_eq!(id, settings::dialog::SETTINGS_ID);
            let message = settings::dialog::input(layout, key.clone()).unwrap();
            assert!(update(&mut settings, message).is_empty());
        }
        let mut terminal = Terminal::new(TestBackend::new(cols, rows)).unwrap();
        terminal
            .draw(|frame| {
                dialogs::render_with(
                    area,
                    frame.buffer_mut(),
                    &host,
                    theme,
                    |modal, layout, buffer, palette| {
                        assert_eq!(modal.id, settings::dialog::SETTINGS_ID);
                        settings::dialog::paint(layout, buffer, &settings, palette)
                    },
                );
            })
            .unwrap();
        render_check::assert_text(terminal.backend().buffer(), case, &["Settings"]);
    }
}

// User report: on a slow gateway Settings opened as an empty list, and a search said
// "No matching settings" before the catalog had arrived.
#[test]
fn settings_say_loading_until_the_catalog_arrives() {
    let theme = Theme::by_id("vis-dark").unwrap();
    let paint = |state: &SettingsState| {
        let mut terminal = Terminal::new(TestBackend::new(90, 20)).unwrap();
        terminal
            .draw(|frame| settings::render(frame.area(), frame.buffer_mut(), state, theme))
            .unwrap();
        let buffer = terminal.backend().buffer().clone();
        (0..20)
            .map(|y| {
                (0..90)
                    .map(|x| buffer[(x, y)].symbol().to_owned())
                    .collect::<String>()
            })
            .collect::<Vec<_>>()
            .join("\n")
    };
    let mut state = SettingsState::default();
    let target = Target::default();
    update(
        &mut state,
        SettingsMsg::Open {
            target: target.clone(),
            session: None,
            focus: None,
        },
    );
    update(
        &mut state,
        SettingsMsg::Resize {
            width: 90,
            height: 20,
            indent: 2,
        },
    );
    assert!(paint(&state).contains("Loading settings…"));
    update(&mut state, SettingsMsg::Search('t'));
    let searching = paint(&state);
    assert!(searching.contains("Loading settings…"), "{searching}");
    assert!(!searching.contains("No matching settings"), "{searching}");
    update(
        &mut state,
        SettingsMsg::Inventory {
            target,
            session: None,
            inventory: sample(),
        },
    );
    assert!(!paint(&state).contains("Loading settings…"));
}

fn fleet_settings() -> SettingsState {
    let mut state = SettingsState::default();
    let target = Target::default();
    update(
        &mut state,
        SettingsMsg::Open {
            target: target.clone(),
            session: None,
            focus: None,
        },
    );
    update(
        &mut state,
        SettingsMsg::Resize {
            width: 90,
            height: 40,
            indent: 2,
        },
    );
    let ok = json!({"is_authenticated":true,"auth_state":"verified"});
    update(
        &mut state,
        SettingsMsg::Loaded {
            target,
            session: None,
            catalog: json!({"groups":[]}),
            router: Some(Ok(json!({
            "default_provider":"openai-codex","default_model":"gpt-5",
            "fallback_provider":"zai","fallback_model":"glm-4.6",
            "providers":[
                {"id":"openai-codex","label":"OpenAI Codex","auth_kind":"oauth","is_managed":false,
                 "models":["gpt-5","gpt-5-mini"],"status":ok,
                 "limits":{"dynamic":{"reset_credits":{"available_count":2}}}},
                {"id":"zai","label":"Zhipu","auth_kind":"api-key","models":["glm-4.6"],"status":ok}
            ]}))),
            mcp: Ok(
                json!({"servers":[{"name":"docs","transport":"streamable_http",
                "url":"https://mcp.test/","enabled":true,"is_managed":true,"is_connected":true,"tools":3}]}),
            ),
        },
    );
    state
}

fn enter_on(state: &mut SettingsState, label: &str) -> Editor {
    for c in label.chars() {
        update(state, SettingsMsg::Search(c));
    }
    for _ in 0..8 {
        if state.selected().is_some_and(|r| r.label == label) {
            break;
        }
        update(state, SettingsMsg::Down);
    }
    let [Effect::OpenEditor(editor)] = &update(state, SettingsMsg::Enter)[..] else {
        panic!("Enter on {label} opened no editor")
    };
    *editor.clone()
}

fn row_of(state: &SettingsState, id: &str) -> Box<settings::Row> {
    Box::new(state.rows.iter().find(|r| r.id == id).unwrap().clone())
}

#[test]
fn providers_opens_and_saves_the_top_level_subagent_model_order() {
    let mut state = fleet_settings();
    let target = Target::default();
    update(
        &mut state,
        SettingsMsg::Loaded {
            target,
            session: None,
            catalog: json!({"groups":[
                {"id":"general", "title":"General", "toggles":[
                    {"id":"agent_name", "label":"Agent name", "type":"string"}
                ]},
                {"id":"providers", "title":"Providers", "toggles":[
                    {"id":"subagent_models", "label":"Subagent models", "type":"object",
                     "editor":"models", "value":{"mode":"recommended", "preset":"balanced", "custom":null}}
                ]}
            ]}),
            router: Some(Ok(json!({"providers":[]}))),
            mcp: Ok(json!({"servers":[]})),
        },
    );
    assert!(!state.rows.iter().any(|row| row.id == "agent_name"));
    let index = state
        .rows
        .iter()
        .position(|row| row.id == "subagent_models")
        .unwrap();
    let section = state.rows[..index]
        .iter()
        .rfind(|row| row.kind == settings::Kind::Section)
        .unwrap();
    assert_eq!(section.id, "providers");
    let Editor::ModelPriority { row, step, .. } = enter_on(&mut state, "Subagent models") else {
        panic!("No model priority editor")
    };
    assert_eq!(row.depth, 0);
    assert_eq!(step, settings::models::Step::Mode);
    let order = json!({"mode":"custom", "preset":"balanced", "custom":[
        {"provider":"openai", "model":"gpt-5"}
    ]});
    assert!(matches!(
        update(&mut state, SettingsMsg::SetValue { row: Box::new(row), value: order.clone() })
            .as_slice(),
        [Effect::ChangeSetting { id, action: "value", value: Some(value), .. }]
            if id == "subagent_models" && value == &order
    ));
}

// User report: Enter on a provider showed only its status and limits. Users expect
// the provider commands there.
#[test]
fn enter_on_a_provider_offers_its_commands_and_each_command_reaches_the_gateway() {
    use settings::{ProviderOp, provider::Verb};
    let mut state = fleet_settings();
    let Editor::ProviderActions { actions, .. } = enter_on(&mut state, "OpenAI Codex") else {
        panic!("No provider commands")
    };
    let keys: String = actions.iter().map(|a| a.key).collect();
    assert_eq!(keys, "tasrx");
    assert!(
        actions
            .iter()
            .any(|a| a.label == "Reset limits... (2 available)")
    );

    let codex = row_of(&state, "openai-codex");
    // Remove asks first. Only the confirmed answer sends the removal.
    let [Effect::OpenEditor(confirm)] = &update(
        &mut state,
        SettingsMsg::ProviderVerb {
            row: codex.clone(),
            verb: Verb::Remove,
        },
    )[..] else {
        panic!("Remove did not ask")
    };
    let Editor::Confirm { effect, .. } = confirm.as_ref() else {
        panic!("No confirmation")
    };
    assert!(matches!(
        &update(&mut state, SettingsMsg::Run(effect.clone()))[..],
        [Effect::Provider { id, op: ProviderOp::Remove, .. }] if id == "openai-codex"
    ));
    assert!(matches!(
        &update(
            &mut state,
            SettingsMsg::ProviderVerb {
                row: codex.clone(),
                verb: Verb::ResetLimits
            }
        )[..],
        [Effect::Provider {
            op: ProviderOp::CheckReset,
            ..
        }]
    ));
    assert!(matches!(
        &update(&mut state, SettingsMsg::ProviderVerb { row: codex, verb: Verb::Authenticate })[..],
        [Effect::Auth { owner: settings::Owner::Provider(id), op: settings::AuthOp::Start, .. }] if id == "openai-codex"
    ));
}

// Provider accounts: a command names the account the person chose; add asks for a label.
#[test]
fn an_account_command_names_that_account_and_add_asks_for_a_label() {
    use settings::{AuthOp, Owner, ProviderOp, provider::Verb};
    let fixture: Value = serde_json::from_str(include_str!(
        "../../../../../../contract/fixtures/provider-accounts.json"
    ))
    .unwrap();
    let mut state = fleet_settings();
    let mut codex = row_of(&state, "openai-codex");
    codex.data["accounts"] = fixture["row"]["accounts"].clone();
    let mut verb = |verb| {
        update(
            &mut state,
            SettingsMsg::ProviderVerb {
                row: codex.clone(),
                verb,
            },
        )
    };
    assert!(matches!(
        &verb(Verb::Account(1))[..],
        [Effect::Auth { owner: Owner::Account { provider, account, label }, op: AuthOp::Start, .. }]
            if provider == "openai-codex" && account == "9b8a7c6d-5e4f-4a3b-8c2d-1e0f9a8b7c6d" && label == "private"
    ));
    assert!(matches!(
        &verb(Verb::Account(0))[..],
        [Effect::Auth { owner: Owner::Account { account, .. }, op: AuthOp::Logout, .. }]
            if account == "5f1c2a3e-8d4b-4c6a-9e1f-0a2b3c4d5e6f"
    ));
    let [Effect::OpenEditor(ask)] = &verb(Verb::AddAccount)[..] else {
        panic!("Add Account asked nothing")
    };
    let Editor::Text { row, .. } = ask.as_ref() else {
        panic!("Add Account asked for no label")
    };
    let mut submit = |value: &str| {
        update(
            &mut state,
            SettingsMsg::Submit {
                row: Box::new(row.clone()),
                value: value.into(),
            },
        )
    };
    assert!(matches!(
        &submit(" home ")[..],
        [Effect::Provider { id, op: ProviderOp::AddAccount { label }, .. }]
            if id == "openai-codex" && label == "home"
    ));
    assert!(matches!(&submit("a/b")[..], [Effect::OpenEditor(_)]));
}

// User report: Enter on an MCP server in Settings did nothing, and Edit was missing.
#[test]
fn enter_on_an_mcp_server_offers_its_commands() {
    use settings::{McpOp, mcp::Verb};
    let mut state = fleet_settings();
    let Editor::McpActions { actions, .. } = enter_on(&mut state, "docs") else {
        panic!("No MCP commands")
    };
    let keys: String = actions.iter().map(|a| a.key).collect();
    assert_eq!(keys, "kdcxav");
    let docs = row_of(&state, "docs");
    let [Effect::OpenEditor(form)] = &update(
        &mut state,
        SettingsMsg::McpVerb {
            row: docs.clone(),
            verb: Verb::Edit,
        },
    )[..] else {
        panic!("Edit opened no form")
    };
    let Editor::McpForm { form, .. } = form.as_ref() else {
        panic!("No MCP form")
    };
    assert!(matches!(
        &update(&mut state, SettingsMsg::SaveMcp { row: docs.clone(), form: Box::new(form.clone()) })[..],
        [Effect::Mcp { name, op: McpOp::Edit(write), .. }] if name == "docs" && write.server["url"] == "https://mcp.test/"
    ));
    assert!(matches!(
        &update(&mut state, SettingsMsg::McpVerb { row: docs.clone(), verb: Verb::Disable })[..],
        [Effect::Mcp { name, op: McpOp::Enable(false), .. }] if name == "docs"
    ));
    let [Effect::OpenEditor(details)] = &update(
        &mut state,
        SettingsMsg::McpVerb {
            row: docs,
            verb: Verb::Details,
        },
    )[..] else {
        panic!("No details")
    };
    assert!(
        matches!(details.as_ref(), Editor::Message { body, .. } if body.contains("URL: https://mcp.test/"))
    );
}

// Lab report: the Rust gateway tags the provider rows and sends no top-level routes.
// Settings showed the first provider as the default after another one was chosen.
#[test]
fn provider_rows_follow_the_route_tags_of_the_gateway() {
    let fleet = json!({"providers":[
        {"id":"golden","models":["golden-chat"],"is_default":false,"is_fallback":true,"fallback_model":"golden-chat"},
        {"id":"spare","models":["golden-chat","spare-small"],"is_default":true,"default_model":"spare-small"}
    ]});
    let rows = settings::provider::rows(&fleet);
    assert!(
        rows[0].description.starts_with("fallback → golden-chat"),
        "{}",
        rows[0].description
    );
    assert!(!rows[0].description.contains("default"));
    assert!(
        rows[1].description.starts_with("default → spare-small"),
        "{}",
        rows[1].description
    );
    assert_eq!(rows[1].data["is_default"], true);
    assert_eq!(rows[0].data["is_fallback"], true);
}
