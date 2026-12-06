//! Bind the navigator and settings reducers to the foreground dialog stack.

use ratatui::layout::Rect;

use crate::{
    dialogs::{self, DialogResult, DialogsMsg, Key},
    navigator::{
        self,
        browser::{self, BrowserMsg},
        modal::{self, Outcome},
    },
    network::{Feature, FeatureReply},
    settings::{self, SettingsMsg, startup},
    state::{App, Message, SessionState},
};

use super::runtime::{Input, Runtime};

impl Runtime {
    pub fn poll_task_log(&mut self, force: bool) -> Option<Feature> {
        if !self.dialogs.top().is_some_and(|m| m.id == "task-log") {
            return None;
        }
        let (log, due) = self.task_log.as_mut()?;
        if force || due.is_some_and(|due| std::time::Instant::now() >= due) {
            due.take()?;
            return Some(Feature::TaskLog(log.clone()));
        }
        None
    }

    pub fn open_browser(&mut self, app: &App) -> Input {
        if self.browser.sessions.is_empty() {
            self.browser.sessions = app
                .sessions
                .iter()
                .filter_map(|row| serde_json::to_value(row).ok())
                .collect();
        }
        self.browser.drafts = self
            .navigator
            .tabs
            .iter()
            .map(|tab| (tab.session_id.clone(), tab.clone()))
            .collect();
        self.reopen_browser(app.active_session().map(|s| s.id.clone()))
    }

    fn reopen_browser(&mut self, active: Option<String>) -> Input {
        let effects = browser::update(&mut self.browser, BrowserMsg::Open { active });
        let modal = modal::browser_modal(&self.browser, self.dialogs.area);
        dialogs::update(&mut self.dialogs, DialogsMsg::Open(modal));
        let mut input = self.navigator_effects(effects);
        input.requests.push(Feature::BrowserCatalog);
        input.repaint = true;
        input
    }

    pub fn browser_input(&mut self, msg: BrowserMsg) -> Input {
        let effects = browser::update(&mut self.browser, msg);
        self.after_browser(effects)
    }

    fn after_browser(&mut self, effects: Vec<navigator::Effect>) -> Input {
        if !self.browser.open
            && self
                .dialogs
                .top()
                .is_some_and(|m| m.id == modal::BROWSER_ID)
        {
            dialogs::update(&mut self.dialogs, DialogsMsg::Close(DialogResult::Closed));
        }
        if let Some(top) = self.dialogs.top_mut()
            && top.id == modal::BROWSER_ID
        {
            top.title = self.browser.title().into();
        }
        let mut input = self.navigator_effects(effects);
        input.repaint = true;
        input
    }

    pub fn fleet_sidebar_tick(&mut self, app: &App, now: u64) -> Input {
        if self
            .navigator_tick_ms
            .is_some_and(|last| now.saturating_sub(last) < 1_000)
        {
            return Input::default();
        }
        self.navigator_tick_ms = Some(now);
        let dirty = app.dirty_session_ids().map(str::to_owned).collect();
        let effects = navigator::update(
            &mut self.navigator,
            navigator::NavigatorMsg::SafetyPoll { now, dirty },
        );
        self.navigator_effects(effects)
    }

    pub fn fleet_gap(&mut self) -> Input {
        let mut out = self.browser_input(BrowserMsg::FleetGap);
        if self.navigator.open {
            out.merge(
                self.navigator_input(navigator::NavigatorMsg::Refresh(self.dialogs.area.height)),
            );
        }
        out
    }

    pub fn navigator_input(&mut self, msg: navigator::NavigatorMsg) -> Input {
        let effects = navigator::update(&mut self.navigator, msg);
        let mut input = self.navigator_effects(effects);
        input.repaint = true;
        input
    }

    pub fn open_settings(&mut self, msg: SettingsMsg) -> Input {
        let mut preferences = settings::config::defaults();
        preferences.extend(settings::config::load_raw(&vis_tui_wire::target::vis_home()));
        self.settings.preferences = preferences;
        let input = self.settings_input(msg);
        dialogs::update(
            &mut self.dialogs,
            DialogsMsg::Open(settings::dialog::settings(&self.settings)),
        );
        input
    }

    pub fn settings_input(&mut self, msg: SettingsMsg) -> Input {
        let mut input = Input {
            repaint: true,
            ..Input::default()
        };
        for effect in settings::update(&mut self.settings, msg) {
            match effect {
                settings::Effect::Close => {
                    if self
                        .dialogs
                        .top()
                        .is_some_and(|m| m.id == settings::dialog::SETTINGS_ID)
                    {
                        dialogs::update(&mut self.dialogs, DialogsMsg::Close(DialogResult::Closed));
                    }
                    if matches!(self.startup.providers_closed(), startup::Action::Retry) {
                        input.requests.push(Feature::CreateSession);
                    }
                }
                settings::Effect::OpenEditor(editor) => self.settings_editor(*editor),
                effect => input
                    .requests
                    .push(Feature::Settings(effect, self.settings.session.clone())),
            }
        }
        input
    }

    fn navigator_effects(&mut self, effects: Vec<navigator::Effect>) -> Input {
        let mut input = Input::default();
        for effect in effects {
            use navigator::Effect::*;
            match effect {
                Query { mut query, reply } => {
                    if let vis_tui_wire::navigator::Query::Search(search) = &mut query
                        && !search.query.is_empty()
                        && matches!(reply, navigator::Reply::BrowserPage { .. })
                    {
                        search.limit = 60;
                        search.include_archived = !search.only_archived;
                    }
                    input.requests.push(Feature::Navigation(query, reply));
                }
                Mutate(mutation) => input.requests.push(Feature::Mutate(mutation)),
                ReorderSession { id, delta } => input
                    .requests
                    .push(Feature::ReorderProjectSession { id, delta }),
                OpenSession(id) => input.open = Some(id),
                SessionDeleted(id) => input
                    .messages
                    .push(crate::state::Message::DeleteSession(id)),
                Settings(target) => {
                    use navigator::menu::Target::*;
                    let (scope, id) = match target {
                        Project(id) => ("project", id),
                        Group { id, .. } => ("group", id),
                        Session { id, .. } => ("session", id),
                    };
                    input.merge(self.open_settings(SettingsMsg::Open {
                        target: settings::Target {
                            scope: scope.into(),
                            id,
                            label: String::new(),
                        },
                        session: self.browser.active.clone(),
                        focus: None,
                    }));
                }
                Copy(text) => input.copy = Some(text),
                Dialog(intent) => self.open_navigator_modal(modal::action(intent)),
                ChooseSearchProject(projects) => {
                    self.open_navigator_modal(modal::search_project(&projects))
                }
                ChooseSearchGroups { groups, selected } => {
                    self.open_navigator_modal(modal::search_groups(&groups, &selected))
                }
                SetBrowserFavorite { id, favorite } => {
                    input
                        .requests
                        .push(Feature::SetBrowserFavorite { id, favorite });
                }
                ChooseSessionGroup(target) => {
                    if let navigator::menu::Target::Session { project, .. } = &target {
                        if project.is_empty() {
                            use crate::agent_team::notifications::{Level, Notice};
                            let now = crate::clock::now_ms();
                            self.team.notifications.push(Notice {
                                id: format!("navigator:group:{now}"),
                                text: "Add this session to a project first - groups live inside one".into(),
                                level: Level::Warn,
                                ttl_ms: Some(1500),
                                ..Notice::default()
                            }, now as i64);
                        } else {
                            let mut groups: Vec<_> = self
                                .browser
                                .groups
                                .values()
                                .filter(|group| {
                                    group["project_id"].as_str() == Some(project.as_str())
                                })
                                .cloned()
                                .collect();
                            groups.sort_by(|a, b| a["name"].as_str().cmp(&b["name"].as_str()));
                            if let Some(request) = modal::assign_group(target, &groups) {
                                self.open_navigator_modal(request);
                            }
                        }
                    }
                }
                ChooseSessionProject(target) => {
                    self.open_navigator_modal(modal::assign_project(
                        target,
                        &self.browser.projects,
                    ));
                }
                ForkPoints {
                    session,
                    data: Ok(data),
                } => {
                    if let Some(request) = modal::fork_points(session, &data) {
                        self.open_navigator_modal(request);
                    }
                }
                NewSession { group, .. } => input
                    .requests
                    .push(group.map_or(Feature::CreateSession, Feature::CreateSessionInGroup)),
                Help { open: true, items } => self.open_navigator_modal(modal::help(items)),
                _ => {}
            }
        }
        input
    }

    pub(super) fn session_action(&mut self, session: &SessionState, verb: &str) -> Input {
        use navigator::menu::{Dialog, Target};
        use vis_tui_wire::navigator::Mutation;
        let mut input = Input {
            repaint: true,
            ..Input::default()
        };
        let target = Target::Session {
            project: session.project_id.clone().unwrap_or_default(),
            group: session.group_id.clone(),
            id: session.id.clone(),
        };
        match verb {
            "delete-session" => self.open_navigator_modal(modal::action(Dialog::Delete {
                targets: vec![target],
                label: "this session".into(),
            })),
            "rename-session" => self.open_navigator_modal(modal::action(Dialog::Rename {
                target,
                current: session.summary.title.clone().unwrap_or_default(),
            })),
            "archive-session" => input.requests.push(Feature::Mutate(Mutation::EditSession {
                id: session.id.clone(),
                edit: serde_json::json!({"archived": !session.archived}),
            })),
            _ => {}
        }
        input
    }

    fn open_navigator_modal(&mut self, request: modal::Request) {
        self.navigator_intents
            .insert(request.modal.id.clone(), request.intent);
        dialogs::update(&mut self.dialogs, DialogsMsg::Open(request.modal));
    }

    pub fn custom_input(&mut self, id: &str, key: Key) -> Input {
        let Some(top) = self.dialogs.top() else {
            return Input::default();
        };
        let layout = dialogs::measure_dialog(self.dialogs.area, top.host, self.dialogs.metrics);
        match id {
            modal::BROWSER_ID => {
                let effects = modal::browser_key(&mut self.browser, layout, key);
                self.after_browser(effects)
            }
            settings::dialog::SETTINGS_ID => settings::dialog::input(layout, key)
                .map_or_else(Input::default, |msg| self.settings_input(msg)),
            _ => Input::default(),
        }
    }

    pub fn finish_dialog(&mut self, id: &str, result: DialogResult) -> Input {
        if id == super::session_apps::PICKER {
            return self.finish_session_app_picker(result);
        }
        if id == super::live_keys::CONTROLS {
            return self.finish_live_controls(result);
        }
        if id == super::settings_editor::ID {
            return self.finish_settings_editor(result);
        }
        if id == modal::BROWSER_ID {
            return self.browser_input(BrowserMsg::Close);
        }
        if id == settings::dialog::SETTINGS_ID {
            return self.settings_input(SettingsMsg::Escape);
        }
        let mut input = Input::default();
        if let Some(intent) = self.navigator_intents.remove(id) {
            for outcome in modal::finish(intent, result) {
                match outcome {
                    Outcome::Mutate(mutation) => input.requests.push(Feature::Mutate(mutation)),
                    Outcome::MoveSession {
                        mutation,
                        notice,
                        reopen,
                    } => {
                        input.requests.push(Feature::MoveNavigatorSession {
                            mutation,
                            notice,
                            reopen,
                        });
                    }
                    Outcome::ReopenBrowser => {
                        input.merge(self.reopen_browser(self.browser.active.clone()));
                    }
                    Outcome::CreateProjectAndAssign { name, session } => {
                        input.requests.push(Feature::CreateNavigatorDestination {
                            create: vis_tui_wire::navigator::Mutation::CreateProject {
                                name,
                                root: String::new(),
                            },
                            sessions: vec![session],
                        })
                    }
                    Outcome::CreateGroupAndMove {
                        project,
                        root,
                        name,
                        color,
                        sessions,
                    } => input.requests.push(Feature::CreateNavigatorDestination {
                        create: vis_tui_wire::navigator::Mutation::CreateGroup {
                            project,
                            root,
                            name,
                            color,
                        },
                        sessions,
                    }),
                    Outcome::Show(next) => self.open_navigator_modal(*next),
                    Outcome::SearchProject(project) => {
                        input.merge(self.browser_input(BrowserMsg::Project(project)))
                    }
                    Outcome::SearchGroups(groups) => {
                        input.merge(self.browser_input(BrowserMsg::Groups(groups)))
                    }
                    _ => {}
                }
            }
        }
        input
    }

    pub fn feature_reply(&mut self, app: &App, reply: FeatureReply, now: u64) -> Input {
        use navigator::Reply;
        match reply {
            FeatureReply::Keybinding { sid, label, result } => {
                use crate::agent_team::notifications::{Level, Notice};
                let (text, level) = match result {
                    Err(error) => (format!("{label} failed: {error}"), Level::Error),
                    Ok(data) => {
                        let text = data["title"]
                            .as_str()
                            .filter(|s| !s.is_empty())
                            .or_else(|| {
                                data["body"]
                                    .as_str()?
                                    .lines()
                                    .next()
                                    .filter(|s| !s.is_empty())
                            });
                        if data["status"] == "error" {
                            (
                                text.map_or_else(|| format!("{label} failed"), str::to_owned),
                                Level::Error,
                            )
                        } else if let Some(text) = text {
                            (text.into(), Level::Info)
                        } else {
                            return Input::default();
                        }
                    }
                };
                self.team.notifications.push(
                    Notice {
                        id: format!("binding:{sid}:{now}"),
                        text,
                        level,
                        ttl_ms: Some(3000),
                        ..Notice::default()
                    },
                    now as i64,
                );
                Input {
                    repaint: true,
                    ..Input::default()
                }
            }
            FeatureReply::AttachmentPicker(sid, picker) => {
                if app
                    .active_session()
                    .is_some_and(|session| session.id == sid)
                {
                    self.attachment_picker_reply(picker)
                } else {
                    Input::default()
                }
            }
            FeatureReply::StagedAttachments(sid, admission) => {
                if app
                    .active_session()
                    .is_some_and(|session| session.id == sid)
                {
                    self.attachment_admission(admission)
                } else {
                    Input::default()
                }
            }
            FeatureReply::LocalNotice(message) => Input {
                messages: vec![message],
                repaint: true,
                ..Input::default()
            },
            FeatureReply::FleetAppAction { id, kind, outcome } => {
                self.global_action_reply(id, kind, outcome)
            }
            FeatureReply::BrowserCatalog(Ok(value)) => self.browser_input(BrowserMsg::Catalog {
                projects: value["projects"].as_array().cloned().unwrap_or_default(),
                groups: value["session_groups"]
                    .as_array()
                    .into_iter()
                    .flatten()
                    .filter_map(|row| Some((row["id"].as_str()?.to_owned(), row.clone())))
                    .collect(),
            }),
            FeatureReply::Navigation(Reply::BrowserPage { generation }, result) => {
                self.browser_input(BrowserMsg::Page { generation, result })
            }
            FeatureReply::Navigation(
                Reply::BrowserPreview {
                    session,
                    generation,
                },
                result,
            ) => self.browser_input(BrowserMsg::Preview {
                id: session,
                generation,
                result,
            }),
            FeatureReply::Navigation(reply, result) => {
                self.navigator_input(navigator::NavigatorMsg::Wire(reply, result))
            }
            FeatureReply::NavigatorMoved {
                mutation,
                result,
                notice,
                reopen,
            } => {
                use crate::agent_team::notifications::{Level, Notice};
                let (text, level) = match &result {
                    Ok(row) => {
                        self.browser.remember_placement(row);
                        (notice.into(), Level::Success)
                    }
                    Err(error) => (format!("Could not move session: {error}"), Level::Warn),
                };
                let mut input = self.navigator_input(navigator::NavigatorMsg::Mutation(
                    mutation,
                    result,
                    self.dialogs.area.height,
                ));
                self.team.notifications.push(
                    Notice {
                        id: format!("navigator:move:{now}"),
                        text,
                        level,
                        ttl_ms: Some(1500),
                        ..Notice::default()
                    },
                    now as i64,
                );
                if reopen {
                    input.merge(self.open_browser(app));
                }
                input
            }
            FeatureReply::BrowserFavorite {
                mutation,
                favorite,
                result,
            } => {
                let error = result.as_ref().err().cloned();
                let mut input = self.navigator_input(navigator::NavigatorMsg::Mutation(
                    mutation,
                    result,
                    self.dialogs.area.height,
                ));
                use crate::agent_team::notifications::{Level, Notice};
                let (text, level) = match error {
                    Some(body) => {
                        let verb = if favorite { "star" } else { "unstar" };
                        (format!("Could not {verb} session: {body}"), Level::Warn)
                    }
                    None => (
                        (if favorite {
                            "Starred session"
                        } else {
                            "Unstarred session"
                        })
                        .into(),
                        Level::Success,
                    ),
                };
                self.team.notifications.push(
                    Notice {
                        id: format!("navigator:favorite:{now}"),
                        text,
                        level,
                        ttl_ms: Some(1500),
                        ..Notice::default()
                    },
                    now as i64,
                );
                input.merge(self.open_browser(app));
                input
            }
            FeatureReply::Mutated(mutation, result) => {
                let error = result.as_ref().err().cloned();
                let input = self.navigator_input(navigator::NavigatorMsg::Mutation(
                    mutation,
                    result,
                    self.dialogs.area.height,
                ));
                if let Some(body) = error {
                    self.settings_editor(settings::Editor::Message {
                        title: "Cannot change the saved session".into(),
                        body,
                    });
                }
                input
            }
            FeatureReply::Settings(Ok(settings::runtime::Reply::Inventory(inventory))) => {
                self.settings_input(*inventory)
            }
            FeatureReply::Settings(Ok(settings::runtime::Reply::ExtensionsReloaded {
                inventory,
                ..
            })) => self.settings_input(*inventory),
            FeatureReply::Settings(Ok(settings::runtime::Reply::Editor(editor))) => {
                self.settings_editor(*editor);
                Input {
                    repaint: true,
                    ..Input::default()
                }
            }
            FeatureReply::Models(sid, entries) => {
                dialogs::update(
                    &mut self.dialogs,
                    DialogsMsg::Open(settings::dialog::session_model(&sid, entries, None)),
                );
                Input {
                    repaint: true,
                    ..Input::default()
                }
            }
            FeatureReply::Created(Err(vis_tui_wire::Error::NoProvider)) => {
                let chord = self
                    .prompt
                    .editor
                    .keymap()
                    .chord("providers")
                    .unwrap_or_default();
                if let startup::Action::Open(msg) = self
                    .startup
                    .missing(app.active_session().map(|s| s.id.clone()), &chord)
                {
                    return self.open_settings(msg);
                }
                Input::default()
            }
            FeatureReply::Created(Ok(session)) => {
                self.startup.bound();
                Input {
                    open: Some(session.id),
                    repaint: true,
                    ..Input::default()
                }
            }
            FeatureReply::Activity {
                sid,
                id,
                after,
                revision,
                page,
            } => {
                let repaint = self
                    .transcript
                    .get_mut(&sid)
                    .is_some_and(|state| match page {
                        Ok(page) => state.apply_activity_page(&page),
                        Err(_) => {
                            state.fail_activity_page(&id, after, revision);
                            false
                        }
                    });
                Input {
                    repaint,
                    ..Input::default()
                }
            }
            FeatureReply::SessionAppList { sid, result }
                if app
                    .active_session()
                    .is_some_and(|session| session.id == sid) =>
            {
                self.session_app_list(app, &sid, result, now)
            }
            FeatureReply::SessionAppRead { sid, id, result } => {
                self.session_app_read(&sid, &id, result)
            }
            FeatureReply::SessionAppWritten {
                sid,
                id,
                receipt,
                outcome,
            } => self.session_app_written(&sid, &id, receipt, outcome),
            FeatureReply::LiveRepair {
                sid,
                id,
                state: Ok(state),
            } => {
                let seq = state["seq"].as_i64().unwrap_or_default();
                self.live_input(
                    &sid,
                    crate::live_views::LiveViewsMsg::Open(super::layers::view_value(
                        &id, &state, seq,
                    )),
                )
            }
            FeatureReply::LogPage {
                sid,
                id,
                request_id,
                page: Ok(page),
            } => self.live_input(
                &sid,
                crate::live_views::LiveViewsMsg::LogSearchLoaded {
                    id,
                    request_id,
                    page,
                },
            ),
            FeatureReply::LogPage {
                sid,
                id,
                request_id,
                page: Err(_),
            } => self.live_input(
                &sid,
                crate::live_views::LiveViewsMsg::LogSearchFailed { id, request_id },
            ),
            FeatureReply::FormAnswered {
                sid,
                id,
                accepted,
                errors,
                notice,
            } => {
                let mut input = if accepted {
                    Input {
                        messages: vec![Message::Session {
                            id: sid,
                            action: crate::state::SessionMsg::View(crate::state::ViewMsg::Close {
                                id,
                                result: serde_json::Value::Null,
                            }),
                        }],
                        repaint: true,
                        ..Input::default()
                    }
                } else if let Some(errors) = errors {
                    self.live_input(
                        &sid,
                        crate::live_views::LiveViewsMsg::FormErrors { id, errors },
                    )
                } else {
                    Input::default()
                };
                if let Some(text) = notice {
                    input.messages.push(Message::TimedNotice {
                        text: text.into(),
                        level: "error",
                        ttl_ms: 8000,
                        now_ms: crate::clock::now_ms(),
                    });
                    input.repaint = true;
                }
                input
            }
            FeatureReply::Artifacts {
                sid,
                request_id,
                result,
            } if request_id == self.artifact_request_id
                && app
                    .active_session()
                    .is_some_and(|session| session.id == sid) =>
            {
                self.show_inspector(app, result);
                Input {
                    repaint: true,
                    ..Input::default()
                }
            }
            FeatureReply::ArtifactOpened { sid, result } => {
                use crate::agent_team::notifications::{Level, Notice};
                let (text, level) = match result {
                    Ok(None) => return Input::default(),
                    Ok(Some((path, shown))) => {
                        let path = path.to_string_lossy();
                        let location =
                            super::paths::abbreviate_home(&path, &super::paths::user_home());
                        if shown {
                            (format!("Saved to {location}"), Level::Info)
                        } else {
                            (
                                format!("Saved to {location}. No file manager could show it."),
                                Level::Warn,
                            )
                        }
                    }
                    Err(message) => (message.into(), Level::Warn),
                };
                let now = crate::clock::now_ms() as i64;
                self.team.notifications.push(
                    Notice {
                        id: format!("artifact-{now}-{sid}"),
                        text,
                        level,
                        ttl_ms: Some(level.ttl()),
                        ..Notice::default()
                    },
                    now,
                );
                Input {
                    repaint: true,
                    ..Input::default()
                }
            }
            FeatureReply::Media(Some(message)) => {
                crate::media::update(&mut self.media, message);
                Input {
                    repaint: true,
                    ..Input::default()
                }
            }
            FeatureReply::TaskLog(log, lines)
                if app.active_session().is_some_and(|s| s.id == log.sid)
                    && self
                        .task_log
                        .as_ref()
                        .is_some_and(|(current, _)| *current == log) =>
            {
                if let Some((_, due)) = &mut self.task_log {
                    *due = Some(std::time::Instant::now() + std::time::Duration::from_secs(1));
                }
                let id = "task-log";
                let message = if self.dialogs.top().is_some_and(|m| m.id == id) {
                    DialogsMsg::RefreshText {
                        id: id.into(),
                        lines,
                    }
                } else {
                    DialogsMsg::Open(dialogs::Modal::new(
                        id,
                        log.title,
                        dialogs::Dialog::Text(dialogs::TextView::log(lines, true, true)),
                    ))
                };
                dialogs::update(&mut self.dialogs, message);
                Input {
                    repaint: true,
                    ..Input::default()
                }
            }
            FeatureReply::Created(Err(error)) => {
                self.settings_editor(settings::Editor::Message {
                    title: "Cannot start session".into(),
                    body: error.to_string(),
                });
                Input {
                    repaint: true,
                    ..Input::default()
                }
            }
            FeatureReply::ActivityExport(Ok(text)) => Input {
                copy: Some(text),
                ..Input::default()
            },
            FeatureReply::ActivityExport(Err(text)) => Input {
                messages: vec![crate::state::Message::TimedNotice {
                    text,
                    level: "error",
                    ttl_ms: 5000,
                    now_ms: crate::clock::now_ms(),
                }],
                repaint: true,
                ..Input::default()
            },
            FeatureReply::Written(Err(message)) | FeatureReply::Settings(Err(message)) => {
                self.settings_editor(settings::Editor::Message {
                    title: "Gateway request failed".into(),
                    body: message,
                });
                Input {
                    repaint: true,
                    ..Input::default()
                }
            }
            _ => Input::default(),
        }
    }

    pub fn resize_surfaces(&mut self, area: Rect) {
        let metrics = self.dialogs.metrics;
        modal::resize_browser(&mut self.browser, area, metrics);
        let state = &mut self.settings;
        let modal = settings::dialog::settings(state);
        let layout = dialogs::measure_dialog(area, modal.host, metrics);
        settings::update(
            state,
            SettingsMsg::Resize {
                width: layout.content.width,
                height: layout.content.height,
                indent: 2,
            },
        );
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crossterm::event::{Event, KeyCode, KeyEvent, KeyModifiers};
    use vis_tui_wire::{model::Session, navigator::Mutation};

    #[test]
    fn current_session_delete_targets_only_the_confirmed_session() {
        let session = SessionState::new(Session {
            id: "saved".into(),
            title: Some("Saved session".into()),
            channel: None,
            agent_name: String::new(),
            turn_count: 0,
            status: "idle".into(),
            live: false,
            modified_at: None,
            created_at: None,
            favorite_rank: None,
            runtime_id: None,
        });
        let mut runtime = Runtime::default();
        let event = |code| Event::Key(KeyEvent::new(code, KeyModifiers::NONE));
        let open = runtime.session_action(&session, "delete-session");
        assert!(open.requests.is_empty());
        assert_eq!(runtime.dialogs.top().unwrap().title, "Delete session");
        assert!(
            runtime
                .overlay_input(event(KeyCode::Esc))
                .requests
                .is_empty()
        );
        assert!(!runtime.dialogs.is_active());

        runtime.session_action(&session, "delete-session");
        assert!(
            matches!(runtime.overlay_input(event(KeyCode::Enter)).requests.as_slice(),
            [Feature::Mutate(Mutation::DeleteSession { id })] if id == "saved")
        );
    }
}
