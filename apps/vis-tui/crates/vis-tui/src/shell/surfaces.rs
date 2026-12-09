//! Bind the navigator and settings reducers to the foreground dialog stack.

use crossterm::event::{KeyEvent, KeyModifiers};
use ratatui::layout::Rect;

use crate::{
    dialogs::{self, DialogResult, DialogsMsg, Key},
    media::gallery,
    navigator::{
        self,
        browser::{self, BrowserMsg},
        modal::{self, Outcome, SidebarCommand},
    },
    network::{Feature, FeatureReply},
    settings::{self, SettingsMsg, startup},
    state::{App, Message, SessionMsg, SessionState},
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

    pub fn sidebar_deadline(&self, app: &App, now: u64) -> Option<u64> {
        self.navigator
            .safety_poll_deadline(now, app.dirty_session_ids())
    }

    pub fn task_log_deadline(&self) -> Option<std::time::Instant> {
        self.dialogs.top().filter(|modal| modal.id == "task-log")?;
        self.task_log.as_ref()?.1
    }

    pub fn fleet_sidebar_tick(&mut self, app: &App, now: u64) -> Input {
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

    pub fn sidebar_menu_command(
        &mut self,
        host: &mut super::ShellState,
        command: SidebarCommand,
    ) -> Input {
        use navigator::NavigatorMsg;
        match command {
            SidebarCommand::Key(code) => {
                let change = self.navigator_input(NavigatorMsg::Key(
                    KeyEvent::new(code, KeyModifiers::NONE),
                    self.dialogs.area.height,
                ));
                if !self.navigator.focused || change.open.is_some() {
                    host.focus = super::Focus::Chat;
                }
                change
            }
            SidebarCommand::Hide => {
                host.focus = super::Focus::Chat;
                self.navigator_input(NavigatorMsg::Close)
            }
            SidebarCommand::FocusNext => Input {
                repaint: super::cycle_focus(host),
                ..Input::default()
            },
        }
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
                settings::Effect::OpenEditor(editor)
                    if !matches!(*editor, settings::Editor::Provider { .. }) =>
                {
                    self.settings_editor(*editor)
                }
                effect => input
                    .requests
                    .push(Feature::Settings(effect, self.settings.session.clone())),
            }
        }
        self.dialogs
            .set_title(settings::dialog::SETTINGS_ID, self.settings.title());
        input
    }

    pub(super) fn sync_navigator(&mut self, app: &App, now: u64) {
        self.navigator.now_ms = now as i64;
        let session = app.active_session();
        self.navigator.active_session = session.map(|s| s.id.clone());
        self.navigator.active_project = app.active_project_id().map(str::to_owned);
        if let Some((project, session)) = self.navigator.active_project.as_ref().zip(session) {
            self.sidebar_project_tabs
                .insert(project.clone(), session.id.clone());
        }
        self.navigator.tabs = app
            .tabs()
            .map(|s| navigator::LocalTab {
                project_id: s.project_id.clone().unwrap_or_default(),
                session_id: s.id.clone(),
                label: s.summary.title.clone().unwrap_or_default(),
                waiting: !s.views.input.is_empty(),
                running: s.active_turn.is_some(),
                unread: s.unread,
                draft: s.draft.text.clone(),
                attachments: s.draft.attachments.len(),
                queued: s.queue.rows.len(),
                sending: s.is_sending(),
            })
            .collect();
    }

    fn scoped_create(
        &self,
        root: Option<String>,
        project: Option<String>,
        group: Option<String>,
        local_tab: Option<String>,
    ) -> Feature {
        Feature::CreateScopedSession(
            navigator::session::Create {
                launch: self.launch.clone(),
                root: root.filter(|s| !s.is_empty()),
                project: project.filter(|s| !s.is_empty()),
                group: group.filter(|s| !s.is_empty()),
            },
            local_tab,
        )
    }

    pub fn new_session_here(&mut self, app: &App, seed: Option<String>, now_ms: u64) -> Input {
        let key = app.next_local_key();
        let session = app.active_session();
        let project = app.active_project_id().map(str::to_owned);
        let root = project
            .as_deref()
            .and_then(|project| {
                self.navigator.projects.iter().find_map(|p| {
                    (p["id"].as_str() == Some(project))
                        .then(|| p["root"].as_str().map(str::to_owned))
                        .flatten()
                })
            })
            .or_else(|| session.and_then(|s| s.root.clone()))
            .or_else(|| app.local_tab()?.root.clone());
        let mut messages = vec![Message::StartLocal {
            key: key.clone(),
            project_id: project.clone(),
            root: root.clone(),
        }];
        if let Some(seed) = seed {
            messages.push(Message::Session {
                id: key.clone(),
                action: self.prompt.bare_command(seed, now_ms),
            });
        }
        Input {
            requests: vec![self.scoped_create(
                root,
                project,
                session.and_then(|s| s.group_id.clone()),
                Some(key),
            )],
            messages,
            repaint: true,
            ..Input::default()
        }
    }

    fn navigator_warning(&mut self, text: &str) {
        self.navigator_notice(text, crate::agent_team::notifications::Level::Warn);
    }

    fn navigator_notice(&mut self, text: &str, level: crate::agent_team::notifications::Level) {
        self.navigator_notice_with_ttl(text, level, level.ttl());
    }

    fn navigator_notice_with_ttl(
        &mut self,
        text: &str,
        level: crate::agent_team::notifications::Level,
        ttl_ms: i64,
    ) {
        use crate::agent_team::notifications::Notice;
        let now = self.navigator.now_ms;
        self.team.notifications.push(
            Notice {
                id: format!("navigator:{text}"),
                text: text.into(),
                level,
                ttl_ms: Some(ttl_ms),
                ..Notice::default()
            },
            now,
        );
    }

    pub(super) fn metrics_open(&mut self, sid: String, model: Option<&serde_json::Value>) {
        use navigator::metrics::MetricsState;
        let field = |key| model.and_then(|m| m[key].as_str()).map(str::to_owned);
        let state = MetricsState {
            model: field("model"),
            provider: field("provider"),
            ..MetricsState::default()
        };
        let key = self
            .prompt
            .editor
            .keymap()
            .chord("session-metrics")
            .unwrap_or_default();
        let modal = modal::metrics_modal(&state, self.dialogs.area, &key);
        self.metrics = Some((sid, state));
        dialogs::update(&mut self.dialogs, DialogsMsg::Open(modal));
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
                    if let navigator::Reply::Metrics { session } = &reply {
                        self.metrics_open(session.clone(), None);
                        let area = self.dialogs.area;
                        let columns = self.sidebar_columns(area);
                        let region = dialogs::Region {
                            anchor_row: navigator::anchor_row(&self.navigator, area.height),
                        };
                        if let Some(top) = self.dialogs.top_mut() {
                            top.host.region = Some(region);
                            top.columns = columns;
                        }
                    }
                    input.requests.push(Feature::Navigation(query, reply));
                }
                Mutate(mutation) => input.requests.push(Feature::Mutate(mutation)),
                ReorderSession { id, delta } => input
                    .requests
                    .push(Feature::ReorderProjectSession { id, delta }),
                MoveSessions {
                    project,
                    sessions,
                    group,
                } => input
                    .requests
                    .extend(sidebar_move(project, sessions, group)),
                OpenSession(id) => {
                    self.navigator.opening = None;
                    input.open = Some(id);
                }
                UseProject { id, root } => {
                    let mut candidate = self
                        .navigator
                        .tabs
                        .iter()
                        .filter(|tab| tab.project_id == id);
                    let remembered = self.sidebar_project_tabs.get(&id);
                    if let Some(tab) = candidate
                        .clone()
                        .find(|tab| Some(&tab.session_id) == remembered)
                        .or_else(|| candidate.next())
                    {
                        self.navigator.opening = None;
                        input
                            .messages
                            .push(crate::state::Message::Activate(tab.session_id.clone()));
                    } else if self.navigator.opening.as_deref() != Some(&id) {
                        self.navigator.opening = Some(id.clone());
                        input
                            .requests
                            .push(Feature::PickSidebarProject { project: id, root });
                    }
                }
                SessionDeleted(id) => input
                    .messages
                    .push(crate::state::Message::DeleteSession(id)),
                Settings(target) => {
                    use navigator::menu::Target::*;
                    let label = navigator::menu::target_label(&self.navigator, &target);
                    let (scope, id) = match target {
                        Project(id) if id.is_empty() => ("global", id),
                        Project(id) => ("project", id),
                        Group { id, .. } => ("group", id),
                        Session { id, .. } => ("session", id),
                    };
                    let session = (scope == "session").then(|| id.clone());
                    input.merge(self.open_settings(SettingsMsg::Open {
                        target: settings::Target {
                            scope: scope.into(),
                            id,
                            label,
                        },
                        session,
                        focus: None,
                    }));
                    if let Some(top) = self.dialogs.top_mut() {
                        top.keep_sidebar = true;
                    }
                }
                Copy(text) => input.copy = Some(text),
                Warn(text) => self.navigator_warning(text),
                Metrics { session, data } => {
                    if let Some((id, state)) = &mut self.metrics
                        && *id == session
                    {
                        state.phase = data.map_or(navigator::metrics::Phase::Error, |value| {
                            navigator::metrics::Phase::Ready(value["usage"].clone())
                        });
                    }
                }
                Dialog(intent) => self.open_sidebar_modal(modal::sidebar_action(intent)),
                BrowserDialog(intent) => self.open_navigator_modal(modal::sidebar_action(intent)),
                UnanchoredDialog(intent) => self.open_navigator_modal_in(
                    modal::sidebar_action(intent),
                    Some(dialogs::Region { anchor_row: None }),
                ),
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
                NewSession {
                    project,
                    root,
                    group,
                } => {
                    self.navigator.focused = false;
                    self.navigator.opening = None;
                    input
                        .requests
                        .push(self.scoped_create(Some(root), Some(project), group, None));
                }
                Help { open: true } => self.open_sidebar_modal(modal::help()),
                SidebarMenu { anchor } => self.open_navigator_modal_in(
                    modal::sidebar_menu(),
                    Some(dialogs::Region {
                        anchor_row: Some(anchor),
                    }),
                ),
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
            "session-group" => {
                if let Some(project) = session.project_id.as_ref().filter(|id| !id.is_empty()) {
                    input.requests.push(Feature::Navigation(
                        vis_tui_wire::navigator::Query::Groups {
                            project: project.clone(),
                            archived: false,
                            limit: None,
                            offset: 0,
                        },
                        navigator::Reply::MoveGroups {
                            project: project.clone(),
                            session: session.id.clone(),
                        },
                    ));
                } else {
                    self.info_notice(
                        "Add this session to a project first - groups live inside one",
                        4000,
                    );
                }
            }
            "delete-session" => self.open_palette_modal(modal::action(Dialog::Delete {
                targets: vec![target],
                label: "this session".into(),
            })),
            "rename-session" => self.open_navigator_modal(modal::action(Dialog::Rename {
                target,
                current: session.summary.title.clone().unwrap_or_default(),
            })),
            "archive-session" => {
                input
                    .requests
                    .push(super::palette_action::mutate(Mutation::EditSession {
                        id: session.id.clone(),
                        edit: serde_json::json!({"archived": !session.archived}),
                    }))
            }
            _ => {}
        }
        input
    }

    pub(super) fn open_navigator_modal(&mut self, request: modal::Request) {
        self.open_navigator_modal_in(request, None);
    }

    fn open_sidebar_modal(&mut self, request: modal::Request) {
        let area = self.dialogs.area;
        let region = dialogs::Region {
            anchor_row: navigator::anchor_row(&self.navigator, area.height),
        };
        self.open_navigator_modal_in(request, Some(region));
    }

    fn sidebar_columns(&self, area: ratatui::layout::Rect) -> Option<(u16, u16)> {
        navigator::geometry(area, &self.navigator).map(|g| (g.rail.x, g.rail.width))
    }

    fn open_navigator_modal_in(
        &mut self,
        mut request: modal::Request,
        region: Option<dialogs::Region>,
    ) {
        request.modal.host.region = region;
        if region.is_some() {
            request.modal.columns = self.sidebar_columns(self.dialogs.area);
        }
        self.navigator_intents
            .insert(request.modal.id.clone(), (request.intent, region));
        dialogs::update(&mut self.dialogs, DialogsMsg::Open(request.modal));
    }

    pub fn custom_input(&mut self, id: &str, key: Key) -> Input {
        let Some(top) = self.dialogs.top() else {
            return Input::default();
        };
        let area = top.area(self.dialogs.area);
        let layout = dialogs::measure_dialog(area, top.host, self.dialogs.metrics);
        match id {
            modal::METRICS_ID => {
                if let Some((_, state)) = &mut self.metrics {
                    let columns = navigator::metrics::text_width(area.width);
                    modal::metrics_key(state, layout, columns, key);
                    if state.closed {
                        self.metrics = None;
                        dialogs::update(&mut self.dialogs, DialogsMsg::Close(DialogResult::Closed));
                    }
                }
                Input::default()
            }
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
        if id == super::app_field::ID {
            return self.finish_app_text(result);
        }
        if id == super::session_apps::PICKER {
            return self.finish_session_app_picker(result);
        }
        if id == super::live_keys::CONTROLS {
            return self.finish_live_controls(result);
        }
        if id == super::fold_labels::SEARCH_ACTIVITY {
            return self.finish_activity_search(result);
        }
        if id == super::attachment_keys::ID {
            return self.finish_file_picker(result);
        }
        if super::automations::owns(id) {
            return self.finish_automation(id, result);
        }
        if let Some(sid) = id.strip_prefix(super::team_keys::PREFIX) {
            return self.finish_team_key(sid, result);
        }
        if id.starts_with(super::model_keys::REASONING_PREFIX) {
            return self.finish_model_key(id, result);
        }
        if id == modal::METRICS_ID {
            self.metrics = None;
            return Input::default();
        }
        if id == modal::SIDEBAR_HELP_ID {
            self.navigator.help_open = false;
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
        let palette = self.palette.take_modal(id);
        if let Some((intent, region)) = self.navigator_intents.remove(id) {
            for outcome in modal::finish(intent, result) {
                match outcome {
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
                    Outcome::Mutate(mutation) => input.requests.push(if palette {
                        super::palette_action::mutate(mutation)
                    } else {
                        Feature::Mutate(mutation)
                    }),
                    Outcome::Show(next) if palette => self.open_palette_modal(*next),
                    Outcome::Show(next) => self.open_navigator_modal_in(*next, region),
                    Outcome::MoveSidebarSessions {
                        project,
                        sessions,
                        group,
                    } => {
                        input
                            .requests
                            .extend(sidebar_move(project, sessions, group));
                    }
                    Outcome::CreateGroupAndMove {
                        project,
                        root,
                        name,
                        color,
                        sessions,
                    } => {
                        let mutation = vis_tui_wire::navigator::Mutation::CreateGroup {
                            project: project.clone(),
                            root,
                            name,
                            color,
                        };
                        input.requests.push(if region.is_some() {
                            Feature::MoveSidebarSessions(navigator::session::MoveSessions {
                                project,
                                sessions,
                                destination: navigator::session::GroupDestination::New(mutation),
                            })
                        } else {
                            Feature::CreateGroupAndMove { mutation, sessions }
                        });
                    }
                    Outcome::SidebarCommand(command) => input.sidebar_command = Some(command),
                    Outcome::Import { path, place } => input.requests.push(Feature::Palette(
                        super::palette_action::Request::Import { path, place },
                    )),
                    Outcome::Export {
                        session,
                        format,
                        file_name,
                    } => input.requests.push(Feature::Palette(
                        super::palette_action::Request::Export {
                            session,
                            format,
                            file_name,
                        },
                    )),
                    Outcome::SearchProject(project) => {
                        input.merge(self.browser_input(BrowserMsg::Project(project)))
                    }
                    Outcome::SearchGroups(groups) => {
                        input.merge(self.browser_input(BrowserMsg::Groups(groups)))
                    }
                }
            }
        }
        input
    }

    pub fn feature_reply(&mut self, app: &App, reply: FeatureReply, now: u64) -> Input {
        use navigator::Reply;
        match reply {
            FeatureReply::LocalNotice(message) => Input {
                messages: vec![message],
                repaint: true,
                ..Input::default()
            },
            FeatureReply::FleetAppAction { id, kind, outcome } => {
                self.global_action_reply(id, kind, outcome)
            }
            FeatureReply::Palette(reply) => self.palette_reply(app, reply, now),
            FeatureReply::Automations(reply) => self.automation_reply(reply),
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
                        ttl_ms: Some(level.ttl()),
                        ..Notice::default()
                    },
                    now as i64,
                );
                Input {
                    repaint: true,
                    ..Input::default()
                }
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
            FeatureReply::Navigation(
                Reply::SidebarMoveGroups {
                    project,
                    sessions,
                    index,
                },
                result,
            ) => {
                if self.navigator.open
                    && self.navigator.focused
                    && self.navigator.index == index
                    && !self.dialogs.is_active()
                {
                    match result {
                        Ok(wire) => {
                            self.open_sidebar_modal(modal::sidebar_move(project, sessions, &wire))
                        }
                        Err(_) => self.navigator_warning("Could not load project groups"),
                    }
                }
                Input {
                    repaint: true,
                    ..Input::default()
                }
            }
            FeatureReply::Navigation(Reply::SidebarExport { session, index }, result) => {
                if self.navigator.open
                    && self.navigator.focused
                    && self.navigator.index == index
                    && !self.dialogs.is_active()
                {
                    let soul = result.unwrap_or_default();
                    if soul["turn_count"].as_u64() == Some(0) {
                        self.navigator_notice_with_ttl(
                            "No turns to export yet",
                            crate::agent_team::notifications::Level::Warn,
                            1500,
                        );
                    } else {
                        let title = soul["title"].as_str().unwrap_or_default().into();
                        self.open_sidebar_modal(modal::sidebar_action(
                            navigator::menu::Dialog::Export { session, title },
                        ));
                    }
                }
                Input {
                    repaint: true,
                    ..Input::default()
                }
            }
            FeatureReply::Navigation(Reply::MoveGroups { project, session }, result) => {
                if !self.dialogs.is_active()
                    && app.active_session().is_some_and(|s| s.id == session)
                {
                    self.open_palette_modal(modal::move_session(
                        project,
                        session,
                        &result.unwrap_or_default(),
                    ));
                }
                Input {
                    repaint: true,
                    ..Input::default()
                }
            }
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
            FeatureReply::MovedSidebarSessions { project, result } => {
                use crate::agent_team::notifications::Level;
                match result {
                    Ok(report) => {
                        let moved = report.moved.len();
                        let (text, level) = if report.failed > 0 {
                            (
                                format!(
                                    "Could not move {} of {} sessions",
                                    report.failed,
                                    moved + report.failed,
                                ),
                                Level::Warn,
                            )
                        } else {
                            let verb = if report.grouped { "Moved" } else { "Ungrouped" };
                            (format!("{verb} {moved} sessions"), Level::Success)
                        };
                        self.navigator_notice_with_ttl(&text, level, 1500);
                        self.navigator_input(navigator::NavigatorMsg::SessionsMoved {
                            project,
                            sessions: report.moved,
                            height: self.dialogs.area.height,
                        })
                    }
                    Err(_) => {
                        self.navigator_warning(
                            "Could not create that group - the name may already be taken",
                        );
                        Input {
                            repaint: true,
                            ..Input::default()
                        }
                    }
                }
            }
            FeatureReply::Mutated(mutation, result) => {
                use crate::agent_team::notifications::Level;
                use vis_tui_wire::navigator::Mutation;
                let error = result.as_ref().err().cloned();
                if error.is_none() {
                    let notice = match &mutation {
                        Mutation::CreateGroup { .. } => Some("Created group"),
                        Mutation::DeleteGroup {
                            delete_sessions: true,
                            ..
                        } => Some("Deleted group and its sessions"),
                        Mutation::DeleteGroup { .. } => Some("Deleted group"),
                        Mutation::DeleteSession { .. } => Some("Deleted session"),
                        _ => None,
                    };
                    if let Some(notice) = notice {
                        self.navigator_notice(notice, Level::Success);
                    }
                }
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
            FeatureReply::Settings(Ok(settings::runtime::Reply::Routed(inventory))) => {
                let mut input = self.settings_input(*inventory);
                input.messages.push(crate::state::Message::RoutesChanged);
                input
            }
            FeatureReply::Settings(Ok(settings::runtime::Reply::ExtensionsReloaded {
                inventory,
                ..
            })) => self.settings_input(*inventory),
            FeatureReply::Settings(Ok(settings::runtime::Reply::Editor(editor))) => {
                self.close_settings_login();
                self.settings_reply_editor(*editor)
            }
            FeatureReply::Settings(Ok(settings::runtime::Reply::Done { inventory, editor })) => {
                self.close_settings_login();
                let mut input = self.settings_input(*inventory);
                let shown = self.settings_reply_editor(*editor);
                input.requests.extend(shown.requests);
                input
            }
            FeatureReply::SessionFile(sid, path, mut file) => {
                if app.active_session().is_none_or(|s| s.id != sid) {
                    return Input::default();
                }
                if file["kind"] == "image" {
                    file["label"] = path.into();
                    return self.open_picture(file);
                }
                let first = file["first_line"].as_u64().unwrap_or(1);
                let focus = file["line"].as_u64().unwrap_or(first);
                let lines = if let Some(rows) = file["lines"].as_array() {
                    rows.iter()
                        .enumerate()
                        .map(|(i, row)| {
                            let n = first + i as u64;
                            let mark = if n == focus { ">" } else { " " };
                            format!("{mark} {n:4}  {}", row.as_str().unwrap_or_default())
                        })
                        .collect()
                } else {
                    vec![format!(
                        "{} · {} bytes",
                        file["media_type"].as_str().unwrap_or("Binary file"),
                        file["size_bytes"].as_u64().unwrap_or(0)
                    )]
                };
                let mut view = dialogs::TextView::new(lines, false, false);
                view.viewer = true;
                view.scroll = focus.saturating_sub(first) as usize;
                dialogs::update(
                    &mut self.dialogs,
                    DialogsMsg::Open(dialogs::Modal::new(
                        "session-file",
                        path,
                        dialogs::Dialog::Text(view),
                    )),
                );
                Input {
                    repaint: true,
                    ..Input::default()
                }
            }
            FeatureReply::RecordedView(sid, pane) => {
                if let Some(mut pane) = pane {
                    let state = self.live.entry(sid).or_default();
                    pane.viewer = true;
                    pane.reopened = false;
                    state.panes.retain(|old| old.id() != pane.id());
                    state.panes.push(*pane);
                } else {
                    return self.command_notice(
                        "Live view record unavailable. Click to retry.".into(),
                        crate::agent_team::notifications::Level::Warn,
                    );
                }
                Input {
                    repaint: true,
                    ..Input::default()
                }
            }
            FeatureReply::SavedPicture { sid, id, picture } => Input {
                repaint: self
                    .transcript
                    .get_mut(&sid)
                    .is_some_and(|state| state.save_picture(id, picture)),
                ..Input::default()
            },
            FeatureReply::FilePicker { sid, result } => self.show_file_picker(app, &sid, result),
            FeatureReply::FilesAttached { sid, result } => {
                self.files_attached(app, &sid, result, now)
            }
            FeatureReply::ModelKey { sid, result } => self.model_key_reply(app, sid, result),
            FeatureReply::ModelSelected(sid, result) => self.model_selected(sid, result),
            FeatureReply::TeamEnabled { sid, enabled } => self.team_key_reply(app, &sid, enabled),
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
            FeatureReply::Created(Err(vis_tui_wire::Error::NoProvider), local_tab) => {
                let mut input = Input::default();
                if let Some(key) = local_tab {
                    input.messages.push(Message::FailLocal(key));
                }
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
                    input.merge(self.open_settings(msg));
                }
                input
            }
            FeatureReply::SidebarProject {
                project,
                root,
                result,
            } if self.navigator.opening.as_deref() == Some(&project) => {
                self.navigator.opening = None;
                match result {
                    Ok(Some(id)) => Input {
                        open: Some(id),
                        repaint: true,
                        ..Input::default()
                    },
                    Ok(None) => Input {
                        requests: vec![self.scoped_create(Some(root), Some(project), None, None)],
                        repaint: true,
                        ..Input::default()
                    },
                    Err(error) => {
                        self.navigator.error = Some(format!("Choose failed · {error}"));
                        Input {
                            repaint: true,
                            ..Input::default()
                        }
                    }
                }
            }
            FeatureReply::Created(Ok(mut value), Some(key)) => {
                // The create reply contains a resume cursor for this new, empty session.
                value["turn_count"] = serde_json::json!(0);
                value["live"] = serde_json::json!(false);
                value["status"] = serde_json::json!("idle");
                value["root"] = value["resume"]["root"].clone();
                if !value["agent_name"].is_string() {
                    value["agent_name"] = serde_json::json!("");
                }
                let session: vis_tui_wire::model::Session =
                    match serde_json::from_value(value.clone()) {
                        Ok(session) => session,
                        Err(_) => {
                            return self.feature_reply(
                                app,
                                FeatureReply::Created(Err(vis_tui_wire::Error::Decode), Some(key)),
                                now,
                            );
                        }
                    };
                self.startup.bound();
                Input {
                    messages: vec![Message::BindLocal {
                        key,
                        session,
                        data: value,
                        now_ms: now,
                    }],
                    repaint: true,
                    ..Input::default()
                }
            }
            FeatureReply::Created(Ok(value), None) => {
                self.startup.bound();
                Input {
                    open: value["id"].as_str().map(str::to_owned),
                    repaint: true,
                    ..Input::default()
                }
            }
            FeatureReply::Activity {
                sid,
                id,
                after,
                revision,
                query,
                page,
            } => {
                let mut input = Input::default();
                if let Some(state) = self.transcript.get_mut(&sid) {
                    match page {
                        Ok(page) => {
                            if let Some(next) = state.continue_activity_walk(&id, &page) {
                                self.transcript_effect(&mut input, &sid, next);
                            } else {
                                input.repaint = state.apply_activity_page(&page, query.as_deref())
                                    || state.fail_activity_page(
                                        &id,
                                        after,
                                        revision,
                                        query.as_deref(),
                                    );
                            }
                        }
                        Err(_) => {
                            input.repaint =
                                state.fail_activity_page(&id, after, revision, query.as_deref())
                        }
                    }
                }
                input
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
            FeatureReply::StagedPreview(dir) => {
                self.staged_previews.extend(dir);
                Input::default()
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
                if self.dialogs.is_active() {
                    return Input::default();
                }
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
            FeatureReply::Created(Err(error), local_tab) => {
                self.settings_editor(settings::Editor::Message {
                    title: "Cannot start session".into(),
                    body: error.to_string(),
                });
                Input {
                    messages: local_tab.into_iter().map(Message::FailLocal).collect(),
                    repaint: true,
                    ..Input::default()
                }
            }
            FeatureReply::TaskStopped { sid, id, reply } => {
                if reply.as_ref().is_ok_and(|value| value["requested"] == true) {
                    return Input::default();
                }
                if let Err(message) = reply {
                    self.settings_editor(settings::Editor::Message {
                        title: "Gateway request failed".into(),
                        body: message,
                    });
                }
                Input {
                    messages: vec![Message::Session {
                        id: sid,
                        action: SessionMsg::TaskStopPending { id, pending: false },
                    }],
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
                self.close_settings_login();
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
        if let Some(top) = self.dialogs.top_mut().filter(|top| top.id == gallery::ID) {
            top.host.content_width = Some(usize::from(area.width.saturating_sub(10).max(20)));
            top.host.content_height = Some(usize::from(area.height.saturating_sub(8).max(6)));
        }
        let columns = self.sidebar_columns(area);
        if let Some(top) = self.dialogs.top_mut() {
            if top.host.region.is_some() {
                top.columns = columns;
            }
            if top.id == modal::METRICS_ID
                && let Some((_, state)) = &self.metrics
            {
                let size = top.area(area);
                top.host.content_width = Some(navigator::metrics::content_width(size.width).into());
                top.host.content_height =
                    Some(navigator::metrics::content_height(state, size.width, size.height).into());
            }
        }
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

fn sidebar_move(project: String, sessions: Vec<String>, group: Option<String>) -> Option<Feature> {
    (!sessions.is_empty()).then_some(Feature::MoveSidebarSessions(
        navigator::session::MoveSessions {
            project,
            sessions,
            destination: navigator::session::GroupDestination::Existing(group),
        },
    ))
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
                .overlay_input(event(KeyCode::Esc), 0)
                .requests
                .is_empty()
        );
        assert!(!runtime.dialogs.is_active());

        runtime.session_action(&session, "delete-session");
        assert!(
            matches!(runtime.overlay_input(event(KeyCode::Enter), 0).requests.as_slice(),
            [Feature::Palette(super::super::palette_action::Request::Mutate(Mutation::DeleteSession { id }))] if id == "saved")
        );
    }
}
