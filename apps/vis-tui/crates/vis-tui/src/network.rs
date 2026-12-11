//! Network effects for the first screen. This module never draws to the TTY.

use crate::state::{
    Effect, Message, QueueCommand, SessionRequest, TurnRead, TurnStatus, ingress, request_body,
};
use crate::{
    cli::{Launch, version},
    clock::{now_ms, wall_ms},
    live_views, media, navigator, settings,
    voice::{VoiceEffect, VoiceRuntime},
};
use futures::{
    StreamExt,
    future::{AbortHandle, AbortRegistration, Abortable},
    stream::{FuturesOrdered, FuturesUnordered},
};
use serde_json::{Value, json};
use std::{
    collections::{BTreeMap, VecDeque},
    sync::{Arc, OnceLock},
    time::Duration,
};
use tokio::{
    sync::{mpsc, oneshot, watch},
    time::timeout,
};
use vis_tui_wire::{
    Client, Error, Target,
    events::{self, Signal},
};

pub enum Request {
    Refresh,
    Open(String),
    Effect(Effect),
    Voice(VoiceEffect),
    Feature(Feature, mpsc::Sender<FeatureReply>),
}

pub enum Feature {
    Navigation(vis_tui_wire::navigator::Query, navigator::Reply),
    BrowserCatalog,
    ReorderProjectSession {
        id: String,
        delta: isize,
    },
    Palette(crate::shell::palette_action::Request),
    Automations(crate::shell::automations::Request),
    Mutate(vis_tui_wire::navigator::Mutation),
    SetBrowserFavorite {
        id: String,
        favorite: bool,
    },
    MoveNavigatorSession {
        mutation: vis_tui_wire::navigator::Mutation,
        notice: &'static str,
        reopen: bool,
    },
    CreateNavigatorDestination {
        create: vis_tui_wire::navigator::Mutation,
        sessions: Vec<String>,
    },
    Settings(settings::Effect, Option<String>),
    /// Wait for a browser or device sign-in that Settings started.
    SettingsLogin {
        target: settings::Target,
        session: Option<String>,
        owner: settings::Owner,
        flow: serde_json::Value,
        cancel: tokio::sync::watch::Receiver<bool>,
    },
    Models(String),
    PickFiles {
        sid: String,
        root: std::path::PathBuf,
    },
    AttachFiles(crate::shell::attachment_keys::Selection),
    LoadSavedPicture(media::saved_picture::Request),
    OpenSessionImage(std::path::PathBuf),
    OpenSavedImage {
        source: vis_tui_wire::Attachment,
        filename: String,
    },
    TeamEnabled(String),
    ModelKey {
        sid: String,
        key: crate::shell::model_keys::ModelKey,
    },
    RunKeybinding {
        sid: String,
        extension: String,
        key: String,
        group: Option<String>,
        label: String,
    },
    CreateSession,
    CreateScopedSession(navigator::session::Create, Option<String>),
    PickSidebarProject {
        project: String,
        root: String,
    },
    MoveSidebarSessions(navigator::session::MoveSessions),
    CreateGroupAndMove {
        mutation: vis_tui_wire::navigator::Mutation,
        sessions: Vec<String>,
    },
    SelectModel(String, Option<settings::provider::ModelPick>),
    Activity {
        sid: String,
        id: String,
        after: u64,
        revision: Option<u64>,
        query: Option<String>,
    },
    ExportActivities {
        sid: String,
        parts: Vec<crate::transcript::ActivityCopyPart>,
    },
    ExportActivity {
        sid: String,
        id: String,
        revision: Option<u64>,
    },
    TaskLog(TaskLog),
    CancelTask {
        sid: String,
        id: String,
    },
    Live {
        sid: String,
        effect: live_views::Effect,
    },
    ViewAction {
        sid: String,
        id: String,
        body: Value,
    },
    InspectArtifacts {
        sid: String,
        request_id: u64,
    },
    OpenArtifact {
        sid: String,
        row: media::artifact_inspector::Row,
    },
    OpenMcpApp {
        sid: String,
        iteration: String,
        index: u64,
    },
    SessionFile {
        sid: String,
        path: String,
        line: Option<u64>,
    },
    OpenTarget(String),
    OpenStagedAttachment(Value),
    OpenStagedFile(crate::composer::attachments::Attachment),
    OpenMedia {
        node: Value,
        before: bool,
    },
    Media(media::Effect),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct TaskLog {
    pub sid: String,
    pub id: String,
    pub title: String,
}

pub enum FeatureReply {
    Navigation(navigator::Reply, Result<Value, String>),
    BrowserCatalog(Result<Value, String>),
    Palette(crate::shell::palette_action::Reply),
    Automations(crate::shell::automations::Reply),
    Settings(Result<settings::runtime::Reply, String>),
    Models(String, Vec<settings::provider::ModelEntry>),
    RecordedView(String, Option<Box<live_views::Pane>>),
    SavedPicture {
        sid: String,
        id: String,
        picture: Option<media::saved_picture::Picture>,
    },
    FilePicker {
        sid: String,
        result: Option<crate::shell::attachment_keys::FilePicker>,
    },
    FilesAttached {
        sid: String,
        result: crate::composer::attachments::Admission,
    },
    TeamEnabled {
        sid: String,
        enabled: bool,
    },
    ModelKey {
        sid: String,
        result: Result<crate::shell::model_keys::ResultRow, String>,
    },
    ModelSelected(String, Result<Value, String>),
    Keybinding {
        sid: String,
        label: String,
        result: Result<Value, String>,
    },
    Created(Result<Value, Error>, Option<String>),
    SidebarProject {
        project: String,
        root: String,
        result: Result<Option<String>, String>,
    },
    MovedSidebarSessions {
        project: String,
        result: Result<navigator::session::MoveReport, String>,
    },
    Mutated(vis_tui_wire::navigator::Mutation, Result<Value, String>),
    BrowserFavorite {
        mutation: vis_tui_wire::navigator::Mutation,
        favorite: bool,
        result: Result<Value, String>,
    },
    NavigatorMoved {
        mutation: vis_tui_wire::navigator::Mutation,
        result: Result<Value, String>,
        notice: &'static str,
        reopen: bool,
    },
    Written(Result<Value, String>),
    StagedPreview(Option<tempfile::TempDir>),
    Activity {
        sid: String,
        id: String,
        after: u64,
        revision: Option<u64>,
        query: Option<String>,
        page: Result<Value, String>,
    },
    TaskStopped {
        sid: String,
        id: String,
        reply: Result<Value, String>,
    },
    SessionFile(String, String, Value),
    TaskLog(TaskLog, Vec<String>),
    FormAnswered {
        sid: String,
        id: String,
        accepted: bool,
        errors: Option<live_views::form::Values>,
        notice: Option<&'static str>,
    },
    ActivityExport(Result<String, String>),
    LiveRepair {
        sid: String,
        id: String,
        state: Result<Value, String>,
    },
    LogPage {
        sid: String,
        id: String,
        request_id: u64,
        page: Result<Value, String>,
    },
    Artifacts {
        sid: String,
        request_id: u64,
        result: Result<Vec<Value>, String>,
    },
    ArtifactOpened {
        sid: String,
        result: Result<Option<(std::path::PathBuf, bool)>, &'static str>,
    },
    LocalNotice(Message),
    Media(Option<media::MediaMsg>),
}

async fn read_recorded_view(
    client: &Client,
    sid: &str,
    row: &media::artifact_inspector::Row,
) -> Option<live_views::Pane> {
    // Recorded views can include logs. Bound the fetch before parsing the NDJSON.
    const MAX_RECORD_BYTES: u64 = 64 * 1024 * 1024;
    let bytes = client
        .attachment_bytes(&row.attachment(sid)?, MAX_RECORD_BYTES)
        .await
        .ok()?;
    let sid = sid.to_owned();
    tokio::task::spawn_blocking(move || {
        live_views::Pane::recorded(std::str::from_utf8(&bytes).ok()?, &sid).ok()
    })
    .await
    .ok()
    .flatten()
}

impl Feature {
    pub fn session_link(sid: &str, url: String) -> Option<Self> {
        use media::external_opener::{Scheme, classify};
        if let Some((path, line)) = vis_tui_text::file_link::location(&url) {
            return Some(Self::SessionFile {
                sid: sid.into(),
                path,
                line,
            });
        }
        matches!(
            classify(&url),
            Scheme::Http | Scheme::Https | Scheme::Mailto
        )
        .then_some(Self::OpenTarget(url))
    }

    async fn run(self, client: &Client, launch: &Launch) -> FeatureReply {
        let error = |e: Error| e.to_string();
        match self {
            Self::Navigation(query, reply) => {
                FeatureReply::Navigation(reply, client.navigator_query(&query).await.map_err(error))
            }
            Self::Palette(request) => FeatureReply::Palette(request.run(client).await),
            Self::Automations(request) => FeatureReply::Automations(request.run(client).await),
            Self::BrowserCatalog => FeatureReply::BrowserCatalog(
                client
                    .navigator_query(&vis_tui_wire::navigator::Query::Projects { catalog: true })
                    .await
                    .map_err(error),
            ),
            Self::Mutate(mutation) => {
                let result = client.navigator_mutation(&mutation).await.map_err(error);
                FeatureReply::Mutated(mutation, result)
            }
            Self::SetBrowserFavorite { id, favorite } => {
                let mutation = vis_tui_wire::navigator::Mutation::EditSession {
                    id,
                    edit: json!({"is_favorite": favorite}),
                };
                let result = client.navigator_mutation(&mutation).await.map_err(error);
                FeatureReply::BrowserFavorite {
                    mutation,
                    favorite,
                    result,
                }
            }
            Self::MoveNavigatorSession {
                mutation,
                notice,
                reopen,
            } => {
                let result = client.navigator_mutation(&mutation).await.map_err(error);
                FeatureReply::NavigatorMoved {
                    mutation,
                    result,
                    notice,
                    reopen,
                }
            }
            Self::CreateNavigatorDestination { create, sessions } => {
                use vis_tui_wire::navigator::Mutation;
                let result = async {
                    let destination = client.navigator_mutation(&create).await.map_err(error)?;
                    let id = destination["id"].as_str().ok_or_else(|| {
                        "The gateway did not return the destination ID".to_owned()
                    })?;
                    let mut moved = None;
                    for session in sessions {
                        let assign = match &create {
                            Mutation::CreateProject { .. } => Mutation::EditSession {
                                id: session,
                                edit: json!({"project_id": id}),
                            },
                            Mutation::CreateGroup { .. } => Mutation::AssignGroup {
                                id: session,
                                group: Some(id.to_owned()),
                            },
                            _ => return Err("The action does not create a destination".into()),
                        };
                        moved = Some(client.navigator_mutation(&assign).await.map_err(error)?);
                    }
                    Ok(moved.unwrap_or(destination))
                }
                .await;
                let reopen = matches!(create, Mutation::CreateProject { .. });
                let notice = if reopen {
                    "Moved session to project"
                } else {
                    "Moved session to group"
                };
                FeatureReply::NavigatorMoved {
                    mutation: create,
                    result,
                    notice,
                    reopen,
                }
            }
            Self::Settings(effect, session) => FeatureReply::Settings(
                settings::runtime::run(client, &vis_tui_wire::target::vis_home(), session, effect)
                    .await
                    .map_err(error),
            ),
            Self::SettingsLogin {
                target,
                session,
                owner,
                flow,
                cancel,
            } => FeatureReply::Settings(
                settings::runtime::login(client, target, session, owner, flow, cancel, |url| {
                    use crate::media::external_opener::{Host, open_commands};
                    // Start the browser and do not wait: the sign-in waits for the user.
                    for line in open_commands(Host::current(), url) {
                        if let Some((program, args)) = line.split_first()
                            && let Ok(mut child) = std::process::Command::new(program)
                                .args(args)
                                .stdin(std::process::Stdio::null())
                                .stdout(std::process::Stdio::null())
                                .stderr(std::process::Stdio::null())
                                .spawn()
                        {
                            std::thread::spawn(move || child.wait());
                            return Ok(());
                        }
                    }
                    Err(std::io::Error::other("no browser"))
                })
                .await
                .map_err(error),
            ),
            Self::PickFiles { sid, root } => {
                let result = crate::shell::attachment_keys::load(client, &sid, root).await;
                FeatureReply::FilePicker { sid, result }
            }
            Self::LoadSavedPicture(request) => {
                let sid = request.session.clone();
                let id = request.id.clone();
                let picture = media::saved_picture::load(client, request).await;
                FeatureReply::SavedPicture { sid, id, picture }
            }
            Self::OpenSessionImage(path) => {
                FeatureReply::Written(crate::shell::attachment_keys::open_picture(path).await)
            }
            Self::OpenSavedImage { source, filename } => FeatureReply::Written(
                crate::shell::attachment_keys::open_saved_picture(client, source, &filename).await,
            ),
            Self::AttachFiles(selection) => {
                let sid = selection.sid.clone();
                let result = selection.admit().await;
                FeatureReply::FilesAttached { sid, result }
            }
            Self::ModelKey { sid, key } => {
                let result = key.run(client, &sid).await.map_err(error);
                FeatureReply::ModelKey { sid, result }
            }
            Self::TeamEnabled(sid) => {
                let scope = vis_tui_wire::settings::Scope {
                    name: "session",
                    target_id: Some(&sid),
                };
                let enabled = client
                    .setting(scope, "subagents")
                    .await
                    .is_ok_and(|row| row["enabled"] == true);
                FeatureReply::TeamEnabled { sid, enabled }
            }
            Self::Models(sid) => {
                let entries = settings::runtime::session_model_entries(client, &sid).await;
                FeatureReply::Models(sid, entries)
            }
            Self::RunKeybinding {
                sid,
                extension,
                key,
                group,
                label,
            } => {
                let result = client
                    .run_session_keybinding(&sid, &extension, &key, group.as_deref())
                    .await
                    .map_err(error);
                FeatureReply::Keybinding { sid, label, result }
            }
            Self::CreateScopedSession(options, local_tab) => {
                FeatureReply::Created(options.run(client).await, local_tab)
            }
            Self::PickSidebarProject { project, root } => {
                let result = navigator::session::pick_project(client, &project)
                    .await
                    .map_err(error);
                FeatureReply::SidebarProject {
                    project,
                    root,
                    result,
                }
            }
            Self::MoveSidebarSessions(request) => {
                let project = request.project.clone();
                let result = request.run(client).await.map_err(error);
                FeatureReply::MovedSidebarSessions { project, result }
            }
            Self::CreateGroupAndMove { mutation, sessions } => {
                let result = navigator::session::create_and_move(client, &mutation, sessions).await;
                FeatureReply::Mutated(mutation, result.map_err(error))
            }
            Self::CreateSession => {
                let body = navigator::session::create_request(launch, None, None, create_key());
                FeatureReply::Created(
                    crate::diagnostic::timed(
                        "session-create",
                        client.create_session_resuming(&body),
                    )
                    .await,
                    None,
                )
            }
            Self::Activity {
                sid,
                id,
                after,
                revision,
                query,
            } => {
                let page = client
                    .state_activity_page(&sid, &id, after, revision, query.as_deref())
                    .await
                    .map_err(error);
                FeatureReply::Activity {
                    sid,
                    id,
                    after,
                    revision,
                    query,
                    page,
                }
            }
            Self::CancelTask { sid, id } => {
                let reply = client.state_cancel_task(&sid, &id).await.map_err(error);
                FeatureReply::TaskStopped { sid, id, reply }
            }
            Self::ExportActivities { sid, parts } => {
                use crate::transcript::ActivityCopyPart;
                use vis_tui_wire::ActivityExport;
                let mut texts = Vec::new();
                let mut failure = None;
                for part in parts {
                    match part {
                        ActivityCopyPart::Inline(text) => texts.push(text),
                        ActivityCopyPart::History { id, revision } => {
                            match client.state_activity_export(&sid, &id, revision).await {
                                Ok(ActivityExport::Complete(text)) => texts.push(text),
                                _ => {
                                    failure = Some("Could not copy every Activity history — press copy again to retry".into());
                                    break;
                                }
                            }
                        }
                    }
                }
                FeatureReply::ActivityExport(match failure {
                    Some(error) => Err(error),
                    None => Ok(texts
                        .into_iter()
                        .filter(|s| !s.trim().is_empty())
                        .collect::<Vec<_>>()
                        .join("\n\n")),
                })
            }
            Self::ExportActivity { sid, id, revision } => {
                use vis_tui_wire::ActivityExport;
                FeatureReply::ActivityExport(match client.state_activity_export(&sid, &id, revision).await {
                    Ok(ActivityExport::Complete(text)) if !text.trim().is_empty() => Ok(text),
                    Ok(ActivityExport::Changed) => Err("Activity changed while copying — show it again from the first operation, then copy".into()),
                    _ => Err("Could not copy the whole Activity history — press copy again to retry".into()),
                })
            }
            Self::TaskLog(log) => {
                let lines = match client.state_task_log(&log.sid, &log.id).await {
                    Ok(page) => match page["lines"].as_array() {
                        None => vec!["This task keeps no output.".into()],
                        Some(lines) if lines.is_empty() => vec!["No output yet.".into()],
                        Some(lines) => lines
                            .iter()
                            .filter_map(|line| line.as_str().map(str::to_owned))
                            .collect(),
                    },
                    Err(error) => vec![format!("Could not read the output: {error}")],
                };
                FeatureReply::TaskLog(log, lines)
            }
            Self::ViewAction { sid, id, body } => FeatureReply::Written(
                client
                    .state_view_action(&sid, &id, &body)
                    .await
                    .map_err(error),
            ),
            Self::Live { sid, effect } => match effect {
                live_views::Effect::Repair(id) => {
                    let state = client.state_view(&sid, &id).await.map_err(error);
                    FeatureReply::LiveRepair { sid, id, state }
                }
                live_views::Effect::Stop { id, note } => {
                    let body = note.map_or_else(
                        || json!({"action":"interrupt"}),
                        |note| json!({"action":"interrupt", "note":note}),
                    );
                    match client.state_view_action(&sid, &id, &body).await {
                        Ok(value) => FeatureReply::Written(Ok(value)),
                        Err(error) => FeatureReply::LocalNotice(Message::TimedNotice {
                            text: format!("Could not stop the view: {error}"),
                            level: "error",
                            ttl_ms: 5000,
                            now_ms: now_ms(),
                        }),
                    }
                }
                live_views::Effect::Answer { id, answer } => {
                    let cancelling = matches!(answer, live_views::form::Answer::Cancel);
                    let body = match answer {
                        live_views::form::Answer::Submit(values) => {
                            json!({"action":"submit", "values":values})
                        }
                        live_views::form::Answer::Cancel => json!({"action":"cancel"}),
                    };
                    let outcome = match client.state_view_action(&sid, &id, &body).await {
                        Ok(value) => Some(value),
                        Err(Error::Status { status, .. }) if status.as_u16() == 404 => {
                            Some(json!({"is_accepted":true}))
                        }
                        Err(_) => None,
                    };
                    let accepted = outcome.as_ref().is_some_and(|o| o["is_accepted"] == true);
                    // Only the form may display field validation messages. HTTP
                    // errors can echo input and must not go into a notice.
                    let errors = (!cancelling).then(|| {
                        outcome
                            .as_ref()
                            .and_then(|o| o["errors"].as_object())
                            .cloned()
                            .unwrap_or_default()
                    });
                    let notice = if cancelling && !accepted {
                        Some("Could not cancel the form.")
                    } else if outcome.is_none() {
                        Some("Could not submit the form.")
                    } else {
                        None
                    };
                    FeatureReply::FormAnswered {
                        sid,
                        id,
                        accepted,
                        errors,
                        notice,
                    }
                }
                live_views::Effect::SearchLog {
                    id,
                    node,
                    query,
                    from,
                    request_id,
                } => {
                    let page = client
                        .state_view_log(&sid, &id, &node, &query, from)
                        .await
                        .map_err(error);
                    FeatureReply::LogPage {
                        sid,
                        id,
                        request_id,
                        page,
                    }
                }
            },
            Self::InspectArtifacts { sid, request_id } => {
                let result = client
                    .session_artifacts(&sid)
                    .await
                    .map(|mut rows| {
                        rows.retain(|row| row["media_type"] != "application/vnd.vis.app+json");
                        rows
                    })
                    .map_err(|_| "Artifact index unavailable".into());
                FeatureReply::Artifacts {
                    sid,
                    request_id,
                    result,
                }
            }
            Self::OpenArtifact { sid, row } => {
                if row.is_live() {
                    let pane = read_recorded_view(client, &sid, &row).await;
                    return FeatureReply::RecordedView(sid, pane.map(Box::new));
                }
                let downloads = crate::shell::paths::saved_artifacts_dir();
                let result = media::open_artifact(client, &sid, &row, downloads).await;
                FeatureReply::ArtifactOpened { sid, result }
            }
            Self::ReorderProjectSession { id, delta } => {
                let reordered = client.reorder_project_session(&id, delta).await;
                if reordered {
                    FeatureReply::LocalNotice(Message::TimedNotice {
                        text: "Reordered session".into(),
                        level: "success",
                        ttl_ms: 1500,
                        now_ms: now_ms(),
                    })
                } else {
                    FeatureReply::Written(Ok(Value::Null))
                }
            }
            Self::OpenMcpApp {
                sid,
                iteration,
                index,
            } => {
                let (text, level, ttl_ms) = match client.mcp_app_url(&sid, &iteration, index).await
                {
                    Ok(url) => {
                        let cwd = std::env::current_dir().unwrap_or_default();
                        match media::external_opener::open(&cwd, &url, false).await {
                            Ok(_) => ("Opened the MCP app in the browser.", "info", 2500),
                            Err(_) => ("The browser could not open the MCP app.", "warn", 5000),
                        }
                    }
                    Err(_) => ("Artifact could not be opened.", "warn", 5000),
                };
                FeatureReply::LocalNotice(Message::TimedNotice {
                    text: text.into(),
                    level,
                    ttl_ms,
                    now_ms: now_ms(),
                })
            }
            Self::SessionFile { sid, path, line } => {
                match client.session_file(&sid, &path, line).await {
                    Ok(file) if file["kind"] == "media" => {
                        let Some(content) = file["content_url"]
                            .as_str()
                            .filter(|s| s.starts_with("/v1/sessions/"))
                        else {
                            return FeatureReply::Written(Err("Media URL unavailable.".into()));
                        };
                        let url = format!("{}{content}", client.target().base_url());
                        FeatureReply::Written(
                            media::external_opener::open(std::path::Path::new("."), &url, false)
                                .await
                                .map(|_| Value::Null)
                                .map_err(|_| "Cannot open the media stream.".into()),
                        )
                    }
                    Ok(file) => FeatureReply::SessionFile(sid, path, file),
                    Err(error) => FeatureReply::Written(Err(error.to_string())),
                }
            }
            Self::OpenTarget(url) => {
                let cwd = std::env::current_dir().unwrap_or_default();
                FeatureReply::Written(
                    media::external_opener::open(&cwd, &url, false)
                        .await
                        .map(|_| Value::Null)
                        .map_err(|_| "Cannot open the target.".into()),
                )
            }
            Self::OpenStagedAttachment(row) => {
                FeatureReply::StagedPreview(media::open_staged_row(row).await)
            }
            Self::OpenStagedFile(item) => {
                let result = async {
                    media::open_staged_attachment(
                        &item.filename,
                        item.staged_bytes()?,
                        item.reveal_in_file_manager(),
                    )
                    .await
                }
                .await;
                FeatureReply::Written(
                    result
                        .map(|_| Value::Null)
                        .map_err(|_| "Cannot open the attachment.".into()),
                )
            }
            Self::OpenMedia { node, before } => {
                let cwd = std::env::current_dir().unwrap_or_default();
                let result = media::open_media(&cwd, &node, before).await;
                FeatureReply::Written(if matches!(result, media::OpenMedia::Failed) {
                    Err("Cannot open the media.".into())
                } else {
                    Ok(Value::Null)
                })
            }
            Self::Media(effect) => FeatureReply::Media(media::raster_effect(effect).await),
            Self::SelectModel(sid, choice) => {
                let result = crate::shell::model_keys::select_model(
                    client,
                    &sid,
                    choice
                        .as_ref()
                        .map(|p| (p.provider.as_str(), p.model.as_str())),
                )
                .await
                .map_err(error);
                FeatureReply::ModelSelected(sid, result)
            }
        }
    }
}

pub async fn run(
    target: Target,
    connected: Arc<OnceLock<Arc<Client>>>,
    startup: Startup,
    messages: mpsc::Sender<Message>,
    mut requests: mpsc::Receiver<Request>,
    mut shutdown: oneshot::Receiver<()>,
) {
    let client = tokio::select! {
        result = crate::diagnostic::timed("gateway-connect", Client::connect(target, version())) => match result {
            Ok(client) => client,
            Err(error) => { let _ = messages.send(Message::GatewayError(error.to_string())).await; return; }
        },
        _ = &mut shutdown => return,
    };
    let client = Arc::new(client);
    let _ = connected.set(Arc::clone(&client));
    {
        let session_loop = serve(&client, startup, &messages, &mut requests);
        tokio::select! {
            () = session_loop => {},
            _ = &mut shutdown => {},
        }
    }
    let _ = timeout(Duration::from_secs(2), client.release()).await;
}

#[derive(Default)]
pub struct Startup {
    pub open: Option<String>,
    pub recent: bool,
    pub launch: Launch,
}

fn create_key() -> String {
    use std::sync::atomic::{AtomicU64, Ordering};
    static SERIAL: AtomicU64 = AtomicU64::new(0);
    format!(
        "tui:{}-{}-{}",
        std::process::id(),
        wall_ms(),
        SERIAL.fetch_add(1, Ordering::Relaxed)
    )
}

async fn open_session(
    client: &Client,
    id: &str,
    tools: &mut Option<Vec<String>>,
) -> Result<Message, Error> {
    if let Some(tools) = tools.take()
        && let Err(error) = client.set_saved_session_tools(id, &tools).await
    {
        return Ok(Message::LaunchError(format!("--tools: {error}")));
    }
    let (session, data) =
        crate::diagnostic::timed("session-detail", client.session_detail(id)).await?;
    Ok(Message::OpenedAt { session, data })
}

async fn missing_session(client: &Client, id: &str) -> Message {
    let mut text = format!("Session not found: {id}");
    let rows = client
        .sessions(10, None)
        .await
        .map(|page| page.sessions)
        .unwrap_or_default();
    if rows.is_empty() {
        text.push_str(
            "\n\nNo sessions exist yet - run `vis-agent tui` without --session-id first.",
        );
    } else {
        text.push_str("\n\nAvailable sessions (most recent first):");
        for row in rows {
            use std::fmt::Write;
            let short: String = row.id.chars().take(8).collect();
            let title = row
                .title
                .as_deref()
                .filter(|title| !title.trim().is_empty())
                .unwrap_or("(untitled)");
            let _ = write!(text, "\n  {short}  {title}");
        }
        text.push_str("\n\nUse the 8-char prefix or full UUID with --session-id.");
    }
    Message::LaunchError(text)
}

fn recent_session(rows: &[vis_tui_wire::model::Session]) -> Option<&str> {
    rows.iter()
        .rev()
        .filter(|row| {
            row.turn_count > 0
                || !matches!(
                    row.title
                        .as_deref()
                        .unwrap_or_default()
                        .trim()
                        .to_ascii_lowercase()
                        .as_str(),
                    "" | "untitled" | "untitled session"
                )
        })
        .max_by_key(|row| {
            (
                row.favorite_rank.map(|rank| std::cmp::Reverse(rank as i64)),
                row.turn_count > 0,
                row.modified_at.or(row.created_at).unwrap_or_default(),
                row.turn_count,
            )
        })
        .map(|row| row.id.as_str())
}

async fn serve(
    client: &Arc<Client>,
    startup: Startup,
    messages: &mpsc::Sender<Message>,
    requests: &mut mpsc::Receiver<Request>,
) {
    let (sub, wanted) = watch::channel(Vec::new());
    let (events, mut signals) = mpsc::channel(32);
    let (applied, acknowledgements) = mpsc::unbounded_channel();
    let (resync, retry) = watch::channel(0_u64);
    let listener = events::run(client, wanted, acknowledgements, retry, events);
    let (attached, readiness) = watch::channel(BTreeMap::new());
    let dispatcher = async {
        let voice = VoiceRuntime::default();
        let (voice_out, mut voice_in) = mpsc::unbounded_channel();
        let mut selected: Option<String> = None;
        // Read after stream.ready so changes made during setup are not missed.
        let mut refresh = false;
        let mut launch = startup.launch;
        let mut tools = launch.open_tools.take();
        let mut initial = Some((startup.open, startup.recent));
        let launch = &launch;
        let mut reads = FuturesUnordered::new();
        let mut repairs = BTreeMap::<String, AbortHandle>::new();
        let mut frames = Vec::new();
        let mut next_paint = tokio::time::Instant::now();
        let batch = Duration::from_millis(80);
        let mut features = FuturesUnordered::new();
        let mut writes = FuturesOrdered::new();
        // Only one mutation runs at once. FuturesOrdered orders *outputs*
        // only, so wait to put the next command in it until the last completes.
        let mut waiting = VecDeque::new();
        while !messages.is_closed() {
            if refresh {
                let message = match crate::diagnostic::timed(
                    "sessions",
                    client.state_recent_sessions(),
                )
                .await
                {
                    Ok(page) => Message::Sessions(page.sessions),
                    Err(error) => Message::GatewayError(error.to_string()),
                };
                if messages.send(message).await.is_err() {
                    break;
                }
                refresh = false;
            }
            if let Some((id, recent)) = initial.take() {
                let event = if let Some(id) = id {
                    let resolved = client.resolve_saved_session_id(&id).await;
                    Some(match resolved {
                        Ok(Some(full)) => match open_session(client, &full, &mut tools).await {
                            Ok(message) => message,
                            Err(Error::Http(_)) => missing_session(client, &id).await,
                            Err(error) => Message::LaunchError(error.to_string()),
                        },
                        Ok(None) => missing_session(client, &id).await,
                        Err(error) => Message::LaunchError(error.to_string()),
                    })
                } else if recent {
                    let page = client.sessions(15, None).await.ok();
                    let event = if let Some(id) = page
                        .as_ref()
                        .and_then(|page| recent_session(&page.sessions))
                    {
                        open_session(client, id, &mut tools).await.ok()
                    } else {
                        None
                    };
                    Some(event.unwrap_or(Message::CreateStartupSession))
                } else {
                    None
                };
                if let Some(event) = event
                    && messages.send(event).await.is_err()
                {
                    break;
                }
            }
            if let Some(id) = selected.take() {
                let result = open_session(client, &id, &mut tools).await;
                let event = result.unwrap_or_else(|error| Message::GatewayError(error.to_string()));
                if messages.send(event).await.is_err() {
                    break;
                }
            }
            if writes.is_empty()
                && let Some(effect) = waiting.pop_front()
            {
                writes.push_back(write_when_attached(client, effect, readiness.clone()));
            }
            let message = tokio::select! {
                signal = signals.recv() => match signal {
                    Some(Signal::Connected) => {
                        refresh = true;
                        Some(Message::StreamConnected)
                    }
                    Some(Signal::Fleet(event)) => {
                        refresh |= ingress::refresh_fleet(&event);
                        Message::fleet(event, now_ms())
                    }
                    Some(signal @ (Signal::Missing(_) | Signal::NotLive(_))) => {
                        let (tab, missing) = match signal {
                            Signal::Missing(tab) => (tab, true),
                            Signal::NotLive(tab) => (tab, false),
                            _ => unreachable!(),
                        };
                        if let Some(old) = repairs.remove(&tab.session) { old.abort(); }
                        attached.send_modify(|rows| { rows.insert(tab.session.clone(), (tab.token, false)); });
                        if !frames.is_empty() && messages.send(Message::AttachFrames(std::mem::take(&mut frames))).await.is_err() { break; }
                        Some(Message::SessionNotLive { tab, missing })
                    }
                    Some(Signal::Blocked(message)) => Some(Message::GatewayError(message.into())),
                    Some(Signal::Session { stamp, frame, recovery }) => {
                        if let Some(id) = frame["session_id"].as_str() {
                            match frame["type"].as_str() {
                                Some("session.attached") => attached.send_modify(|rows| { rows.insert(id.to_owned(), (stamp.token, true)); }),
                                Some("session.deleted") => attached.send_modify(|rows| { rows.insert(id.to_owned(), (stamp.token, false)); }),
                                _ => {}
                            }
                        }
                        let delta = frame["type"] == "content.block.delta";
                        if frame["type"] == "session.attached" || frame["type"] == "session.deleted" {
                            frames.retain(|(previous, _, _, _)| *previous != stamp);
                        }
                        frames.push((stamp, frame, now_ms(), recovery));
                        if !delta || frames.len() >= 128 || tokio::time::Instant::now() >= next_paint {
                            next_paint = tokio::time::Instant::now() + batch;
                            Some(Message::AttachFrames(std::mem::take(&mut frames)))
                        } else {
                            None
                        }
                    }
                    Some(Signal::Disconnected) => {
                        for old in std::mem::take(&mut repairs).into_values() { old.abort(); }
                        attached.send_modify(BTreeMap::clear);
                        if !frames.is_empty() && messages.send(Message::AttachFrames(std::mem::take(&mut frames))).await.is_err() { break; }
                        Some(Message::StreamDisconnected)
                    }
                    None => break,
                },
                () = tokio::time::sleep_until(next_paint), if !frames.is_empty() => {
                    next_paint = tokio::time::Instant::now() + batch;
                    Some(Message::AttachFrames(std::mem::take(&mut frames)))
                }
                message = voice_in.recv() => message.map(Message::Voice),
                _ = features.next(), if !features.is_empty() => None,
                result = reads.next(), if !reads.is_empty() => result.flatten(),
                result = writes.next(), if !writes.is_empty() => result.flatten(),
                request = requests.recv() => match request {
                    Some(Request::Refresh) => { refresh = true; resync.send_modify(|n| *n = n.wrapping_add(1)); None }
                    Some(Request::Open(id)) => { selected = Some(id); None }
                    Some(Request::Feature(feature, out)) => {
                        features.push(async move { let _ = out.send(feature.run(client, launch).await).await; });
                        None
                    }
                    Some(Request::Voice(effect)) => {
                        let out = voice_out.clone();
                        voice.run(effect, client.clone(), move |message| { let _ = out.send(message); });
                        None
                    }
                    Some(Request::Effect(Effect::Subscribe(ids))) => {
                        repairs.retain(|id, old| {
                            let keep = ids.iter().any(|w| w.session == *id);
                            if !keep { old.abort(); }
                            keep
                        });
                        attached.send_modify(|rows| rows.retain(|id, (token, _)| ids.iter().any(|w| w.session == *id && w.token == *token)));
                        let _ = sub.send_if_modified(|old| {
                            if *old == ids { false } else { *old = ids; true }
                        });
                        None
                    }
                    Some(Request::Effect(Effect::Applied(ack))) => {
                        let _ = applied.send(ack);
                        None
                    }
                    Some(Request::Effect(effect)) => {
                        let writes_gateway = matches!(effect, Effect::ReleaseSession(_) | Effect::DeleteUnboundSession(_) | Effect::MarkSessionRead(_) | Effect::Session {
                            request: SessionRequest::Submit {..} | SessionRequest::Queue(_) | SessionRequest::Cancel {..} | SessionRequest::CancelCurrent {..} | SessionRequest::CancelDetached | SessionRequest::DrainIdle | SessionRequest::ToggleThinkingSummary, ..
                        });
                        if writes_gateway {
                            waiting.push_back(effect);
                        } else {
                            let cancel = if let Effect::Session { id, request: SessionRequest::Repair(_), .. } = &effect {
                                let (handle, reg) = AbortHandle::new_pair();
                                if let Some(old) = repairs.insert(id.clone(), handle) { old.abort(); }
                                Some(reg)
                            } else { None };
                            reads.push(read_effect(client, effect, cancel));
                        }
                        None
                    }
                    None => break,
                },
            };
            if let Some(message) = message
                && messages.send(message).await.is_err()
            {
                break;
            }
        }
    };
    tokio::select! { () = dispatcher => {}, () = listener => {} }
}

async fn write_when_attached(
    client: &Client,
    effect: Effect,
    mut readiness: watch::Receiver<BTreeMap<String, (u64, bool)>>,
) -> Option<Message> {
    if let Effect::Session {
        id,
        epoch,
        request: request @ SessionRequest::Submit { .. },
    } = &effect
    {
        let wait = async {
            loop {
                if let Some((_, ready)) = readiness
                    .borrow_and_update()
                    .get(id)
                    .filter(|(token, _)| token == epoch)
                    .copied()
                {
                    return ready;
                }
                if readiness.changed().await.is_err() {
                    return false;
                }
            }
        };
        if !timeout(Duration::from_secs(30), wait)
            .await
            .unwrap_or(false)
        {
            return Some(Message::Response {
                id: id.clone(),
                epoch: *epoch,
                request: request.clone(),
                result: Err("The session tab is not attached.".into()),
                now_ms: now_ms(),
            });
        }
    }
    execute(client, effect).await
}

async fn read_turn_with_trace(
    client: &Client,
    session: &str,
    id: &str,
    require_complete: bool,
) -> Result<Value, Error> {
    let mut row = client.state_turn_with_trace(session, id).await?;
    if row["turn_id"] == id
        && TurnStatus::from_wire(&row["status"]).is_some_and(TurnStatus::is_terminal)
        && (!require_complete || crate::state::complete_trace(&row, &row["trace"]))
        && let Some(iterations) = row["trace"].get("iterations")
    {
        row["iterations"] = iterations.clone();
    }
    Ok(row)
}

pub(crate) async fn read_effect(
    client: &Client,
    effect: Effect,
    cancel: Option<AbortRegistration>,
) -> Option<Message> {
    if let Some(cancel) = cancel {
        Abortable::new(execute(client, effect), cancel)
            .await
            .ok()
            .flatten()
    } else {
        execute(client, effect).await
    }
}

async fn execute(client: &Client, effect: Effect) -> Option<Message> {
    match effect {
        Effect::Subscribe(_) | Effect::Applied(_) => None,
        Effect::ReleaseSession(id) => {
            let _ = client.state_release_session(&id).await;
            None
        }
        Effect::DeleteUnboundSession(id) => {
            let _ = client
                .navigator_mutation(&vis_tui_wire::navigator::Mutation::DeleteSession { id })
                .await;
            None
        }
        Effect::MarkSessionRead(id) => {
            let _ = client.state_mark_session_read(&id).await;
            None
        }
        Effect::Session { id, epoch, request } => {
            match &request {
                SessionRequest::Repair(base) if !base.needed() => return None,
                SessionRequest::RecoverView { permit, .. }
                | SessionRequest::Turn {
                    purpose:
                        TurnRead::Terminal {
                            pending: Some(permit),
                            ..
                        },
                    ..
                } if !permit.begin_dispatch() => {
                    return None;
                }
                _ => {}
            }
            let result = read_or_write(client, &id, &request)
                .await
                .map_err(|error| error.to_string());
            Some(Message::Response {
                id,
                epoch,
                request,
                result,
                now_ms: now_ms(),
            })
        }
    }
}

fn queue_delete_result(result: Result<Value, Error>) -> Result<Value, Error> {
    match result {
        // A missing row has gone. A conflict means it is no longer queued.
        Err(Error::Status { status, .. }) if matches!(status.as_u16(), 404 | 409) => {
            Ok(Value::Null)
        }
        other => other,
    }
}

#[cfg(test)]
#[test]
fn a_cancelled_or_started_queue_row_does_not_return_to_the_editor_twice() {
    let reply = |status: u16| Error::Status {
        status: status.try_into().unwrap(),
        code: None,
        message: String::new(),
    };
    assert!(queue_delete_result(Err(reply(404u16))).is_ok());
    assert!(queue_delete_result(Err(reply(409u16))).is_ok());
    assert!(queue_delete_result(Err(reply(503u16))).is_err());
}

async fn read_or_write(
    client: &Client,
    id: &str,
    request: &SessionRequest,
) -> Result<Value, Error> {
    match request {
        SessionRequest::Repair(base) if base.queue_only => client.state_queued_turns(id).await,
        SessionRequest::Repair(_) => {
            let data = client.session_snapshot(id).await?;
            Ok(json!({
                "history": data["transcript"],
                "queue": {"turns": data["queued_turns"], "queue_paused": data["queue_paused"]},
                "live": data["live_views"]["views"],
                "input": data["input_views"]["requests"],
                "attach": data["attach"],
                "model_settings": data["model_settings"],
                "slashes": data["slashes"],
                "keybindings": data["keybindings"],
            }))
        }
        SessionRequest::History { offset, limit } => {
            client.state_transcript(id, Some(*offset), *limit).await
        }
        SessionRequest::Submit { row, .. } => client.state_submit(id, &request_body(row)).await,
        SessionRequest::Queue(command) => match command {
            QueueCommand::Delete(turn) => {
                queue_delete_result(client.state_queue_delete(id, turn).await)
            }
            QueueCommand::FetchThenDelete(turn) => {
                let read = client.state_turn_attachments(id, turn).await?;
                let deleted = queue_delete_result(client.state_queue_delete(id, turn).await)?;
                Ok(json!({"attachments": read["attachments"], "deleted": deleted}))
            }
            QueueCommand::Move { turn_id, position } => {
                client
                    .state_queue_edit(
                        id,
                        turn_id,
                        &json!({"queue_position":position.saturating_add(1)}),
                    )
                    .await
            }
            QueueCommand::Deliver { turn_id, delivery } => {
                client
                    .state_queue_edit(id, turn_id, &json!({"deliver":delivery.wire()}))
                    .await
            }
            QueueCommand::SendNow => client.state_queue_send_now(id).await,
            QueueCommand::Resume => client.state_queue_resume(id).await,
            QueueCommand::Enqueue(row) => client.state_submit(id, &request_body(row)).await,
        },
        SessionRequest::Cancel { turn_id, .. } => {
            retry_cancel(|| client.state_cancel(id, turn_id)).await
        }
        SessionRequest::CancelCurrent { owner_key, .. } => {
            retry_cancel(|| client.state_cancel_current(id, owner_key)).await
        }
        SessionRequest::Vc => client.session_vc(id).await,
        SessionRequest::Secrets => client.state_secrets(id).await,
        SessionRequest::SecretDelete { name } => client.state_secret_delete(id, name).await,
        SessionRequest::ProbeOwnedTurn { owner_key, .. } => {
            let answer = client.state_turns(id).await?;
            Ok(answer["turns"]
                .as_array()
                .into_iter()
                .flatten()
                .find(|row| row["idempotency_key"] == owner_key.as_str())
                .cloned()
                .unwrap_or_default())
        }
        SessionRequest::CancelTask { id: task_id, .. } => {
            client.cancel_background_task(id, task_id).await
        }
        SessionRequest::CancelDetached => {
            let rows = client.state_turns(id).await?;
            let turn = rows["turns"]
                .as_array()
                .into_iter()
                .flatten()
                .find_map(|turn| {
                    matches!(turn["status"].as_str(), Some("running" | "streaming"))
                        .then(|| turn["turn_id"].as_str())
                        .flatten()
                });
            match turn {
                Some(turn) => retry_cancel(|| client.state_cancel(id, turn)).await,
                None => Ok(Value::Null),
            }
        }
        SessionRequest::DrainIdle => client.state_drain_idle(id).await,
        SessionRequest::Turn { turn_id, purpose } => match purpose {
            TurnRead::Earlier { .. } => client.state_trace(id, turn_id).await,
            TurnRead::Seed { .. } => client.state_turn(id, turn_id).await,
            TurnRead::Recovery { trace: false, .. } => client.state_turn(id, turn_id).await,
            TurnRead::Recovery { trace: true, .. } => {
                read_turn_with_trace(client, id, turn_id, true).await
            }
            _ => read_turn_with_trace(client, id, turn_id, false).await,
        },
        SessionRequest::AttachmentWords { turn_id, .. } => {
            client.state_attachment_words(id, turn_id).await
        }
        SessionRequest::View { id: view, .. } | SessionRequest::RecoverView { id: view, .. } => {
            client.state_view(id, view).await
        }
        SessionRequest::ProviderLimits { provider, .. } => {
            crate::diagnostic::timed(
                "provider-limits",
                client.state_provider_limits(id, provider),
            )
            .await
        }
        SessionRequest::RefreshModel { .. } => {
            let mut answer =
                crate::diagnostic::timed("session-model", client.state_session_model(id)).await?;
            if answer["model"]["provider"].is_null()
                && answer["default"]["provider"].is_null()
                && let Ok(fleet) = client.settings_router(Some(id), false).await
            {
                answer["no_provider"] =
                    json!(fleet["providers"].as_array().is_some_and(Vec::is_empty));
            }
            Ok(answer)
        }
        SessionRequest::ModelDetails { route, .. } => {
            crate::shell::model_keys::model_details(client, id, route.clone()).await
        }
        SessionRequest::Subagents { .. } => {
            client
                .setting(settings::runtime::session_scope(id), "subagents")
                .await
        }
        SessionRequest::ToggleThinkingSummary => {
            client
                .change_setting(
                    settings::runtime::session_scope(id),
                    "thinking_summary",
                    vis_tui_wire::settings::SettingWrite::Toggle,
                )
                .await
        }
        SessionRequest::Slashes { .. } => client.state_slashes(id).await,
        SessionRequest::Keybindings { .. } => {
            client.session_keybindings(id).await.map(Value::Array)
        }
    }
}

async fn retry_cancel<F: Future<Output = Result<Value, Error>>>(
    mut send: impl FnMut() -> F,
) -> Result<Value, Error> {
    for delay in [200, 400] {
        match send().await {
            Err(Error::Transport { .. }) => tokio::time::sleep(Duration::from_millis(delay)).await,
            result => return cancel_response(result),
        }
    }
    cancel_response(send().await)
}

fn cancel_response(result: Result<Value, Error>) -> Result<Value, Error> {
    match result {
        Err(Error::Status { code, .. }) => {
            Ok(json!({"cancel_error": code.unwrap_or_else(|| "gateway-error".into())}))
        }
        Err(Error::Transport { .. }) => Ok(json!({"cancel_error": "gateway-unreachable"})),
        result => result,
    }
}

#[cfg(test)]
mod launch_tests {
    use super::*;

    #[test]
    fn session_create_body_matches_reference_launch_keys() {
        // chat/create-session* and client/create-session!: absent options are absent
        // on the wire, and explicit empty lists must not turn into absent keys.
        let root = || Some("/work/sample".into());
        let key = "tui:fixture";
        assert_eq!(
            serde_json::to_value(navigator::session::create_request(
                &Launch::default(),
                root(),
                None,
                key.into()
            ))
            .unwrap(),
            json!({
                "channel":"tui", "root":"/work/sample", "idempotency_key":"tui:fixture"
            })
        );
        let launch = Launch {
            runtime_id: Some("babashka".into()),
            sources: Some(vec![]),
            extensions: Some(vec!["clj".into()]),
            tools: Some(vec!["-clj.format".into()]),
            open_tools: Some(vec!["not-for-new-sessions".into()]),
        };
        assert_eq!(
            serde_json::to_value(navigator::session::create_request(
                &launch,
                root(),
                None,
                key.into()
            ))
            .unwrap(),
            json!({
                "channel":"tui", "root":"/work/sample", "idempotency_key":"tui:fixture",
                "runtime_id":"babashka", "sources":[], "extensions":["clj"], "tools":["-clj.format"]
            })
        );
    }

    #[tokio::test]
    async fn bundled_session_flows_send_one_request_each() {
        use tokio::{
            io::{AsyncReadExt, AsyncWriteExt},
            net::TcpListener,
        };
        use vis_tui_wire::model::{MIN_CLIENT_PROTOCOL, MIN_GATEWAY_PROTOCOL, PROTOCOL};

        let server = TcpListener::bind("127.0.0.1:0").await.unwrap();
        let target = Target::resolve(
            Some(&server.local_addr().unwrap().to_string()),
            None,
            None,
            std::path::PathBuf::new(),
        )
        .unwrap();
        const BASELINE: &str = "?include=resume%2Cqueued%2Ctranscript%2Clive_views%2Cinput_views%2Cmodel%2Cslashes%2Ckeybindings&channel=tui&limit=10&attachments=descriptors&summary=true";
        let create = format!("POST /v1/sessions{BASELINE} HTTP/1.1");
        let detail = format!("GET /v1/sessions/new{BASELINE} HTTP/1.1");
        let turn = "GET /v1/sessions/new/turns/t?include=trace HTTP/1.1";
        let expect = [
            create.clone(),
            detail.clone(),
            detail.clone(),
            create.clone(),
            turn.into(),
        ];
        let (seen, mut paths) = mpsc::unbounded_channel();
        let mock = tokio::spawn(async move {
            let fixture: Value = serde_json::from_str(include_str!(
                "../../../../../contract/fixtures/gateway-answers.json"
            ))
            .unwrap();
            let mut attach = None;
            loop {
                let (mut socket, _) = server.accept().await.unwrap();
                let mut headers = Vec::new();
                while !headers.ends_with(b"\r\n\r\n") {
                    headers.push(socket.read_u8().await.unwrap());
                }
                let headers = std::str::from_utf8(&headers).unwrap();
                let request = headers.lines().next().unwrap();
                let length = headers
                    .lines()
                    .find_map(|line| {
                        let (key, value) = line.split_once(':')?;
                        key.eq_ignore_ascii_case("content-length")
                            .then(|| value.trim().parse().unwrap())
                    })
                    .unwrap_or(0);
                let mut bytes = vec![0; length];
                socket.read_exact(&mut bytes).await.unwrap();
                assert!(request.ends_with(" HTTP/1.1"));
                seen.send(request.to_owned()).unwrap();
                let body = match request {
                    "GET /healthz HTTP/1.1" => json!({"status":"ok","id":"test","protocol":{
                        "protocol":PROTOCOL,"min_client":MIN_CLIENT_PROTOCOL,"min_gateway":MIN_GATEWAY_PROTOCOL,"version":null,"build":null
                    }}),
                    "POST /v1/clients HTTP/1.1" => fixture["answers"]["POST /v1/clients"].clone(),
                    "GET /v1/sessions/actions/search?q=&limit=50 HTTP/1.1" => json!({"sessions":[]}),
                    path if path == create || path == detail => {
                        let body = serde_json::from_slice::<Value>(&bytes).unwrap_or_default();
                        json!({
                            "id":"new","channel":"tui","agent_name":"Vis","status":"idle","live":false,"turn_count":0,
                            "root":"/new", "project_id":body["project_id"], "group_id":body["group_id"],
                            "attach":{"epoch":"e","cursor":0},
                            "resume":{"root":"/new","cursor":0}, "queued_turns":[], "queue_paused":null,
                            "transcript":{"turns":[]},"live_views":{"views":[]},"input_views":{"requests":[]},
                            "model_settings":{"model":null,"default":null},"slashes":{"commands":[]},
                            "keybindings":{"keybindings":[]}
                        })
                    }
                    path if path == turn => json!({
                        "turn_id":"t", "status":"completed", "trace":{"iterations":[{"position":1}]}
                    }),
                    _ if request.starts_with("GET /v1/attach") => {
                        socket.write_all(b"HTTP/1.1 200 OK\r\ncontent-type: text/event-stream\r\n\r\ndata: {\"type\":\"stream.ready\",\"epoch\":\"e\",\"stream_id\":\"ready\",\"server_time_ms\":0,\"max_sessions\":32}\n\n").await.unwrap();
                        assert!(attach.replace(socket).is_none());
                        continue;
                    }
                    _ => panic!("unexpected request {request}"),
                }.to_string();
                socket.write_all(format!("HTTP/1.1 200 OK\r\ncontent-length: {}\r\nconnection: close\r\n\r\n{body}", body.len()).as_bytes()).await.unwrap();
            }
        });
        let client = Arc::new(Client::connect(target, "dev").await.unwrap());
        let (messages, mut messages_in) = mpsc::channel(16);
        let (requests, mut requests_in) = mpsc::channel(16);
        let connected = Arc::clone(&client);
        let worker = tokio::spawn(async move {
            serve(&connected, Startup::default(), &messages, &mut requests_in).await;
        });
        let (replies, mut replies_in) = mpsc::channel(1);
        timeout(Duration::from_secs(8), async {
            assert!(matches!(
                messages_in.recv().await,
                Some(Message::StreamConnected)
            ));
            assert!(matches!(
                messages_in.recv().await,
                Some(Message::Sessions(_))
            ));
            requests
                .send(Request::Feature(Feature::CreateSession, replies))
                .await
                .unwrap();
            let mut app = crate::state::App::new(None);
            let mut runtime = crate::shell::runtime::Runtime::default();
            let input = runtime.feature_reply(&app, replies_in.recv().await.unwrap(), 100);
            assert!(
                input.open.is_none(),
                "create must not request session detail"
            );
            assert_eq!(input.messages.len(), 1);
            for message in input.messages {
                app.reduce(message);
            }
            assert_eq!(app.active_session().unwrap().root.as_deref(), Some("/new"));
            assert!(matches!(
                open_session(&client, "new", &mut None).await.unwrap(),
                Message::OpenedAt { .. }
            ));
            let repair = read_or_write(&client, "new", &SessionRequest::Repair(Default::default()))
                .await
                .unwrap();
            assert_eq!(repair["history"]["turns"], json!([]));
            assert_eq!(repair["attach"]["epoch"], "e");
            let scoped = navigator::session::Create {
                launch: Launch::default(),
                root: None,
                project: Some("project".into()),
                group: None,
            }
            .run(&client)
            .await
            .unwrap();
            assert_eq!(scoped["project_id"], "project");
            assert!(scoped["group_id"].is_null());
            let ended = read_or_write(
                &client,
                "new",
                &SessionRequest::Turn {
                    turn_id: "t".into(),
                    purpose: TurnRead::Terminal {
                        generation: 1,
                        pending: None,
                    },
                },
            )
            .await
            .unwrap();
            assert_eq!(ended["iterations"], json!([{"position":1}]));
        })
        .await
        .unwrap();
        worker.abort();
        mock.abort();
        let paths: Vec<_> = std::iter::from_fn(|| paths.try_recv().ok()).collect();
        assert_eq!(paths.len(), expect.len() + 4, "{paths:?}");
        assert!(paths[2].starts_with("GET /v1/attach"));
        assert_eq!(
            paths[3],
            "GET /v1/sessions/actions/search?q=&limit=50 HTTP/1.1"
        );
        assert_eq!(&paths[4..], &expect);
    }

    #[test]
    fn continue_skips_untitled_shells_and_keeps_real_turns() {
        let row = |id, title, count| {
            serde_json::from_value::<vis_tui_wire::model::Session>(json!({
            "id": id, "channel": "tui", "title": title, "turn_count": count, "agent_name": "Vis",
            "status": "idle", "live": false
        })).unwrap()
        };
        let rows = [
            row("empty", " Untitled Session ", 0),
            row("named", "Notes", 0),
            row("historical", "Untitled", 1),
        ];
        assert_eq!(recent_session(&rows), Some("historical"));
        assert_eq!(recent_session(&rows[..1]), None);
    }
}

#[cfg(test)]
#[tokio::test]
async fn joined_activity_copy_exports_every_source_or_copies_nothing() {
    use crate::transcript::ActivityCopyPart;
    use tiny_http::{Response, Server};
    use vis_tui_wire::model::{MIN_CLIENT_PROTOCOL, MIN_GATEWAY_PROTOCOL, PROTOCOL};
    for changed in [false, true] {
        let server = Server::http("127.0.0.1:0").unwrap();
        let target = vis_tui_wire::Target::resolve(
            Some(&server.server_addr().to_string()),
            None,
            None,
            std::path::PathBuf::new(),
        )
        .unwrap();
        let task = std::thread::spawn(move || {
            let fixture: Value = serde_json::from_str(include_str!(
                "../../../../../contract/fixtures/gateway-answers.json"
            ))
            .unwrap();
            let replies = [
                ("/healthz", 200, json!({"status":"ok","id":"test","protocol":{
                    "protocol":PROTOCOL,"min_client":MIN_CLIENT_PROTOCOL,"min_gateway":MIN_GATEWAY_PROTOCOL,"version":null,"build":null
                }}).to_string()),
                ("/v1/clients",200,fixture["answers"]["POST /v1/clients"].to_string()),
                ("/v1/sessions/s/activity/a/export?revision=1",200,"first history".into()),
                ("/v1/sessions/s/activity/b/export?revision=2",if changed {409} else {200},"second history".into()),
            ];
            for (url, status, body) in replies {
                let request = server
                    .recv_timeout(std::time::Duration::from_secs(8))
                    .unwrap()
                    .unwrap();
                assert_eq!(request.url(), url);
                request
                    .respond(Response::from_string(body).with_status_code(status))
                    .unwrap();
            }
        });
        let client = Client::connect(target, "dev").await.unwrap();
        let result = Feature::ExportActivities {
            sid: "s".into(),
            parts: vec![
                ActivityCopyPart::History {
                    id: "a".into(),
                    revision: Some(1),
                },
                ActivityCopyPart::Inline("inline evidence".into()),
                ActivityCopyPart::History {
                    id: "b".into(),
                    revision: Some(2),
                },
            ],
        }
        .run(&client, &Launch::default())
        .await;
        let FeatureReply::ActivityExport(result) = result else {
            panic!("wrong reply")
        };
        if changed {
            assert!(result.is_err());
        } else {
            assert_eq!(
                result.unwrap(),
                "first history\n\ninline evidence\n\nsecond history"
            );
        }
        task.join().unwrap();
    }
}
