//! Network effects for the first screen. This module never draws to the TTY.

use crate::state::{
    Effect, Message, QueueCommand, SessionRequest, TurnRead, TurnWatch, ingress, request_body,
};
use crate::{
    cli::version,
    clock::{now_ms, wall_ms},
    live_views, media, navigator, settings,
    voice::{VoiceEffect, VoiceRuntime},
};
use futures::{
    StreamExt,
    future::{AbortHandle, Abortable},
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
    events::{self, Signal, Subscription},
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
    Models(String),
    RunKeybinding {
        sid: String,
        extension: String,
        key: String,
        group: Option<String>,
        label: String,
    },
    CreateSession,
    CreateSessionInGroup(String),
    SelectModel(String, Option<settings::provider::ModelPick>),
    Activity {
        sid: String,
        id: String,
        after: u64,
        revision: Option<u64>,
    },
    ExportActivity {
        sid: String,
        id: String,
        revision: Option<u64>,
    },
    FleetAppAction {
        id: String,
        kind: FleetAction,
        body: Value,
    },
    TaskLog(TaskLog),
    Live {
        sid: String,
        effect: live_views::Effect,
    },
    ViewAction {
        sid: String,
        id: String,
        body: Value,
    },
    SessionAppList(String),
    SessionAppRead {
        sid: String,
        id: String,
    },
    SessionAppWrite {
        sid: String,
        id: String,
        body: Value,
        receipt: Option<(u64, bool)>,
    },
    AttachmentPicker {
        sid: String,
        workspace: std::path::PathBuf,
    },
    StageAttachments(super::shell::attachments::Stage),
    SessionArtifacts(String),
    OpenMcpApp {
        sid: String,
        iteration: String,
        index: u64,
    },
    OpenTarget(String),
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

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum FleetAction {
    Connect,
    Run,
    Save(u64),
    Send(u64),
}

pub enum FeatureReply {
    FleetAppAction {
        id: String,
        kind: FleetAction,
        outcome: Value,
    },
    Navigation(navigator::Reply, Result<Value, String>),
    BrowserCatalog(Result<Value, String>),
    Settings(Result<settings::runtime::Reply, String>),
    Models(String, Vec<settings::provider::ModelEntry>),
    Keybinding {
        sid: String,
        label: String,
        result: Result<Value, String>,
    },
    Created(Result<vis_tui_wire::model::SessionCreated, Error>),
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
    Activity {
        sid: String,
        id: String,
        after: u64,
        revision: Option<u64>,
        page: Result<Value, String>,
    },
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
    SessionAppList {
        sid: String,
        result: Result<Value, String>,
    },
    SessionAppRead {
        sid: String,
        id: String,
        result: Result<Value, String>,
    },
    SessionAppWritten {
        sid: String,
        id: String,
        receipt: Option<(u64, bool)>,
        outcome: Value,
    },
    SessionArtifacts {
        sid: String,
        result: Result<Vec<Value>, String>,
    },
    AttachmentPicker(String, Option<super::shell::attachments::PickerSession>),
    StagedAttachments(String, crate::composer::attachments::Admission),
    LocalNotice(Message),
    Media(Option<media::MediaMsg>),
}

impl Feature {
    async fn run(self, client: &Client) -> FeatureReply {
        let error = |e: Error| e.to_string();
        match self {
            Self::Navigation(query, reply) => {
                FeatureReply::Navigation(reply, client.navigator_query(&query).await.map_err(error))
            }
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
            Self::CreateSession | Self::CreateSessionInGroup(_) => {
                let group = match &self {
                    Self::CreateSessionInGroup(group) => Some(group.as_str()),
                    _ => None,
                };
                let request = vis_tui_wire::model::SessionCreateRequest {
                    channel: Some("tui".into()),
                    root: std::env::current_dir()
                        .ok()
                        .and_then(|path| path.into_os_string().into_string().ok()),
                    idempotency_key: Some(format!("tui:{}-{}", std::process::id(), wall_ms())),
                    ..Default::default()
                };
                let created = client.create_session_in_group(&request, group).await;
                FeatureReply::Created(created)
            }
            Self::Activity {
                sid,
                id,
                after,
                revision,
            } => {
                let page = client
                    .state_activity_page(&sid, &id, after, revision)
                    .await
                    .map_err(error);
                FeatureReply::Activity {
                    sid,
                    id,
                    after,
                    revision,
                    page,
                }
            }
            Self::ExportActivity { sid, id, revision } => {
                use vis_tui_wire::ActivityExport;
                FeatureReply::ActivityExport(match client.state_activity_export(&sid, &id, revision).await {
                    Ok(ActivityExport::Complete(text)) if !text.trim().is_empty() => Ok(text),
                    Ok(ActivityExport::Changed) => Err("Activity changed while copying — show it again from the first operation, then copy".into()),
                    _ => Err("Could not copy the whole Activity history — press copy again to retry".into()),
                })
            }
            Self::FleetAppAction { id, kind, body } => {
                let outcome = client.app_action(None, &id, &body).await;
                FeatureReply::FleetAppAction { id, kind, outcome }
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
            Self::SessionAppList(sid) => {
                let result = client.session_apps(&sid).await.map_err(error);
                FeatureReply::SessionAppList { sid, result }
            }
            Self::SessionAppRead { sid, id } => {
                let result = client.app_read(Some(&sid), &id, None).await.map_err(error);
                FeatureReply::SessionAppRead { sid, id, result }
            }
            Self::SessionAppWrite {
                sid,
                id,
                body,
                receipt,
            } => {
                let outcome = client.app_action(Some(&sid), &id, &body).await;
                FeatureReply::SessionAppWritten {
                    sid,
                    id,
                    receipt,
                    outcome,
                }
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
            Self::AttachmentPicker { sid, workspace } => {
                let picker = match client.capabilities().await {
                    Ok(capabilities) => {
                        let paths = client
                            .suggest_files(&sid, "", 1000)
                            .await
                            .unwrap_or_default()
                            .into_iter()
                            .map(|row| row.name)
                            .collect();
                        let held_sid = sid.clone();
                        tokio::task::spawn_blocking(move || {
                            super::shell::attachments::PickerSession::new(
                                held_sid,
                                workspace,
                                &capabilities,
                                paths,
                            )
                        })
                        .await
                        .ok()
                    }
                    Err(_) => None,
                };
                FeatureReply::AttachmentPicker(sid, picker)
            }
            Self::StageAttachments(stage) => {
                let sid = stage.picker.sid.clone();
                let admission = tokio::task::spawn_blocking(move || stage.run())
                    .await
                    .unwrap_or_default();
                FeatureReply::StagedAttachments(sid, admission)
            }
            Self::SessionArtifacts(sid) => FeatureReply::SessionArtifacts {
                result: client.session_artifacts(&sid).await.map_err(error),
                sid,
            },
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
            Self::OpenTarget(url) => {
                let cwd = std::env::current_dir().unwrap_or_default();
                FeatureReply::Written(
                    media::external_opener::open(&cwd, &url, false)
                        .await
                        .map(|_| Value::Null)
                        .map_err(|_| "Cannot open the target.".into()),
                )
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
            Self::SelectModel(sid, choice) => FeatureReply::Written(
                client
                    .change_session_model(
                        &sid,
                        choice
                            .as_ref()
                            .map(|p| (p.provider.as_str(), p.model.as_str())),
                    )
                    .await
                    .map_err(error),
            ),
        }
    }
}

pub async fn run(
    target: Target,
    connected: Arc<OnceLock<Arc<Client>>>,
    open: Option<String>,
    recent: bool,
    messages: mpsc::Sender<Message>,
    mut requests: mpsc::Receiver<Request>,
    mut shutdown: oneshot::Receiver<()>,
) {
    let client = tokio::select! {
        result = Client::connect(target, version()) => match result {
            Ok(client) => client,
            Err(error) => { let _ = messages.send(Message::GatewayError(error.to_string())).await; return; }
        },
        _ = &mut shutdown => return,
    };
    let client = Arc::new(client);
    let _ = connected.set(Arc::clone(&client));
    {
        let session_loop = serve(&client, open, recent, &messages, &mut requests);
        tokio::select! {
            () = session_loop => {},
            _ = &mut shutdown => {},
        }
    }
    let _ = timeout(Duration::from_secs(2), client.release()).await;
}

async fn open_session(client: &Client, id: &str, messages: &mpsc::Sender<Message>) -> bool {
    let message = match client.session_detail(id).await {
        Ok((session, mut data)) => {
            if !data["resume"]["workspace"]["root"].is_string()
                && let Ok(workspace) = client.session_workspace(&session.id).await
            {
                data["workspace"] = workspace;
            }
            Message::OpenedAt {
                session,
                cursor: data["resume"]["cursor"].as_i64().unwrap_or_default(),
                data,
                now_ms: now_ms(),
            }
        }
        Err(error) => Message::GatewayError(error.to_string()),
    };
    messages.send(message).await.is_ok()
}

async fn serve(
    client: &Arc<Client>,
    open: Option<String>,
    recent: bool,
    messages: &mpsc::Sender<Message>,
    requests: &mut mpsc::Receiver<Request>,
) {
    let (_fleet, fleet_feed) = watch::channel(Subscription::Fleet);
    let (sub, session_feed) = watch::channel(Subscription::Off);
    let (fleet_events, mut fleet_signals) = mpsc::channel(32);
    let (session_events, mut session_signals) = mpsc::channel(32);
    let fleet_listener = events::run(client, fleet_feed, fleet_events);
    let session_listener = events::run(client, session_feed, session_events);
    let dispatcher = async {
        let voice = VoiceRuntime::default();
        let (voice_out, mut voice_in) = mpsc::unbounded_channel();
        let mut selected = open;
        let mut refresh = true;
        let mut recent = recent;
        let mut timer = tokio::time::interval(Duration::from_millis(250));
        timer.set_missed_tick_behavior(tokio::time::MissedTickBehavior::Skip);
        let mut reads = FuturesUnordered::new();
        let mut turn_reads = FuturesUnordered::new();
        let mut watches: BTreeMap<String, (TurnWatch, AbortHandle)> = BTreeMap::new();
        let mut features = FuturesUnordered::new();
        let mut writes = FuturesOrdered::new();
        // Only one mutation runs at once. FuturesOrdered orders *outputs*
        // only, so wait to put the next command in it until the last completes.
        let mut waiting = VecDeque::new();
        while !messages.is_closed() {
            if refresh {
                let message = match client.state_recent_sessions().await {
                    Ok(page) => {
                        if recent && selected.is_none() {
                            selected = page
                                .sessions
                                .iter()
                                .find(|row| {
                                    row.channel.as_deref() == Some("tui")
                                        && (row.turn_count != 0
                                            || row
                                                .title
                                                .as_ref()
                                                .is_some_and(|s| !s.trim().is_empty()))
                                })
                                .map(|row| row.id.clone());
                        }
                        recent = false;
                        if let Some(id) = &mut selected
                            && let Some(row) = page
                                .sessions
                                .iter()
                                .find(|row| row.id.starts_with(id.as_str()))
                        {
                            *id = row.id.clone();
                        }
                        Message::Sessions(page.sessions)
                    }
                    Err(error) => Message::GatewayError(error.to_string()),
                };
                if messages.send(message).await.is_err() {
                    break;
                }
                refresh = false;
            }
            if let Some(id) = selected.take()
                && !open_session(client, &id, messages).await
            {
                break;
            }
            if writes.is_empty()
                && let Some(effect) = waiting.pop_front()
            {
                writes.push_back(execute(client, effect));
            }
            let message = tokio::select! {
                signal = fleet_signals.recv() => match signal {
                    Some(Signal::Connected) => {
                        refresh = true;
                        reads.push(execute(client, Effect::RefreshFleetApps));
                        None
                    }
                    Some(Signal::Event(event)) => {
                        refresh |= ingress::refresh_fleet(&event);
                        match event["type"].as_str() {
                            Some("event.elided") => {
                                if event["scope"] == "fleet" {
                                    reads.push(execute(client, Effect::RefreshFleetApps));
                                }
                                Some(Message::FleetGap)
                            }
                            Some("settings.changed") => Some(Message::SettingsChanged),
                            Some("view.open" | "view.patch" | "view.close") => Some(Message::FleetAppFrame(event)),
                            _ => None,
                        }
                    }
                    Some(Signal::Disconnected) => None,
                    None => break,
                },
                signal = session_signals.recv() => match signal {
                    Some(signal) => Some(ingress::message(signal, now_ms())),
                    None => break,
                },
                _ = timer.tick() => Some(Message::Tick(now_ms())),
                message = voice_in.recv() => message.map(Message::Voice),
                _ = features.next(), if !features.is_empty() => None,
                result = reads.next(), if !reads.is_empty() => result.flatten(),
                result = turn_reads.next(), if !turn_reads.is_empty() => {
                    match result {
                        Some(Ok((watch, result))) => {
                            let watch: TurnWatch = watch;
                            watches.get(&watch.session).is_some_and(|(active, _)| active == &watch).then(|| {
                                watches.remove(&watch.session);
                                Message::WatchedResult { watch, result, now_ms: now_ms() }
                            })
                        }
                        _ => None,
                    }
                },
                result = writes.next(), if !writes.is_empty() => result.flatten(),
                request = requests.recv() => match request {
                    Some(Request::Refresh) => { refresh = true; None }
                    Some(Request::Open(id)) => { selected = Some(id); None }
                    Some(Request::Feature(feature, out)) => {
                        features.push(async move { let _ = out.send(feature.run(client).await).await; });
                        None
                    }
                    Some(Request::Voice(effect)) => {
                        let out = voice_out.clone();
                        voice.run(effect, client.clone(), move |message| { let _ = out.send(message); });
                        None
                    }
                    Some(Request::Effect(Effect::WatchTurn(watch))) => {
                        let (stop, registration) = AbortHandle::new_pair();
                        if let Some((_, previous)) = watches.insert(watch.session.clone(), (watch.clone(), stop)) {
                            previous.abort();
                        }
                        turn_reads.push(Abortable::new(watch_turn(client, messages, watch), registration));
                        None
                    }
                    Some(Request::Effect(Effect::StopWatching(watch))) => {
                        if watches.get(&watch.session).is_some_and(|(active, _)| active == &watch)
                            && let Some((_, stop)) = watches.remove(&watch.session)
                        {
                            stop.abort();
                        }
                        None
                    }
                    Some(Request::Effect(Effect::Subscribe(ids))) => {
                        watches.retain(|id, (_, stop)| {
                            let keep = ids.contains_key(id);
                            if !keep { stop.abort(); }
                            keep
                        });
                        if ids.is_empty() { let _ = sub.send(Subscription::Off); }
                        else { let _ = sub.send(Subscription::Sessions(ids)); }
                        None
                    }
                    Some(Request::Effect(effect)) => {
                        let writes_gateway = matches!(effect, Effect::ReleaseSession(_) | Effect::MarkSessionRead(_) | Effect::Session {
                            request: SessionRequest::Submit {..} | SessionRequest::Queue(_) | SessionRequest::Cancel {..} | SessionRequest::CancelCurrent {..} | SessionRequest::CancelDetached | SessionRequest::DrainIdle, ..
                        });
                        if writes_gateway { waiting.push_back(effect); } else { reads.push(execute(client, effect)); }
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
    tokio::select! { () = dispatcher => {}, () = fleet_listener => {}, () = session_listener => {} }
}

async fn watch_turn(
    client: &Client,
    messages: &mpsc::Sender<Message>,
    watch: TurnWatch,
) -> (TurnWatch, Result<Value, events::WaitError>) {
    let mut result = events::wait_for_turn(client, &watch.session, &watch.turn, |raw| {
        let watch = watch.clone();
        async move {
            let _ = messages
                .send(Message::WatchedFrame {
                    watch,
                    raw,
                    now_ms: now_ms(),
                })
                .await;
        }
    })
    .await;
    if watch.direct_submit
        && let Ok(row) = &mut result
    {
        read_terminal_trace(client, &watch.session, &watch.turn, row).await;
    }
    (watch, result)
}

async fn read_terminal_trace(client: &Client, session: &str, id: &str, row: &mut Value) {
    if matches!(
        row["status"].as_str(),
        Some("completed" | "failed" | "cancelled")
    ) && let Ok(trace) = client.state_trace(session, id).await
        && let Some(entries) = trace.get("iterations")
    {
        row["iterations"] = entries.clone();
    }
}

async fn execute(client: &Client, effect: Effect) -> Option<Message> {
    match effect {
        Effect::Subscribe(_) | Effect::WatchTurn(_) | Effect::StopWatching(_) => None,
        Effect::RefreshFleetApps => client
            .global_apps()
            .await
            .ok()
            .map(Message::FleetAppsLoaded),
        Effect::ReadFleetApp { id, held } => {
            let view = read_fleet_app(client, &id, held.as_ref()).await;
            Some(Message::FleetAppRead {
                id,
                view,
                now_ms: now_ms(),
            })
        }
        Effect::ReleaseSession(id) => {
            let _ = client.state_release_session(&id).await;
            None
        }
        Effect::MarkSessionRead(id) => {
            let _ = client.state_mark_session_read(&id).await;
            None
        }
        Effect::Session { id, epoch, request } => {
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

async fn read_or_write(
    client: &Client,
    id: &str,
    request: &SessionRequest,
) -> Result<Value, Error> {
    match request {
        SessionRequest::Repair(base) if base.bootstrap => {
            let (history, live, input) = tokio::join!(
                client.state_transcript(id, 0, 10),
                client.state_views(id, false),
                client.state_views(id, true),
            );
            Ok(
                json!({"history":history?, "live":live.unwrap_or_default(), "input":input.unwrap_or_default()}),
            )
        }
        SessionRequest::Repair(_) => {
            let (ready, history, queue, live, input) = tokio::join!(
                client.state_ready(id),
                client.state_transcript(id, 0, 10),
                client.state_queued_turns(id),
                client.state_views(id, false),
                client.state_views(id, true),
            );
            Ok(
                json!({"ready":ready.unwrap_or_default(), "history":history?, "queue":queue.unwrap_or_default(), "live":live.unwrap_or_default(), "input":input.unwrap_or_default()}),
            )
        }
        SessionRequest::History { offset, limit } => {
            client.state_transcript(id, *offset, *limit).await
        }
        SessionRequest::Submit { row, .. } => client.state_submit(id, &request_body(row)).await,
        SessionRequest::Queue(command) => match command {
            QueueCommand::Delete(turn) => client.state_queue_delete(id, turn).await,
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
            QueueCommand::Enqueue(row) => client.state_submit(id, &request_body(row)).await,
        },
        SessionRequest::Cancel { turn_id, .. } => {
            retry_cancel(|| client.state_cancel(id, turn_id)).await
        }
        SessionRequest::CancelCurrent { owner_key, .. } => {
            retry_cancel(|| client.state_cancel_current(id, owner_key)).await
        }
        SessionRequest::Workspace { .. } => client.session_workspace(id).await,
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
            TurnRead::Trace { .. } => client.state_trace(id, turn_id).await,
            _ => {
                let mut row = client.state_turn(id, turn_id).await?;
                read_terminal_trace(client, id, turn_id, &mut row).await;
                Ok(row)
            }
        },
        SessionRequest::AttachmentWords { turn_id, .. } => {
            client.state_attachment_words(id, turn_id).await
        }
        SessionRequest::View { id: view, .. } => client.state_view(id, view).await,
        SessionRequest::ProviderLimits { provider, .. } => {
            client.state_provider_limits(id, provider).await
        }
        SessionRequest::RefreshModel { .. } => client.state_session_model(id).await,
        SessionRequest::Slashes => client.state_slashes(id).await,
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

async fn read_fleet_app(client: &Client, id: &str, held: Option<&Value>) -> Option<Value> {
    if let Some(held) = held.filter(|held| held["is_summary"] != true) {
        let answer = client
            .app_read(None, id, Some(held["seq"].as_i64().unwrap_or_default()))
            .await
            .ok()?;
        if let Some(patches) = answer["patches"].as_array() {
            if let Ok(view) = crate::live_views::model::caught_up(held, patches) {
                return Some(view);
            }
        } else {
            return answer.get("view").cloned();
        }
    }
    client
        .app_read(None, id, None)
        .await
        .ok()?
        .get("view")
        .cloned()
}
