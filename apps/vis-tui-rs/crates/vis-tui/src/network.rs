//! Network effects for the first screen. This module never draws to the TTY.

use crate::state::{
    Effect, Message, QueueCommand, SessionRequest, TurnRead, ingress, request_body,
};
use crate::{
    cli::version,
    clock::{now_ms, wall_ms},
    live_views, media, navigator, settings,
    voice::{VoiceEffect, VoiceRuntime},
};
use futures::{
    StreamExt,
    stream::{FuturesOrdered, FuturesUnordered},
};
use serde_json::{Value, json};
use std::{
    collections::VecDeque,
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
    Palette(crate::shell::palette_action::Request),
    Mutate(vis_tui_wire::navigator::Mutation),
    Settings(settings::Effect, Option<String>),
    Models(String),
    TeamEnabled(String),
    PickFiles {
        sid: String,
        root: std::path::PathBuf,
    },
    AttachFiles(crate::shell::attachment_keys::Selection),
    AttachmentIndex(String),
    OpenArtifact {
        sid: String,
        row: media::artifact_inspector::Row,
    },
    LoadSavedPicture(media::saved_picture::Request),
    OpenSessionImage(std::path::PathBuf),
    OpenSavedImage {
        source: vis_tui_wire::Attachment,
        filename: String,
    },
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
    CreateScopedSession(navigator::session::Create),
    PickSidebarProject {
        project: String,
        root: String,
    },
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
    ExportActivity {
        sid: String,
        id: String,
        revision: Option<u64>,
    },
    CancelTask {
        sid: String,
        id: String,
    },
    TaskLog {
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
    OpenTarget(String),
    OpenMedia {
        node: Value,
        before: bool,
    },
    Media(media::Effect),
}

pub enum FeatureReply {
    Navigation(navigator::Reply, Result<Value, String>),
    BrowserCatalog(Result<Value, String>),
    Palette(crate::shell::palette_action::Reply),
    Settings(Result<settings::runtime::Reply, String>),
    Models(String, Vec<settings::provider::ModelEntry>),
    AttachmentIndex(String, Result<Vec<Value>, String>),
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
    Keybinding {
        sid: String,
        label: String,
        result: Result<Value, String>,
    },
    Created(Result<Value, Error>),
    SidebarProject {
        project: String,
        root: String,
        result: Result<Option<String>, String>,
    },
    Mutated(vis_tui_wire::navigator::Mutation, Result<Value, String>),
    Written(Result<Value, String>),
    Activity {
        sid: String,
        id: String,
        after: u64,
        revision: Option<u64>,
        query: Option<String>,
        page: Result<Value, String>,
    },
    TaskLog(Result<Value, String>),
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
    Media(Option<media::MediaMsg>),
}

impl Feature {
    async fn run(self, client: &Client) -> FeatureReply {
        let error = |e: Error| e.to_string();
        match self {
            Self::Navigation(query, reply) => {
                FeatureReply::Navigation(reply, client.navigator_query(&query).await.map_err(error))
            }
            Self::Palette(request) => FeatureReply::Palette(request.run(client).await),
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
            Self::Settings(effect, session) => FeatureReply::Settings(
                settings::runtime::run(client, &vis_tui_wire::target::vis_home(), session, effect)
                    .await
                    .map_err(error),
            ),
            Self::ModelKey { sid, key } => {
                let result = key.run(client, &sid).await.map_err(error);
                FeatureReply::ModelKey { sid, result }
            }
            Self::PickFiles { sid, root } => {
                let result = crate::shell::attachment_keys::load(client, &sid, root).await;
                FeatureReply::FilePicker { sid, result }
            }
            Self::OpenArtifact { sid, row } => {
                let result = match media::materialize_artifact(client, &sid, &row, None).await {
                    Ok(path) => media::external_opener::open_local(&path, false)
                        .await
                        .map(|_| Value::Null)
                        .map_err(|_| "Cannot open the artifact.".into()),
                    Err(_) => Err("Cannot read the artifact.".into()),
                };
                FeatureReply::Written(result)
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
            Self::AttachmentIndex(sid) => {
                let result = client.session_artifacts(&sid).await.map_err(error);
                FeatureReply::AttachmentIndex(sid, result)
            }
            Self::AttachFiles(selection) => {
                let sid = selection.sid.clone();
                let result = selection.admit().await;
                FeatureReply::FilesAttached { sid, result }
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
            Self::CreateScopedSession(options) => FeatureReply::Created(options.run(client).await),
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
            Self::CreateGroupAndMove { mutation, sessions } => {
                let result = navigator::session::create_and_move(client, &mutation, sessions).await;
                FeatureReply::Mutated(mutation, result.map_err(error))
            }
            Self::CreateSession => {
                let request = serde_json::from_value(
                    json!({"channel":"tui", "root":std::env::current_dir().ok(), "idempotency_key":format!("tui:{}-{}", std::process::id(), wall_ms())}),
                );
                let created = match request {
                    Ok(request) => client.create_session(&request).await.and_then(|session| {
                        serde_json::to_value(session).map_err(|_| Error::Decode)
                    }),
                    Err(_) => Err(Error::Decode),
                };
                FeatureReply::Created(created)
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
            Self::ExportActivity { sid, id, revision } => {
                use vis_tui_wire::ActivityExport;
                FeatureReply::ActivityExport(match client.state_activity_export(&sid, &id, revision).await {
                    Ok(ActivityExport::Complete(text)) if !text.trim().is_empty() => Ok(text),
                    Ok(ActivityExport::Changed) => Err("Activity changed while copying — show it again from the first operation, then copy".into()),
                    _ => Err("Could not copy the whole Activity history — press copy again to retry".into()),
                })
            }
            Self::CancelTask { sid, id } => {
                FeatureReply::Written(client.state_cancel_task(&sid, &id).await.map_err(error))
            }
            Self::TaskLog { sid, id } => {
                FeatureReply::TaskLog(client.state_task_log(&sid, &id).await.map_err(error))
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
                    FeatureReply::Written(
                        client
                            .state_view_action(&sid, &id, &body)
                            .await
                            .map_err(error),
                    )
                }
                live_views::Effect::Answer { id, answer } => {
                    let body = match answer {
                        live_views::form::Answer::Submit(values) => {
                            json!({"action":"submit", "values":values})
                        }
                        live_views::form::Answer::Cancel => json!({"action":"cancel"}),
                    };
                    // Do not surface a gateway error that could echo input values.
                    FeatureReply::Written(
                        client
                            .state_view_action(&sid, &id, &body)
                            .await
                            .map_err(|_| "The gateway did not accept the form answer.".into()),
                    )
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
            Self::OpenTarget(url) => {
                let cwd = std::env::current_dir().unwrap_or_default();
                FeatureReply::Written(
                    media::external_opener::open(&cwd, &url, false)
                        .await
                        .map(|_| Value::Null)
                        .map_err(|_| "Cannot open the target.".into()),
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
        Ok((session, data)) => Message::OpenedAt {
            session,
            cursor: data["resume"]["cursor"].as_i64().unwrap_or_default(),
            data,
            now_ms: now_ms(),
        },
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
                    Some(Signal::Connected) => { refresh = true; None }
                    Some(Signal::Event(event)) => {
                        refresh |= ingress::refresh_fleet(&event);
                        (event["type"] == "settings.changed").then_some(Message::SettingsChanged)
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
                    Some(Request::Effect(Effect::Subscribe(ids))) => {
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

async fn execute(client: &Client, effect: Effect) -> Option<Message> {
    match effect {
        Effect::Subscribe(_) => None,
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
                if matches!(
                    row["status"].as_str(),
                    Some("completed" | "failed" | "cancelled")
                ) && let Ok(trace) = client.state_trace(id, turn_id).await
                {
                    row["iterations"] = trace["iterations"].clone();
                }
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
        SessionRequest::RefreshModel { .. } => {
            crate::shell::model_keys::refresh_model(client, id).await
        }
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
            result => return result,
        }
    }
    send().await
}
