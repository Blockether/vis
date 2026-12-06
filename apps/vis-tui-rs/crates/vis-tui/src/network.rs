//! Network effects for the first screen. This module never draws to the TTY.

use crate::state::{
    Effect, Message, QueueCommand, SessionRequest, TurnRead, ingress, request_body,
};
use crate::{
    cli::{Launch, version},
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
    OpenCreated(String),
    Effect(Effect),
    Voice(VoiceEffect),
    Feature(Feature, mpsc::Sender<FeatureReply>),
}

pub enum Feature {
    Navigation(vis_tui_wire::navigator::Query, navigator::Reply),
    BrowserCatalog,
    Mutate(vis_tui_wire::navigator::Mutation),
    Settings(settings::Effect, Option<String>),
    Models(String),
    CreateSession,
    SelectModel(String, Option<settings::provider::ModelPick>),
    Activity {
        sid: String,
        id: String,
        after: u64,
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
    InspectArtifacts {
        sid: String,
        request_id: u64,
    },
    OpenArtifact {
        sid: String,
        row: media::artifact_inspector::Row,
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
    Settings(Result<settings::runtime::Reply, String>),
    Models(String, Vec<settings::provider::ModelEntry>),
    Created(Result<Value, Error>),
    Mutated(vis_tui_wire::navigator::Mutation, Result<Value, String>),
    Written(Result<Value, String>),
    Activity {
        sid: String,
        id: String,
        after: u64,
        revision: Option<u64>,
        page: Result<Value, String>,
    },
    TaskLog(Result<Value, String>),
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
    Media(Option<media::MediaMsg>),
}

impl Feature {
    async fn run(self, client: &Client, launch: &Launch) -> FeatureReply {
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
            Self::Settings(effect, session) => FeatureReply::Settings(
                settings::runtime::run(client, &vis_tui_wire::target::vis_home(), session, effect)
                    .await
                    .map_err(error),
            ),
            Self::Models(sid) => {
                let entries = settings::runtime::session_model_entries(client, &sid).await;
                FeatureReply::Models(sid, entries)
            }
            Self::CreateSession => {
                let root = std::env::current_dir().ok();
                let id = create_key();
                let body = create_body(launch, root.as_deref(), &id);
                FeatureReply::Created(
                    client
                        .create_session_with_launch(&body)
                        .await
                        .and_then(|session| {
                            serde_json::to_value(session).map_err(|_| Error::Decode)
                        }),
                )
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
            Self::CancelTask { sid, id } => {
                FeatureReply::Written(client.state_cancel_task(&sid, &id).await.map_err(error))
            }
            Self::TaskLog { sid, id } => {
                FeatureReply::TaskLog(client.state_task_log(&sid, &id).await.map_err(error))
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
                let downloads = crate::shell::paths::saved_artifacts_dir();
                let result = media::open_artifact(client, &sid, &row, downloads).await;
                FeatureReply::ArtifactOpened { sid, result }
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
    startup: Startup,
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

fn create_body(launch: &Launch, root: Option<&std::path::Path>, key: &str) -> Value {
    let mut body = json!({"channel":"tui", "idempotency_key":key});
    if let Some(root) = root {
        body["root"] = json!(root);
    }
    if let Some(id) = &launch.runtime_id {
        body["runtime_id"] = json!(id);
    }
    if let Some(sources) = &launch.sources {
        body["sources"] = json!(sources);
    }
    if let Some(extensions) = &launch.extensions {
        body["extensions"] = json!(extensions);
    }
    if let Some(tools) = &launch.tools {
        body["tools"] = json!(tools);
    }
    body
}

async fn open_session(
    client: &Client,
    id: &str,
    tools: &mut Option<Vec<String>>,
) -> Result<Message, Error> {
    let (session, data) = client.session_detail(id).await?;
    if let Some(tools) = tools.take()
        && let Err(error) = client.set_saved_session_tools(&session.id, &tools).await
    {
        return Ok(Message::LaunchError(format!("--tools: {error}")));
    }
    Ok(Message::OpenedAt {
        session,
        cursor: data["resume"]["cursor"].as_i64().unwrap_or_default(),
        data,
        now_ms: now_ms(),
    })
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
    let (_fleet, fleet_feed) = watch::channel(Subscription::Fleet);
    let (sub, session_feed) = watch::channel(Subscription::Off);
    let (fleet_events, mut fleet_signals) = mpsc::channel(32);
    let (session_events, mut session_signals) = mpsc::channel(32);
    let fleet_listener = events::run(client, fleet_feed, fleet_events);
    let session_listener = events::run(client, session_feed, session_events);
    let dispatcher = async {
        let voice = VoiceRuntime::default();
        let (voice_out, mut voice_in) = mpsc::unbounded_channel();
        let mut selected: Option<(String, bool)> = None;
        let mut refresh = true;
        let mut launch = startup.launch;
        let mut tools = launch.open_tools.take();
        let mut initial = Some((startup.open, startup.recent));
        let launch = &launch;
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
            if let Some((id, created)) = selected.take() {
                let result = if created {
                    open_session(client, &id, &mut None).await
                } else {
                    open_session(client, &id, &mut tools).await
                };
                let event = result.unwrap_or_else(|error| Message::GatewayError(error.to_string()));
                if messages.send(event).await.is_err() {
                    break;
                }
            }
            if writes.is_empty()
                && let Some(effect) = waiting.pop_front()
            {
                writes.push_back(execute(client, effect));
            }
            let message = tokio::select! {
                signal = fleet_signals.recv() => match signal {
                    Some(Signal::Connected) => { refresh = true; None }
                    Some(Signal::Event(event)) => { refresh |= ingress::refresh_fleet(&event); None }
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
                    Some(Request::Open(id)) => { selected = Some((id, false)); None }
                    Some(Request::OpenCreated(id)) => { selected = Some((id, true)); None }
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
                        if ids.is_empty() { let _ = sub.send(Subscription::Off); }
                        else { let _ = sub.send(Subscription::Sessions(ids)); }
                        None
                    }
                    Some(Request::Effect(effect)) => {
                        let writes_gateway = matches!(effect, Effect::ReleaseSession(_) | Effect::MarkSessionRead(_) | Effect::Session {
                            request: SessionRequest::Submit {..} | SessionRequest::Queue(_) | SessionRequest::Cancel {..}, ..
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
        SessionRequest::Cancel { turn_id, .. } => client.state_cancel(id, turn_id).await,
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
        SessionRequest::RefreshModel { .. } => client.state_session_model(id).await,
        SessionRequest::Slashes => client.state_slashes(id).await,
    }
}

#[cfg(test)]
mod launch_tests {
    use super::*;

    #[test]
    fn session_create_body_matches_reference_launch_keys() {
        // chat/create-session* and client/create-session!: absent options are absent
        // on the wire, and explicit empty lists must not turn into absent keys.
        let root = std::path::Path::new("/work/sample");
        let key = "tui:fixture";
        assert_eq!(
            create_body(&Launch::default(), Some(root), key),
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
            create_body(&launch, Some(root), key),
            json!({
                "channel":"tui", "root":"/work/sample", "idempotency_key":"tui:fixture",
                "runtime_id":"babashka", "sources":[], "extensions":["clj"], "tools":["-clj.format"]
            })
        );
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
