//! Network effects for the first screen. This module never draws to the TTY.

use crate::state::{
    Effect, Message, QueueCommand, SessionRequest, TurnRead, ingress, request_body,
};
use crate::{
    cli::version,
    voice::{VoiceEffect, VoiceRuntime},
};
use futures::{
    StreamExt,
    stream::{FuturesOrdered, FuturesUnordered},
};
use serde_json::{Value, json};
use std::{
    collections::VecDeque,
    sync::Arc,
    time::{Duration, SystemTime, UNIX_EPOCH},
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
}

pub async fn run(
    target: Target,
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

fn now_ms() -> u64 {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .unwrap_or_default()
        .as_millis() as u64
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
                result = reads.next(), if !reads.is_empty() => result.flatten(),
                result = writes.next(), if !writes.is_empty() => result.flatten(),
                request = requests.recv() => match request {
                    Some(Request::Refresh) => { refresh = true; None }
                    Some(Request::Open(id)) => { selected = Some(id); None }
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
