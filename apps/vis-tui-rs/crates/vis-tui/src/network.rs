//! Network effects for the first screen. This module never draws to the TTY.

use crate::{cli::version, state::Message};
use std::time::Duration;
use tokio::{
    sync::{mpsc, oneshot, watch},
    time::timeout,
};
use vis_tui_wire::{
    Client, Target,
    events::{self, Signal, Subscription},
};

pub enum Request {
    Refresh,
    Open(String),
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
    let message = match client.session(id).await {
        Ok(session) => Message::Opened(session),
        Err(error) => Message::GatewayError(error.to_string()),
    };
    messages.send(message).await.is_ok()
}

async fn serve(
    client: &Client,
    open: Option<String>,
    recent: bool,
    messages: &mpsc::Sender<Message>,
    requests: &mut mpsc::Receiver<Request>,
) {
    let (sub, feed) = watch::channel(Subscription::Fleet);
    let (events, mut signals) = mpsc::channel(32);
    let listener = events::run(client, feed, events);
    let requests = async {
        let mut selected = open;
        let mut refresh = true;
        let mut recent = recent;
        while !messages.is_closed() {
            if refresh {
                let message = match client.sessions(20, None).await {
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
            // A launch flag opens the first session only; a refresh does not open it again.
            if let Some(id) = selected.take()
                && !open_session(client, &id, messages).await
            {
                break;
            }
            tokio::select! {
                signal = signals.recv() => match signal {
                    Some(Signal::Connected) => refresh = true,
                    Some(Signal::Event(event)) => refresh = matches!(event["type"].as_str(), Some("session.status" | "session.title_updated" | "session.created")),
                    Some(Signal::Disconnected) => {},
                    None => break,
                },
                request = requests.recv() => match request {
                    Some(Request::Refresh) => refresh = true,
                    Some(Request::Open(id)) => selected = Some(id),
                    None => break,
                },
            }
        }
    };
    tokio::select! { () = requests => {}, () = listener => {} }
    drop(sub);
}
