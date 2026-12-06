//! The gateway's event ingestion and resume logic live here. The rest of the
//! client does not depend on the stream endpoint or its cursor rules.

mod activity;
mod blocking;

pub use blocking::{WaitError, wait_for_turn};

use crate::{Client, Error, model::SSE_FRAME_MAX_BYTES};
use reqwest::{Method, StatusCode};
use serde_json::Value;
use std::{collections::BTreeMap, time::Duration};
use tokio::{
    sync::{mpsc, watch},
    time::{sleep, timeout},
};

const IDLE_WAIT: Duration = Duration::from_secs(60);
const OPEN_WAIT: Duration = Duration::from_secs(30);

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub enum Subscription {
    #[default]
    Off,
    Fleet,
    /// A map of session IDs to their initial cursors.
    Sessions(BTreeMap<String, i64>),
}

#[derive(Clone, Debug, PartialEq)]
pub enum Signal {
    Connected,
    Disconnected,
    Event(Value),
}

/// Keep one active feed. Replace the subscription through `subscriptions` and
/// drop either channel to stop the reader. A new connection resumes after the
/// last event added to the output channel, independently for each session.
pub async fn run(
    client: &Client,
    mut subscriptions: watch::Receiver<Subscription>,
    out: mpsc::Sender<Signal>,
) {
    let mut cursors = BTreeMap::new();
    let mut attempt = 0;
    loop {
        let subscription = subscriptions.borrow_and_update().clone();
        match &subscription {
            Subscription::Sessions(requested) => {
                cursors.retain(|id, _| requested.contains_key(id));
                for (id, seq) in requested {
                    cursors.entry(id.clone()).or_insert(*seq);
                }
            }
            _ => cursors.clear(),
        }
        if matches!(subscription, Subscription::Off)
            || matches!(subscription, Subscription::Sessions(_) if cursors.is_empty())
        {
            tokio::select! {
                changed = subscriptions.changed() => if changed.is_err() { return; },
                () = out.closed() => return,
            }
            continue;
        }
        tokio::select! {
            result = one_feed(client, &subscription, &mut cursors, &out) => {
                if matches!(result, Ok(Stop::OutputClosed)) { return; }
            }
            () = changed_set(&mut subscriptions, &subscription) => {
                if subscriptions.has_changed().is_err() { return; }
                attempt = 0;
                continue;
            }
            () = out.closed() => return,
        }
        if out.send(Signal::Disconnected).await.is_err() {
            return;
        }
        tokio::select! {
            () = sleep(reconnect_delay(attempt)) => attempt = u32::min(19, attempt + 1),
            changed = subscriptions.changed() => {
                if changed.is_err() { return; }
                attempt = 0;
            }
            () = out.closed() => return,
        }
    }
}

async fn changed_set(receiver: &mut watch::Receiver<Subscription>, running: &Subscription) {
    while receiver.changed().await.is_ok() {
        let requested = receiver.borrow_and_update();
        let same = match (&*requested, running) {
            (Subscription::Sessions(a), Subscription::Sessions(b)) => a.keys().eq(b.keys()),
            (a, b) => a == b,
        };
        if !same {
            break;
        }
    }
}

fn reconnect_delay(attempt: u32) -> Duration {
    Duration::from_millis(u64::from(attempt.saturating_add(1).min(20)) * 250)
}

enum Stop {
    Dropped,
    OutputClosed,
}

async fn one_feed(
    client: &Client,
    subscription: &Subscription,
    cursors: &mut BTreeMap<String, i64>,
    out: &mpsc::Sender<Signal>,
) -> Result<Stop, Error> {
    let session_ids = (!matches!(subscription, Subscription::Fleet)).then(|| {
        cursors
            .iter()
            .map(|(id, seq)| format!("{id}:{seq}"))
            .collect::<Vec<_>>()
            .join(",")
    });
    let Some(mut response) = open(client, session_ids.as_deref()).await? else {
        return Ok(Stop::Dropped);
    };
    if out.send(Signal::Connected).await.is_err() {
        return Ok(Stop::OutputClosed);
    }
    let fleet = matches!(subscription, Subscription::Fleet);
    let mut frames = Frames::default();
    let mut receipts = activity::Receipts::default();
    while let Ok(Ok(Some(chunk))) = timeout(IDLE_WAIT, response.chunk()).await {
        for byte in chunk {
            let Some(mut event) = frames.push(byte) else {
                continue;
            };
            receipts.decode(&mut event);
            let id = event["session_id"].as_str().map(str::to_owned);
            let cursor = id.as_ref().and_then(|id| cursors.get_mut(id));
            if let Some(cursor) = cursor {
                let next = next_cursor(*cursor, &mut event);
                if out.send(Signal::Event(event)).await.is_err() {
                    return Ok(Stop::OutputClosed);
                }
                *cursor = next;
            } else if fleet && out.send(Signal::Event(event)).await.is_err() {
                return Ok(Stop::OutputClosed);
            }
        }
    }
    Ok(Stop::Dropped)
}

async fn open(client: &Client, sids: Option<&str>) -> Result<Option<reqwest::Response>, Error> {
    client.ensure_lease().await?;
    let req = client
        .request(Method::GET, "/v1/events")
        .header("Accept", "text/event-stream")
        .query(&[("app_patches", "elided"), ("app_opens", "summary")]);
    let req = match sids {
        Some(sids) => req.query(&[("sids", sids)]),
        None => req.query(&[("scope", "fleet")]),
    };
    let Ok(result) = timeout(OPEN_WAIT, client.raw(req)).await else {
        return Ok(None);
    };
    let response = result?;
    Ok((response.status() == StatusCode::OK).then_some(response))
}

fn next_cursor(current: i64, event: &mut Value) -> i64 {
    let reset = event["type"] == "subscription.ready"
        || event["type"] == "event.elided"
            && (event["event_type"] == "subscription.ready"
                || event["reason"] == "replay_unavailable");
    if reset && let Some(next) = event["cursor"].as_i64() {
        if next < current {
            event["is_repair"] = Value::Bool(true);
        }
        return next;
    }
    current.max(event["seq"].as_i64().unwrap_or(current))
}

/// Keep partial UTF-8 bytes between chunks. Drop invalid/oversize events and
/// require a blank line before dispatch, just as the reference reader does.
#[derive(Default)]
pub(crate) struct Frames {
    line: Vec<u8>,
    data: Vec<u8>,
    skip: bool,
    after_cr: bool,
}

impl Frames {
    pub(crate) fn push(&mut self, byte: u8) -> Option<Value> {
        let after_cr = std::mem::replace(&mut self.after_cr, byte == b'\r');
        if after_cr && byte == b'\n' {
            return None;
        }
        if !matches!(byte, b'\n' | b'\r') {
            if self.line.len() <= SSE_FRAME_MAX_BYTES {
                self.line.push(byte);
            }
            return None;
        }
        let mut event = None;
        if self.line.iter().all(u8::is_ascii_whitespace) {
            if !self.skip && !self.data.is_empty() {
                event = serde_json::from_slice::<Value>(&self.data)
                    .ok()
                    .filter(Value::is_object);
            }
            self.data.clear();
            self.skip = false;
        } else if let Some(data) = self.line.strip_prefix(b"data:") {
            let data = data.strip_prefix(b" ").unwrap_or(data);
            if self.data.len() + usize::from(!self.data.is_empty()) + data.len()
                > SSE_FRAME_MAX_BYTES
            {
                self.skip = true;
            }
            if !self.skip {
                if !self.data.is_empty() {
                    self.data.push(b'\n');
                }
                self.data.extend_from_slice(data);
            }
        }
        self.line.clear();
        event
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn parses_comments_mixed_newlines_and_multiline_json() {
        let mut parser = Frames::default();
        let bytes = ": ping\r\nid: 7\rdata:{\"word\":\r\ndata: \"café\"}\n \r\n\ndata: {\"discard\": true}\n";
        let messages: Vec<_> = bytes.bytes().filter_map(|b| parser.push(b)).collect();
        assert_eq!(messages, [serde_json::json!({"word":"café"})]);
    }

    #[test]
    fn cursor_is_monotone_except_an_explicit_rewind() {
        let mut event = serde_json::json!({"type":"turn.completed", "seq":6});
        assert_eq!(next_cursor(7, &mut event), 7);
        let mut event = serde_json::json!({"type":"event.elided", "reason":"replay_unavailable", "cursor":4, "seq":10});
        assert_eq!(next_cursor(7, &mut event), 4);
        assert_eq!(event["is_repair"], true);
        assert_eq!(reconnect_delay(0), Duration::from_millis(250));
        assert_eq!(reconnect_delay(25), Duration::from_secs(5));
    }
}

#[cfg(test)]
mod subscription_tests {
    use super::*;

    #[tokio::test]
    async fn an_initial_cursor_change_does_not_replace_a_live_session_subscription() {
        let sessions = |id: &str, seq| Subscription::Sessions([(id.to_owned(), seq)].into());
        let running = sessions("s", 1);
        let (control, mut subscriptions) = watch::channel(running.clone());
        control.send(sessions("s", 10)).unwrap();
        assert!(
            timeout(
                Duration::from_millis(10),
                changed_set(&mut subscriptions, &running)
            )
            .await
            .is_err()
        );
        control.send(sessions("other", 0)).unwrap();
        assert!(
            timeout(
                Duration::from_secs(1),
                changed_set(&mut subscriptions, &running)
            )
            .await
            .is_ok()
        );
    }
}
