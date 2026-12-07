//! Owned SDK pipe. It shares handlers with HTTP, not sockets or discovery.

use crate::{Options, build_id, release_version, server, store::NativeStore};
use serde_json::{Value, json};
use std::{
    collections::{HashMap, HashSet},
    io::{self, BufRead, Write},
    rc::Rc,
    time::Instant,
};
use tokio::{sync::mpsc, task::JoinSet};
use vis_codec::storage::{base64_decode, base64_encode};
use vis_contract::{
    Found, Method, find,
    routes::{Audience, ResponseKind},
};
use vis_core::{Body, Config, Gateway, Request, ports::Readiness};

const MAX_FRAME: usize = 64 * 1024 * 1024;

pub(crate) async fn serve(options: Options) -> io::Result<()> {
    let db = options.db.clone();
    let (store, ready, worker) = NativeStore::start(db.clone(), options.home.clone())?;
    let config = Config {
        db: Some(db),
        pid: Some(std::process::id()),
        version: Some(release_version().into()),
        build: build_id(),
        ..Config::default()
    };
    let (gateway, events, startup_store) = server::build_gateway(
        config,
        &options,
        store,
        Rc::new(server::NativeClock(Instant::now())),
        true,
        #[cfg(feature = "inference")]
        None,
    )
    .await?;
    ready
        .await
        .map_err(io::Error::other)?
        .map_err(io::Error::other)?;
    startup_store.recover_turns(false).await.map_err(|error| {
        io::Error::other(format!("Cannot reconcile abandoned turns: {error:?}"))
    })?;
    events.recover().await;
    drop(startup_store);
    gateway.set_readiness(Readiness::Ready);
    let result = exchange(&gateway).await;
    let shutdown = gateway.services().turns.shutdown().await;
    drop(gateway);
    drop(events);
    worker
        .join()
        .map_err(|_| io::Error::other("The store worker stopped."))?;
    result.and(
        shutdown.map_err(|error| io::Error::other(format!("Cannot end active turns: {error:?}"))),
    )
}

fn read_frame(read: &mut impl BufRead, max: usize) -> io::Result<Option<Value>> {
    let mut frame = Vec::new();
    loop {
        let chunk = read.fill_buf()?;
        let newline = chunk.iter().position(|&b| b == b'\n');
        let size = newline.unwrap_or(chunk.len());
        if frame.len().saturating_add(size) > max {
            return Err(io::Error::new(
                io::ErrorKind::InvalidData,
                "stdio frame too large",
            ));
        }
        frame.extend_from_slice(chunk.get(..size).unwrap_or_default());
        read.consume(size + usize::from(newline.is_some()));
        if newline.is_some() || size == 0 {
            if frame.is_empty() && newline.is_none() {
                return Ok(None);
            }
            return serde_json::from_slice(&frame)
                .map(Some)
                .map_err(io::Error::other);
        }
    }
}

fn write_frame(frame: &Value) -> io::Result<()> {
    let mut out = io::stdout().lock();
    serde_json::to_writer(&mut out, frame)?;
    out.write_all(b"\n")?;
    out.flush()
}

async fn exchange(gateway: &Rc<Gateway>) -> io::Result<()> {
    let protocol = gateway.protocol();
    write_frame(&json!({"protocol": protocol["protocol"], "multiplex": true}))?;
    let (tx, mut rx) = mpsc::channel(8);
    // The local executor must remain free to finish or cancel a request during a pipe read.
    std::thread::Builder::new()
        .name("vis-stdio".into())
        .spawn(move || {
            let mut input = io::stdin().lock();
            while let Some(frame) = read_frame(&mut input, MAX_FRAME).transpose() {
                let stop = frame.is_err();
                if tx.blocking_send(frame).is_err() || stop {
                    break;
                }
            }
        })?;
    let mut owners = HashSet::new();
    let mut pending = HashMap::<String, tokio::task::AbortHandle>::new();
    let mut tasks = JoinSet::new();
    let result = async {
        loop {
            tokio::select! {
                frame = rx.recv() => {
                    let Some(frame) = frame.transpose()? else { break };
                    if let Some(owner) = owner(&frame) {
                        owners.insert(owner.into());
                    }
                    if let Some(id) = tag(&frame["cancel"]) {
                        if let Some(abort) = pending.remove(&id) {
                            abort.abort();
                        }
                    } else if let Some(id) = tag(&frame["id"]) {
                        if pending.contains_key(&id) {
                            return Err(io::Error::new(io::ErrorKind::InvalidData, "duplicate stdio request ID"));
                        }
                        let engine = gateway.clone();
                        let protocol = protocol.clone();
                        let key = id.clone();
                        let abort = tasks.spawn_local(async move {
                            let mut answer = dispatch(&engine, &protocol, &frame).await;
                            answer["id"] = frame["id"].clone();
                            (id, answer)
                        });
                        pending.insert(key, abort);
                    } else {
                        write_frame(&dispatch(gateway, &protocol, &frame).await)?;
                    }
                }
                finished = tasks.join_next_with_id(), if !tasks.is_empty() => {
                    if let Some(Ok((task, (id, answer)))) = finished
                        && pending.get(&id).is_some_and(|handle| handle.id() == task)
                    {
                        pending.remove(&id);
                        write_frame(&answer)?;
                    }
                }
            }
        }
        Ok(())
    }.await;
    tasks.shutdown().await;
    gateway
        .release_lease_resources(owners.into_iter().collect())
        .await;
    result
}

fn tag(value: &Value) -> Option<String> {
    (!value.is_null() && value.as_bool() != Some(false)).then(|| value.to_string())
}

fn owner(frame: &Value) -> Option<&str> {
    frame["headers"]["x-vis-client-id"].as_str()
}

async fn dispatch(gateway: &Gateway, protocol: &Value, frame: &Value) -> Value {
    let Some(request) = request(protocol, frame) else {
        return json!({"status":400,"headers":{},"content":""});
    };
    let answer = gateway.handle(request).await;
    let bytes = match answer.body {
        Body::Empty => Vec::new(),
        Body::Bytes(bytes) => bytes,
        Body::Stream(_) => return json!({"status":400,"headers":{},"content":""}),
    };
    let headers: serde_json::Map<String, Value> = answer
        .headers
        .iter()
        .map(|(key, value)| (key.to_owned(), value.into()))
        .collect();
    json!({"status": answer.status, "headers": headers, "content": base64_encode(&bytes)})
}

fn request(protocol: &Value, frame: &Value) -> Option<Request> {
    let path = frame["route"].as_str()?;
    let method = Method::parse(&frame["method"].as_str()?.to_ascii_uppercase())?;
    let Found::Route(route, _) = find(method, path) else {
        return None;
    };
    if route.audience != Audience::Sdk || route.response == ResponseKind::Sse || path.contains('?')
    {
        return None;
    }
    let raw = ((method == Method::Post && path == "/v1/events")
        || route.request_schema == Some("client_call_result"))
    .then(|| frame["body_json"].as_str())
    .flatten();
    let json = raw.is_some() || frame.get("body").is_some();
    let bytes = if let Some(content) = frame["content"].as_str() {
        base64_decode(content)?
    } else if let Some(raw) = raw {
        raw.as_bytes().to_vec()
    } else if let Some(body) = frame.get("body") {
        serde_json::to_vec(body).ok()?
    } else {
        Vec::new()
    };
    let mut request = Request::new(method.as_str(), path).owned_stdio();
    request.raw_query = frame["query"].as_str().map(str::to_owned);
    request.peer.loopback = true;
    for (name, value) in [
        ("x-vis-protocol", "protocol"),
        ("x-vis-min-gateway-protocol", "min_gateway"),
    ] {
        request.headers.insert(name, protocol[value].to_string());
    }
    if let Some(owner) = owner(frame) {
        request.headers.insert("x-vis-client-id", owner);
    }
    request.headers.insert(
        "content-type",
        if json {
            "application/json"
        } else {
            "application/octet-stream"
        },
    );
    request
        .headers
        .insert("content-length", bytes.len().to_string());
    Some(request.with_body(bytes))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn bounds_frames_without_reading_the_next_one() {
        let mut bytes = &b"{}\n{\"id\":1}\n"[..];
        assert_eq!(read_frame(&mut bytes, 2).unwrap(), Some(json!({})));
        assert_eq!(
            read_frame(&mut bytes, 2).unwrap_err().kind(),
            io::ErrorKind::InvalidData
        );
        let mut bytes = &b"{}"[..];
        assert_eq!(read_frame(&mut bytes, 2).unwrap(), Some(json!({})));
        assert_eq!(read_frame(&mut bytes, 2).unwrap(), None);
    }

    #[test]
    fn only_sdk_routes_and_protocol_headers_cross_the_pipe() {
        let protocol = json!({"protocol":23,"min_gateway":22});
        for path in ["/healthz", "/v1/events", "/v1/sessions?limit=1"] {
            assert!(request(&protocol, &json!({"route":path,"method":"GET"})).is_none());
        }
        let frame = json!({"route":"/v1/sessions","method":"get","query":"limit=1",
            "headers":{"authorization":"Bearer not-forwarded","x-vis-client-id":"owner","x-vis-protocol":"1"}});
        let request = request(&protocol, &frame).unwrap();
        assert_eq!(request.query_str("limit").as_deref(), Some("1"));
        assert_eq!(request.headers.get("x-vis-protocol"), Some("23"));
        assert_eq!(request.headers.get("x-vis-client-id"), Some("owner"));
        assert_eq!(request.headers.get("authorization"), None);
    }
}
