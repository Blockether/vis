//! An in-memory host for testing Vis extension handlers and wire exchanges.

#![cfg_attr(
    not(test),
    deny(
        clippy::unwrap_used,
        clippy::expect_used,
        clippy::panic,
        clippy::unreachable,
        clippy::string_slice
    )
)]

use std::{io, time::Duration};

use serde_json::{Value, json};
use tokio::io::{AsyncRead, AsyncWrite, DuplexStream, ReadHalf, WriteHalf};
use vis_extension::{
    Extension,
    frame::{Frame, Reader, Writer},
};

#[derive(Debug)]
pub struct Host<R = ReadHalf<DuplexStream>, W = WriteHalf<DuplexStream>> {
    reader: Reader<R>,
    writer: Writer<W>,
    next_id: u64,
}

/// One exact step in a scripted exchange. Retain the wire ordering when replaying.
#[derive(Debug)]
pub enum Step {
    Send(Frame),
    Expect(Frame),
}

impl<R: AsyncRead + Unpin, W: AsyncWrite + Unpin> Host<R, W> {
    pub fn new(read: R, write: W) -> Self {
        Self {
            reader: Reader::new(read),
            writer: Writer::new(write),
            next_id: 1,
        }
    }

    pub async fn send(&mut self, frame: Frame) -> io::Result<()> {
        self.writer.write(&frame).await?;
        if let Frame::Control(value) = &frame
            && value.get("op").is_some()
            && let Some(id) = value.get("id").and_then(Value::as_u64)
        {
            self.next_id = self.next_id.max(id.saturating_add(1));
        }
        Ok(())
    }

    pub async fn receive(&mut self) -> io::Result<Frame> {
        self.reader
            .read()
            .await?
            .ok_or_else(|| io::Error::from(io::ErrorKind::UnexpectedEof))
    }

    pub async fn replay(&mut self, steps: impl IntoIterator<Item = Step>) -> io::Result<()> {
        for (index, step) in steps.into_iter().enumerate() {
            match step {
                Step::Send(frame) => self.send(frame).await?,
                Step::Expect(wanted) if self.receive().await? != wanted => {
                    return Err(io::Error::other(format!(
                        "Unexpected frame at step {index}."
                    )));
                }
                Step::Expect(_) => {}
            }
        }
        Ok(())
    }

    /// Add the next host request ID to an existing operation envelope.
    pub async fn request(&mut self, mut fields: Value) -> io::Result<u64> {
        let fields = fields
            .as_object_mut()
            .ok_or_else(|| io::Error::other("Expected a request object."))?;
        let id = self.next_id;
        fields.insert("id".into(), json!(id));
        self.send(Frame::Control(Value::Object(std::mem::take(fields))))
            .await?;
        Ok(id)
    }

    pub async fn receive_control(&mut self) -> io::Result<Value> {
        match self.receive().await? {
            Frame::Control(value) => Ok(value),
            Frame::Chunk { .. } => Err(io::Error::other("Expected a control frame.")),
        }
    }

    pub async fn success(&mut self, id: u64) -> io::Result<Value> {
        let Value::Object(mut object) = self.receive_control().await? else {
            return Err(io::Error::other("Expected a reply object."));
        };
        if object.len() == 2
            && object.get("id").and_then(Value::as_u64) == Some(id)
            && let Some(value) = object.remove("value")
        {
            return Ok(value);
        }
        Err(io::Error::other(format!(
            "Expected a success reply for request {id}."
        )))
    }

    pub async fn answer(&mut self, call: &Value, value: Value) -> io::Result<()> {
        self.send(Frame::Control(
            json!({"id": call.get("id"), "value": value}),
        ))
        .await
    }

    /// Reply to `host-exec` without starting a real host process.
    pub async fn answer_host_exec(
        &mut self,
        call: &Value,
        output: &vis_extension::ExecOutput,
    ) -> io::Result<()> {
        let text = |name: &str| call.get(name).and_then(Value::as_str);
        if text("op") != Some("host_call") || text("service") != Some("host-exec") {
            return Err(io::Error::other("Expected a host-exec request."));
        }
        self.answer(call, serde_json::to_value(output)?).await
    }

    pub async fn hello(&mut self) -> io::Result<Value> {
        let id = self
            .request(json!({"op":"hello", "protocol_version":1, "role":"extension", "limits":{}}))
            .await?;
        self.success(id).await
    }

    pub async fn bind(&mut self, declaration: Value) -> io::Result<Value> {
        let id = self.request(json!({"op":"bind", "package_dir":"/work/example", "implementation":"bin/example", "prepared":{}, "declaration": declaration})).await?;
        self.success(id).await
    }

    pub async fn call(&mut self, call: &str, target: &str, arguments: Value) -> io::Result<u64> {
        self.request(json!({"op":"call", "call":call, "kind":"tool", "target":target, "arguments":arguments, "context":{}})).await
    }

    pub async fn cancel(&mut self, call: &str) -> io::Result<()> {
        let id = self.request(json!({"op":"cancel", "call":call})).await?;
        self.success(id).await?;
        Ok(())
    }

    pub async fn stop(&mut self) -> io::Result<()> {
        let id = self.request(json!({"op":"stop"})).await?;
        self.success(id).await?;
        Ok(())
    }
}

/// Run a host script and an SDK worker on the current thread. The test owns the
/// timeout and all assertions; dropping the host closes the fake pipes.
pub async fn with_worker<F, T>(
    extension: Extension,
    timeout: Duration,
    script: F,
) -> Result<T, Box<vis_extension::Error>>
where
    F: AsyncFnOnce(Host) -> T,
{
    let (host, worker) = tokio::io::duplex(8192);
    let (host_read, host_write) = tokio::io::split(host);
    let (worker_read, worker_write) = tokio::io::split(worker);
    let exchange = async {
        let (worker, outcome) = tokio::join!(
            vis_extension::serve_on(extension, worker_read, worker_write),
            script(Host::new(host_read, host_write)),
        );
        worker?;
        Ok(outcome)
    };
    tokio::time::timeout(timeout, exchange)
        .await
        .map_err(|_| vis_extension::Error::Protocol("The fake-host exchange timed out."))?
}
