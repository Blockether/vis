//! Serve an extension on a thread of the host process, over in-memory pipes.

use std::{
    cell::Cell,
    io::{self, Write as _},
    pin::Pin,
    sync::mpsc,
    task::{Context, Poll},
    thread,
};

use tokio::{
    io::{AsyncRead, AsyncWrite, ReadBuf},
    runtime::Builder,
    sync::mpsc as async_mpsc,
};

use crate::{Extension, peer::serve_on};

thread_local! {
    static CONTAINED: Cell<bool> = const { Cell::new(false) };
}

/// True on a thread of `serve_local`. A panic there ends one call or one worker,
/// so the host's panic hook must not stop the process.
pub fn is_contained() -> bool {
    CONTAINED.get()
}

/// The host's end of a worker on a thread: it writes requests and reads replies.
#[derive(Debug)]
pub struct Local {
    pub input: Input,
    pub output: Output,
}

/// Start `make` on a new thread named `name` and serve it there. `make` runs
/// on that thread, so it can set thread state before the first request. The
/// worker stops when the host closes its input.
///
/// # Errors
/// The thread cannot be started.
pub fn serve_local(
    name: &str,
    make: impl FnOnce() -> Extension + Send + 'static,
) -> io::Result<Local> {
    let (input, requests) = async_mpsc::unbounded_channel();
    let (replies, output) = mpsc::channel();
    let label = name.to_owned();
    thread::Builder::new()
        .name(name.to_owned())
        .spawn(move || {
            CONTAINED.set(true);
            let Ok(runtime) = Builder::new_current_thread().enable_time().build() else {
                return;
            };
            let reader = Requests {
                queue: requests,
                chunk: Vec::new(),
                at: 0,
            };
            let result = runtime.block_on(serve_on(make(), reader, Replies(replies)));
            if let Err(error) = result {
                // No one is left to tell when standard error is closed too.
                writeln!(io::stderr(), "{label}: {error}").unwrap_or_default();
            }
            runtime.shutdown_background();
        })?;
    Ok(Local {
        input: Input(input),
        output: Output {
            queue: output,
            chunk: Vec::new(),
            at: 0,
        },
    })
}

/// Requests from the host to the worker.
#[derive(Debug)]
pub struct Input(async_mpsc::UnboundedSender<Vec<u8>>);

impl io::Write for Input {
    fn write(&mut self, bytes: &[u8]) -> io::Result<usize> {
        self.0
            .send(bytes.to_vec())
            .map_err(|_| io::Error::from(io::ErrorKind::BrokenPipe))?;
        Ok(bytes.len())
    }

    fn flush(&mut self) -> io::Result<()> {
        Ok(())
    }
}

/// Replies from the worker to the host.
#[derive(Debug)]
pub struct Output {
    queue: mpsc::Receiver<Vec<u8>>,
    chunk: Vec<u8>,
    at: usize,
}

impl io::Read for Output {
    fn read(&mut self, buffer: &mut [u8]) -> io::Result<usize> {
        while self.at >= self.chunk.len() {
            let Ok(chunk) = self.queue.recv() else {
                return Ok(0);
            };
            self.chunk = chunk;
            self.at = 0;
        }
        let rest = self.chunk.get(self.at..).unwrap_or_default();
        let count = rest.len().min(buffer.len());
        buffer
            .get_mut(..count)
            .unwrap_or_default()
            .copy_from_slice(rest.get(..count).unwrap_or_default());
        self.at = self.at.saturating_add(count);
        Ok(count)
    }
}

struct Requests {
    queue: async_mpsc::UnboundedReceiver<Vec<u8>>,
    chunk: Vec<u8>,
    at: usize,
}

impl AsyncRead for Requests {
    fn poll_read(
        mut self: Pin<&mut Self>,
        cx: &mut Context<'_>,
        buffer: &mut ReadBuf<'_>,
    ) -> Poll<io::Result<()>> {
        while self.at >= self.chunk.len() {
            match self.queue.poll_recv(cx) {
                Poll::Ready(Some(chunk)) => {
                    self.chunk = chunk;
                    self.at = 0;
                }
                Poll::Ready(None) => return Poll::Ready(Ok(())),
                Poll::Pending => return Poll::Pending,
            }
        }
        let rest = self.chunk.get(self.at..).unwrap_or_default();
        let count = rest.len().min(buffer.remaining());
        buffer.put_slice(rest.get(..count).unwrap_or_default());
        self.at = self.at.saturating_add(count);
        Poll::Ready(Ok(()))
    }
}

struct Replies(mpsc::Sender<Vec<u8>>);

impl AsyncWrite for Replies {
    fn poll_write(
        self: Pin<&mut Self>,
        _: &mut Context<'_>,
        bytes: &[u8],
    ) -> Poll<io::Result<usize>> {
        Poll::Ready(
            self.0
                .send(bytes.to_vec())
                .map(|()| bytes.len())
                .map_err(|_| io::Error::from(io::ErrorKind::BrokenPipe)),
        )
    }

    fn poll_flush(self: Pin<&mut Self>, _: &mut Context<'_>) -> Poll<io::Result<()>> {
        Poll::Ready(Ok(()))
    }

    fn poll_shutdown(self: Pin<&mut Self>, _: &mut Context<'_>) -> Poll<io::Result<()>> {
        Poll::Ready(Ok(()))
    }
}
