use serde_json::Value;
use std::{
    future::{Future, poll_fn},
    pin::pin,
    task::Poll,
};
use vis_llm_providers::{
    ports::{HttpPort, HttpRequest, HttpResponse, PortError, TimerPort},
    sse::MAX_EVENT_BYTES,
};

pub(crate) async fn before<T>(
    timer: &dyn TimerPort,
    timeout: u64,
    future: impl Future<Output = T>,
) -> Result<T, ()> {
    if timeout == 0 {
        return Ok(future.await);
    }
    let mut time = timer.sleep_ms(timeout);
    let mut work = pin!(future);
    poll_fn(|cx| {
        if let Poll::Ready(result) = work.as_mut().poll(cx) {
            return Poll::Ready(Ok(result));
        }
        if time.as_mut().poll(cx).is_ready() {
            return Poll::Ready(Err(()));
        }
        Poll::Pending
    })
    .await
}

/// The same abort path runs on timeout, early terminal and drop.
pub(crate) struct Body(pub HttpResponse);
impl Drop for Body {
    fn drop(&mut self) {
        self.0.abort.abort();
    }
}
impl Body {
    pub(crate) async fn next(&mut self) -> Option<Result<Vec<u8>, PortError>> {
        poll_fn(|cx| self.0.chunks.as_mut().poll_chunk(cx)).await
    }

    pub(crate) async fn bytes(&mut self) -> Result<Vec<u8>, PortError> {
        let mut bytes = Vec::new();
        while let Some(chunk) = self.next().await {
            let chunk = chunk?;
            if bytes.len().saturating_add(chunk.len()) > MAX_EVENT_BYTES {
                return Err(PortError::LimitExceeded);
            }
            bytes.extend_from_slice(&chunk);
        }
        Ok(bytes)
    }
}

pub async fn json_request(
    http: &dyn HttpPort,
    timer: &dyn TimerPort,
    timeout: u64,
    request: HttpRequest,
) -> Result<(u16, Value), PortError> {
    before(timer, timeout, async {
        let mut body = Body(http.send(request).await?);
        let status = body.0.status;
        let bytes = body.bytes().await?;
        let value = match serde_json::from_slice(&bytes) {
            Ok(value) => value,
            Err(_) if !(200..300).contains(&status) => Value::Null,
            Err(_) => return Err(PortError::Transport),
        };
        Ok((status, value))
    })
    .await
    .map_err(|()| PortError::Transport)?
}
