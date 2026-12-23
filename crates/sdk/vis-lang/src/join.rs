use std::{
    future::{Future, poll_fn},
    pin::Pin,
    task::Poll,
};

/// Run futures at the same time and give their results in order.
pub async fn join_all<T>(futures: impl IntoIterator<Item = impl Future<Output = T>>) -> Vec<T> {
    let mut pending: Vec<_> = futures.into_iter().map(Box::pin).map(Some).collect();
    let mut done: Vec<Option<T>> = pending.iter().map(|_| None).collect();
    poll_fn(|cx| {
        for (slot, out) in pending.iter_mut().zip(&mut done) {
            if let Some(future) = slot
                && let Poll::Ready(value) = Pin::new(future).poll(cx)
            {
                *out = Some(value);
                *slot = None;
            }
        }
        if pending.iter().all(Option::is_none) {
            Poll::Ready(())
        } else {
            Poll::Pending
        }
    })
    .await;
    done.into_iter().flatten().collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[tokio::test]
    async fn futures_run_at_the_same_time_and_keep_their_order() {
        // Each side waits for the other, so a sequential run never ends.
        let meet = tokio::sync::Barrier::new(2);
        let runs = join_all([1, 2].map(|id| {
            let meet = &meet;
            async move {
                meet.wait().await;
                id
            }
        }));
        let limit = std::time::Duration::from_secs(5);
        assert_eq!(tokio::time::timeout(limit, runs).await.unwrap(), [1, 2]);
    }
}
