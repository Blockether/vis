//! Route a server's input request to the active caller, not to the connection.

use super::super::{features, unsolicited};
use super::*;
use vis_gateway_core::mcp::CallInput;

#[derive(Default)]
pub(super) struct Inbox {
    messages: RefCell<VecDeque<(String, Value)>>,
    wake: RefCell<Option<Waker>>,
}

impl Inbox {
    pub(super) fn send(&self, endpoint: &str, frame: &Value) -> bool {
        let mut messages = self.messages.borrow_mut();
        if messages.len() == 16 {
            return false;
        }
        messages.push_back((endpoint.into(), frame.clone()));
        drop(messages);
        if let Some(waker) = self.wake.borrow_mut().take() {
            waker.wake();
        }
        true
    }

    async fn next(&self) -> (String, Value) {
        poll_fn(|cx| {
            if let Some(message) = self.messages.borrow_mut().pop_front() {
                return Poll::Ready(message);
            }
            *self.wake.borrow_mut() = Some(cx.waker().clone());
            Poll::Pending
        })
        .await
    }
}

#[derive(Default)]
pub(super) struct Active(RefCell<Vec<std::rc::Weak<Inbox>>>);

impl Active {
    pub(super) fn register(&self, inbox: &Rc<Inbox>) {
        let mut callers = self.0.borrow_mut();
        callers.retain(|entry| entry.strong_count() > 0);
        callers.push(Rc::downgrade(inbox));
    }

    pub(super) fn deliver(&self, endpoint: &str, frame: &Value, features: &Features) -> bool {
        if !features.person_input(frame) {
            return false;
        }
        let mut callers = self.0.borrow_mut();
        callers.retain(|entry| entry.strong_count() > 0);
        callers.len() == 1
            && callers
                .first()
                .and_then(std::rc::Weak::upgrade)
                .is_some_and(|inbox| inbox.send(endpoint, frame))
    }
}

impl HttpRpc {
    pub(super) async fn answer_inputs(
        &self,
        inbox: &Inbox,
        input: &dyn CallInput,
    ) -> Result<Value, ApiError> {
        loop {
            let (endpoint, request) = inbox.next().await;
            let reply = features::answer(input, request).await;
            self.reply_to_server(&endpoint, reply).await?;
        }
    }

    pub(super) async fn incoming(
        &self,
        endpoint: &str,
        frame: Value,
        inbox: Option<&Inbox>,
    ) -> Result<(), ApiError> {
        if let Some(reply) = unsolicited(&frame, &self.features) {
            if self.features.person_input(&frame)
                && inbox.is_some_and(|inbox| inbox.send(endpoint, &frame))
            {
                return Ok(());
            }
            self.reply_to_server(endpoint, reply).await?;
        }
        Ok(())
    }
}
