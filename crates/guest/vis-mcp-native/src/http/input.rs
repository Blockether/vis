//! Route a server's input request to the active caller, not to the connection.

use super::super::unsolicited;
use super::*;
use vis_core::mcp::CallInput;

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

    pub(super) fn deliver(&self, endpoint: &str, frame: &Value) -> bool {
        if !is_input(frame) {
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

fn is_input(frame: &Value) -> bool {
    frame["jsonrpc"] == "2.0"
        && frame["method"] == "elicitation/create"
        && (frame["id"].is_string() || frame["id"].is_number())
}

impl HttpRpc {
    pub(super) async fn answer_inputs(
        &self,
        inbox: &Inbox,
        input: &dyn CallInput,
    ) -> Result<Value, ApiError> {
        loop {
            let (endpoint, mut reply) = inbox.next().await;
            let mut answer = input
                .form(std::mem::take(&mut reply["params"]))
                .await
                .unwrap_or_else(|_| json!({"action":"cancel"}));
            if !matches!(
                answer["action"].as_str(),
                Some("accept" | "decline" | "cancel")
            ) {
                answer = json!({"action":"cancel"});
            }
            self.reply_to_server(
                &endpoint,
                json!({"jsonrpc":"2.0","id":reply["id"],"result":answer}),
            )
            .await?;
        }
    }

    pub(super) async fn incoming(
        &self,
        endpoint: &str,
        frame: Value,
        inbox: Option<&Inbox>,
    ) -> Result<(), ApiError> {
        if let Some(reply) = unsolicited(&frame) {
            if is_input(&frame) && inbox.is_some_and(|inbox| inbox.send(endpoint, &frame)) {
                return Ok(());
            }
            self.reply_to_server(endpoint, reply).await?;
        }
        Ok(())
    }
}
