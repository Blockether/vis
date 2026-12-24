//! Route a server's input request to the active caller, not to the connection.

use super::super::{features, unsolicited};
use super::*;
use vis_gateway_core::mcp::CallInput;

#[derive(Default)]
pub(super) struct Inbox(Lock<Mail>);

#[derive(Default)]
struct Mail {
    messages: VecDeque<(String, Message)>,
    reader: Option<Waker>,
}

impl Inbox {
    pub(super) fn send(&self, endpoint: &str, message: &Message) -> bool {
        let mut mail = self.0.lock();
        if mail.messages.len() == 16 {
            return false;
        }
        mail.messages.push_back((endpoint.into(), message.clone()));
        let reader = mail.reader.take();
        drop(mail);
        if let Some(reader) = reader {
            reader.wake();
        }
        true
    }

    async fn next(&self) -> (String, Message) {
        poll_fn(|cx| {
            let mut mail = self.0.lock();
            if let Some(message) = mail.messages.pop_front() {
                return Poll::Ready(message);
            }
            mail.reader = Some(cx.waker().clone());
            Poll::Pending
        })
        .await
    }
}

#[derive(Default)]
pub(super) struct Active(Lock<Vec<std::sync::Weak<Inbox>>>);

impl Active {
    pub(super) fn register(&self, inbox: &Arc<Inbox>) {
        let mut callers = self.0.lock();
        callers.retain(|entry| entry.strong_count() > 0);
        callers.push(Arc::downgrade(inbox));
    }

    pub(super) fn deliver(&self, endpoint: &str, message: &Message, features: &Features) -> bool {
        if !features.person_input(message) {
            return false;
        }
        let mut callers = self.0.lock();
        callers.retain(|entry| entry.strong_count() > 0);
        let only = match callers.as_slice() {
            [caller] => caller.upgrade(),
            _ => None,
        };
        drop(callers);
        only.is_some_and(|inbox| inbox.send(endpoint, message))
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
        message: Message,
        inbox: Option<&Inbox>,
    ) -> Result<(), ApiError> {
        if let Some(reply) = unsolicited(&message, &self.features) {
            if self.features.person_input(&message)
                && inbox.is_some_and(|inbox| inbox.send(endpoint, &message))
            {
                return Ok(());
            }
            self.reply_to_server(endpoint, reply).await?;
        }
        Ok(())
    }
}
