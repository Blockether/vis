//! The heap requests for the messages of a long turn.

use serde_json::json;
use vis_contract::event::StepTextField;
use vis_engine::{
    cache::{Checkpoint, Namespace, Target, fingerprint},
    step_view::StepViews,
};
use vis_llm_providers::canonical::{Content, FinishReason, Message, Role, Route, ToolCall};
use vis_testkit::heap::{Counting, used};

#[global_allocator]
static HEAP: Counting = Counting;

const STEPS: usize = 500;

fn route() -> Route {
    Route {
        provider: "openai".into(),
        model: "gpt".into(),
    }
}

/// The rules, a question and the steps that follow it.
fn talk() -> Vec<Message> {
    let text = |text: &str| Content::Text { text: text.into() }.into();
    let mut out = vec![
        Message::new(Role::System, vec![text("Rules.")]),
        Message::new(Role::User, vec![text("Do it.")]),
    ];
    for step in 0..STEPS {
        let id = format!("call_{step}");
        let call = ToolCall {
            id: id.clone(),
            name: "py3".into(),
            input: json!({"code": "print(1)\n".repeat(100)}),
        };
        let mut reply = Message::new(
            Role::Assistant,
            vec![text("I look."), Content::ToolCall(call).into()],
        );
        reply.origin = Some(route());
        reply.finish = Some(FinishReason::ToolCalls);
        let result = Content::ToolResult {
            id,
            text: "1\n".repeat(500),
            is_error: false,
        };
        out.extend([reply, Message::new(Role::User, vec![result.into()])]);
    }
    out
}

fn sent(messages: Vec<Message>) -> Checkpoint {
    Checkpoint {
        route: route(),
        context: Namespace::from_material("route", "tools"),
        at_ms: 5,
        messages,
        ends: Vec::new(),
    }
}

/// Each step saves its request. A copy of the messages there costs more than the text.
#[test]
fn a_saved_request_copies_no_message() {
    let sent = sent(talk());
    let (_, heap) = used(|| serde_json::to_string(&sent).unwrap());
    assert!(heap.requests <= 20, "{heap:?}");
}

/// Each new turn compares the whole history with the last request.
#[test]
fn a_resumed_request_shares_the_text_of_its_messages() {
    let sent = sent(talk());
    let history = talk();
    let target = Target {
        route: &sent.route,
        context: &sent.context,
        now_ms: 6,
    };
    let (resumed, heap) = used(|| sent.resume(target, &history).unwrap());
    assert_eq!(resumed.kept, history.len());
    assert!(heap.requests <= 2 * STEPS + 30, "{heap:?}");
}

/// The first request after a start measures each message of the history.
#[test]
fn a_fingerprint_keeps_no_text() {
    let messages = talk();
    let (_, heap) = used(|| messages.iter().map(fingerprint).count());
    assert!(heap.requests <= 3 * messages.len(), "{heap:?}");
}

/// A long answer arrives in thousands of pieces. A copy of the text for each piece takes
/// seconds of the processor.
#[test]
fn a_piece_of_a_streamed_text_does_not_copy_the_text_before_it() {
    let mut steps = StepViews::new("turn".into(), &[]);
    steps.open(1, 0, Vec::new());
    let ((), heap) = used(|| {
        for _ in 0..1000 {
            steps.append(StepTextField::Thinking, "a word ").unwrap();
        }
    });
    let step = steps.current().unwrap();
    assert_eq!(step.text(StepTextField::Thinking).len(), 7000);
    assert!(heap.bytes <= 50_000, "{heap:?}");
}
