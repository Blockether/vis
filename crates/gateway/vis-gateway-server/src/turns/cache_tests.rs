use super::{Role, driver, prompt, settle_history, text_message};
use crate::store::folds::{History, Prior};
use vis_engine::{cache, request_health};

fn fixture() -> (driver::CallRequest, Prior) {
    let mut history = History::default();
    history.messages.extend([
        text_message(Role::User, "old request"),
        text_message(Role::Assistant, "old answer"),
    ]);
    history.turns.push((1, 0..2));
    history.estimate.extend(&history.messages);
    history.fingerprints = cache::fingerprints(&history.messages, None).into();
    let mut call = driver::CallRequest {
        run: driver::Run {
            session_id: "s".into(),
            turn_id: "t".into(),
            run_id: "r".into(),
        },
        request: Default::default(),
        reasoning_default: Default::default(),
        standing_context: None,
        route: None,
        iteration: 1,
        attempt: 0,
        extra_body: None,
        turn_features: None,
        cache: None,
        history: None,
    };
    let messages = &mut call.request_mut().messages;
    messages.push(text_message(Role::System, "base"));
    messages.extend_from_slice(&history.messages);
    messages.push(text_message(Role::User, "current"));
    let prior = Prior {
        start: 1,
        count: 2,
        history: history.into(),
    };
    (call, prior)
}

#[test]
fn voice_rules_keep_history_at_its_rendered_offset() {
    let section = prompt::Section {
        tag: "system-prompt",
        content: "base".into(),
        parts: vec![prompt::PromptPart::new("vis", "Base", "base".into())],
    };
    for sections in [&[][..], std::slice::from_ref(&section)] {
        let (mut call, prior) = fixture();
        let messages = &mut call.request_mut().messages;
        assert!(prompt::project_turn_rules(messages, sections, "voice rules").is_some());
        settle_history(&mut call, Some(&prior));
        let history = call.history.as_ref().unwrap();
        assert_eq!(
            request_health::estimate_input_with_history(&call.request, Some(&history.estimate)),
            request_health::estimate_input(&call.request)
        );
        assert_eq!(
            cache::fingerprints(&call.request.messages, history.fingerprints.as_ref()),
            cache::fingerprints(&call.request.messages, None)
        );
    }
}

#[test]
fn a_changed_old_message_drops_the_settled_history() {
    let (mut call, prior) = fixture();
    call.request_mut()
        .messages
        .push(text_message(Role::User, "gist"));
    settle_history(&mut call, Some(&prior));
    assert!(call.history.is_some());
    call.request_mut().messages[1] = text_message(Role::User, "replacement");
    settle_history(&mut call, Some(&prior));
    assert!(call.history.is_none());
}
