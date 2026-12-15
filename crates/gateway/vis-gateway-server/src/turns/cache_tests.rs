use super::{Role, driver, project_cache, prompt, text_message};
use crate::store::folds::{History, Prior};
use vis_engine::{cache, request_health};

fn fixture() -> (driver::CallRequest, Prior, cache::Pending) {
    let mut history = History::default();
    history
        .messages
        .push(text_message(Role::User, "old request"));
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
    let pending = cache::Pending {
        prior: None,
        turn_position: 2,
        stable_count: 1,
        history_end: 2,
        base: call.request.clone(),
        standing: cache::Standing {
            block: String::new(),
            baseline: Default::default(),
        },
    };
    let prior = Prior {
        start: 1,
        count: 1,
        history: history.into(),
    };
    (call, prior, pending)
}

#[test]
fn goal_rules_keep_history_at_its_rendered_offset() {
    let section = prompt::Section {
        tag: "system-prompt",
        content: "base".into(),
        parts: vec![prompt::PromptPart::new("vis", "Base", "base".into())],
    };
    for sections in [&[][..], std::slice::from_ref(&section)] {
        let (mut call, prior, pending) = fixture();
        prompt::project_turn_rules(&mut call.request_mut().messages, sections, "goal rules")
            .unwrap();
        project_cache(&mut call, Some(&prior), Some(&pending));
        assert!(call.cache.is_none());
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
fn suffix_changes_keep_history_but_same_length_retry_replacement_drops_both() {
    let (mut call, prior, pending) = fixture();
    call.request_mut()
        .messages
        .push(text_message(Role::User, "gist"));
    project_cache(&mut call, Some(&prior), Some(&pending));
    assert!(call.cache.is_some());
    assert!(call.history.is_some());
    call.attempt += 1;
    call.request_mut().messages[1] = text_message(Role::User, "replacement");
    project_cache(&mut call, Some(&prior), Some(&pending));
    assert!(call.cache.is_none());
    assert!(call.history.is_none());
}
