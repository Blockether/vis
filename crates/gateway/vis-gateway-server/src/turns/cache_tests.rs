use super::{Role, driver, project_cache, project_fold_history, prompt, text_message};
use crate::store::folds::{History, Prior};
use vis_engine::{cache, request_health};

fn fixture() -> (driver::CallRequest, Prior, cache::Pending) {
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
    let pending = cache::Pending {
        prior: None,
        turn_position: 2,
        stable_count: 1,
        history_end: 3,
        summaries: Vec::new(),
        base: call.request.clone(),
        standing: cache::Standing {
            block: String::new(),
            baseline: Default::default(),
        },
    };
    let prior = Prior {
        start: 1,
        count: 2,
        history: history.into(),
    };
    (call, prior, pending)
}

#[test]
fn folding_moves_the_history_boundary_without_changing_raw_history() {
    use vis_engine::fold::{FoldSnapshot, Intent};

    let (mut call, prior, pending) = fixture();
    let raw = call.clone();
    let fold = Intent {
        compaction: None,
        issued_turn: 2,
        issued_iteration: Some(1),
        gist: Some("summary".into()),
        scopes: Default::default(),
        turns: [1].into(),
    };
    let folds = FoldSnapshot::new(1, vec![fold.clone()]);
    let projected = project_fold_history(&mut call, Some(&prior), Some(&pending), &folds);
    project_cache(&mut call, Some(&prior), projected);
    let projected = call.cache.as_ref().unwrap();
    assert_eq!(projected.history_end, 2);
    assert_eq!(projected.summaries, [fold]);
    assert!(projected.verify(&call.request.messages).is_some());
    assert!(call.history.is_none());
    assert_eq!(call.request.messages.len(), 3);
    assert_eq!(call.request.messages[2], raw.request.messages[3]);

    let mut unfolded = raw.clone();
    let original = project_fold_history(
        &mut unfolded,
        Some(&prior),
        Some(&pending),
        &FoldSnapshot::default(),
    );
    project_cache(&mut unfolded, Some(&prior), original);
    assert_eq!(unfolded.request.messages, raw.request.messages);
    assert!(unfolded.cache.unwrap().summaries.is_empty());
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
        project_cache(&mut call, Some(&prior), Some(pending));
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
    project_cache(&mut call, Some(&prior), Some(pending.clone()));
    assert!(call.cache.is_some());
    assert!(call.history.is_some());
    call.attempt += 1;
    call.request_mut().messages[1] = text_message(Role::User, "replacement");
    project_cache(&mut call, Some(&prior), Some(pending));
    assert!(call.cache.is_none());
    assert!(call.history.is_none());
}
