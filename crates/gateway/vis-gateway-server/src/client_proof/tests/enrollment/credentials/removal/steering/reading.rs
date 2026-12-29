use super::{Client, Desk, Host, Origin, Revocation, Right, revoke, share};
use vis_contract::{content::Block, turns::RequestKind};
use vis_store::{
    FinishTurn, IterationStore, ModelRoute, NewIteration, NewTurn, Routing, TurnStatus, TurnStore,
};
use vis_store_sqlite::{
    SqliteStore,
    ownership::session::{HistoryMessage, TurnActivity},
};

pub(super) fn exercise(
    desk: &mut Desk<'_, Host>,
    owner: &Client<'_, Host>,
    user: &Client<'_, Host>,
    id: &str,
    other: &str,
    store: &SqliteStore,
) {
    let direct = Origin::Direct;
    let subscribe = |desk: &mut Desk<'_, Host>| desk.subscribe_activity(user, id).unwrap();
    let subscription = subscribe(desk);
    let add = |session: &str, question: &str, display_request, request_kind| {
        store
            .turn_create(&NewTurn {
                session_id: session.into(),
                user_request: Some(question.into()),
                display_request,
                request_kind,
                status: Some(TurnStatus::Running),
                ..Default::default()
            })
            .unwrap()
    };
    let turn = add(
        id,
        "folded paste",
        Some("visible prompt".into()),
        RequestKind::User,
    );
    let unrelated = add(other, "different session", None, RequestKind::User);
    let activity = |desk: &mut Desk<'_, Host>, status| {
        assert_eq!(
            desk.read_activity(user, id, &subscription, |item| item.cloned())
                .unwrap(),
            Some(TurnActivity {
                turn_id: turn.clone(),
                status
            }),
        );
    };
    activity(desk, TurnStatus::Running);
    let answer = |answer: Option<String>| HistoryMessage {
        turn_id: turn.clone(),
        question: "visible prompt".into(),
        answer,
    };
    let history = |desk: &mut Desk<'_, Host>, expected| {
        desk.read_history(user, id, |messages| {
            assert_eq!(messages, &[answer(expected)]);
        })
        .unwrap();
    };
    history(desk, None);
    store
        .iteration_append(&NewIteration {
            turn_id: turn.clone(),
            code: "internal tool call".into(),
            thinking: Some("internal reasoning".into()),
            assistant_prose: Some("internal draft".into()),
            llm_routing: Some(Routing {
                actual: Some(ModelRoute {
                    provider: Some("test".into()),
                    model: Some("test".into()),
                }),
                ..Default::default()
            }),
            ..Default::default()
        })
        .unwrap();
    history(desk, None);
    assert!(
        store
            .turn_finish(
                &turn,
                &FinishTurn {
                    status: Some(TurnStatus::Done),
                    content: Some(vec![Block::Prose {
                        id: "model-answer".into(),
                        markdown: "visible answer".into(),
                    }]),
                    ..Default::default()
                }
            )
            .unwrap()
    );
    let hidden = add(id, "internal Council turn", None, RequestKind::Council);
    activity(desk, TurnStatus::Done);
    history(desk, Some("visible answer".into()));
    for id in [unrelated, hidden] {
        assert!(
            store
                .turn_finish(
                    &id,
                    &FinishTurn {
                        status: Some(TurnStatus::Done),
                        ..Default::default()
                    }
                )
                .unwrap()
        );
    }
    assert!(desk.read_history(user, other, |_| panic!()).is_err());
    assert!(
        desk.read_activity(user, other, &subscription, |_| panic!())
            .is_err()
    );
    assert!(desk.subscribe_activity(user, other).is_err());

    revoke(desk, owner, user.target.human, Revocation::Origin(&direct)).unwrap();
    assert!(
        desk.read_activity(user, id, &subscription, |_| panic!())
            .is_err()
    );
    share(desk, owner, user, direct.clone(), &[Right::Send]);
    assert!(desk.read_history(user, id, |_| panic!()).is_err());
    assert!(desk.subscribe_activity(user, id).is_err());
    assert!(
        desk.read_activity(user, id, &subscription, |_| panic!())
            .is_err()
    );
    share(desk, owner, user, direct, &Right::SHARED);
    assert!(
        desk.read_activity(user, id, &subscription, |_| panic!())
            .is_err()
    );
    let refreshed = subscribe(desk);
    assert_eq!(
        desk.read_activity(user, id, &refreshed, |item| item.cloned())
            .unwrap(),
        Some(TurnActivity {
            turn_id: turn,
            status: TurnStatus::Done
        }),
    );
}
