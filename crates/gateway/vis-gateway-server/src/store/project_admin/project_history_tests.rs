use super::{NativeStore, Requests, SharedMessage};
use crate::store::tests::Shadow;
use vis_contract::content::Block;
use vis_store::{
    FinishTurn, ModelRoute, NewIteration, NewProject, NewSession, NewTurn, Routing, TurnStatus,
};

#[tokio::test]
async fn project_history_excludes_space_turns_before_limiting_without_hiding_owner_transcript() {
    let home = Shadow::new();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    store
        .call(|w| {
            let mut requests = Requests(w);
            let db = requests.db();
            let project = db.project_create(&NewProject {
                name: "Project".into(),
                ..Default::default()
            })?;
            let session = db.session_create(&NewSession {
                root: "/project-history-fixture".into(),
                ..Default::default()
            })?;
            db.session_set_project(&session, Some(&project.id))?;
            let save = |question: &str, answer: &str, from_space| {
                let turn = db.turn_create(&NewTurn {
                    session_id: session.clone(),
                    user_request: Some(question.into()),
                    from_space,
                    request_kind: vis_contract::turns::RequestKind::User,
                    ..Default::default()
                })?;
                db.iteration_append(&NewIteration {
                    turn_id: turn.clone(),
                    code: "pass".into(),
                    llm_routing: Some(Routing {
                        actual: Some(ModelRoute {
                            provider: Some("fixture".into()),
                            model: Some("fixture-model".into()),
                        }),
                        ..Default::default()
                    }),
                    ..Default::default()
                })?;
                db.turn_finish(
                    &turn,
                    &FinishTurn {
                        status: Some(TurnStatus::Done),
                        iteration_count: Some(1),
                        content: Some(vec![Block::Prose {
                            id: "model-answer".into(),
                            markdown: answer.into(),
                        }]),
                        ..Default::default()
                    },
                )?;
                Ok::<_, vis_store::Error>(turn)
            };
            let ordinary = save("Ordinary question", "Ordinary answer", false)?;
            let shared = save("Space question", "Unpublished result", true)?;
            for _ in 1..20 {
                save("Another Space question", "Another unpublished result", true)?;
            }
            let transcript = db.session_turn(&session, &shared)?.unwrap();
            assert_eq!(transcript.user_request.as_deref(), Some("Space question"));
            assert_eq!(
                vis_store::final_answer(&shared, &transcript.content),
                Some("Unpublished result")
            );
            let history = requests.project_history(&project.id, &session)?;
            assert_eq!(
                history,
                [SharedMessage {
                    turn_id: ordinary,
                    question: "Ordinary question".into(),
                    answer: Some("Ordinary answer".into()),
                }]
            );
            Ok(())
        })
        .await
        .unwrap();
    drop(store);
    worker.join().unwrap();
}
