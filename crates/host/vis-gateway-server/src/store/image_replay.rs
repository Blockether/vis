//! Select stored pictures for this request. Omitted rows have one session snapshot.
use super::*;
use std::collections::BTreeSet;
use vis_engine::{
    driver::Run,
    fold::{self, Intent, Scope},
};
use vis_providers::canonical::{Content, Message, Part, Role};

const MAX_IMAGES: usize = 16;
const MAX_BASE64_BYTES: usize = 8 * 1024 * 1024;
const MAX_IMAGE_BYTES: i64 = 5 * 1024 * 1024;

#[derive(Default)]
pub(crate) struct ImageReplay {
    images: Vec<(Scope, String, [Part; 2])>,
    pub(super) omitted: Vec<(Scope, Value)>,
    paired: Option<BTreeSet<Scope>>,
}

impl ImageReplay {
    pub(crate) fn references(&self, scopes: &BTreeSet<Scope>) -> Vec<&str> {
        self.images
            .iter()
            .filter(|(s, _, _)| scopes.contains(s))
            .map(|(_, id, _)| id.as_str())
            .chain(
                self.omitted
                    .iter()
                    .filter(|(s, _)| scopes.contains(s))
                    .filter_map(|(_, row)| row["id"].as_str()),
            )
            .take(MAX_IMAGES)
            .collect()
    }

    pub(crate) fn snapshot(&self) -> Value {
        json!({"items": self.omitted.iter().map(|(_, row)| row).collect::<Vec<_>>(),
            "meaning": "Stored images absent from this request. Do not infer their pixels.",
            "recover": "Use show_attachment with an id to show an image again, or read_attachment to read its bytes."})
    }

    #[cfg(test)]
    pub(super) fn parts(&self) -> impl Iterator<Item = &Part> {
        self.images.iter().flat_map(|(_, _, parts)| parts)
    }

    pub(crate) fn project(&mut self, request: &mut vis_engine::driver::CallRequest) {
        if self.images.is_empty() && self.omitted.is_empty() {
            return;
        }
        // Only a result that actually disappeared can hide a picture. Uploads and
        // steps replayed as plain text have no pair in the original projection.
        let present: BTreeSet<_> = request
            .request
            .messages
            .iter()
            .filter_map(|m| {
                let (turn, iteration) = m.parts.result_scope()?;
                Some(Scope { turn, iteration })
            })
            .collect();
        let paired = self.paired.get_or_insert_with(|| present.clone());
        let visible = |s: &Scope| !paired.contains(s) || present.contains(s);
        let mut parts = Vec::new();
        let rows = self
            .omitted
            .iter()
            .filter(|(s, _)| visible(s))
            .map(|(_, row)| {
                let field = |key: &str| row.get(key).and_then(Value::as_str).unwrap_or("?");
                format!(
                    "{} ({}, {}, {})",
                    field("id"),
                    vis_engine::context::inline(field("filename")),
                    field("scope"),
                    field("reason")
                )
            })
            .collect::<Vec<_>>();
        if !rows.is_empty() {
            let text = format!(
                "Images omitted: {}. Do not infer pixels. Use show_attachment or read_attachment by ID.",
                rows.join("; ")
            );
            parts.push(Content::Text { text }.into());
        }
        for (scope, _, pair) in &self.images {
            if visible(scope) {
                parts.extend_from_slice(pair);
            }
        }
        if parts.is_empty() {
            return;
        }
        request
            .request_mut()
            .messages
            .push(Message::new(Role::User, parts));
        request.cache = None;
    }
}

struct Candidate {
    scope: Scope,
    attachment: db::AttachmentMeta,
}

fn ordinal(position: impl TryInto<u64>) -> u64 {
    position.try_into().ok().unwrap_or_default()
}

fn candidates(
    db: &dyn db::Store,
    run: &Run,
    iteration: u64,
    ledger: &[Intent],
) -> db::Result<Vec<Candidate>> {
    let visible = fold::Visibility::new(ledger);
    let rows = db.turn_history(&run.session_id)?;
    let Some(current) = rows.iter().find(|r| r.session_turn_id == run.turn_id) else {
        return Ok(vec![]);
    };
    let turns: Vec<_> = rows
        .iter()
        .filter(|r| {
            r.turn_pos <= current.turn_pos
                && (r.session_turn_id == run.turn_id || r.status != db::TurnStatus::Running)
                && !r.user_request.as_ref().is_some_and(|s| s.starts_with('/'))
        })
        .collect();
    let turn_positions: BTreeMap<_, _> = turns
        .iter()
        .map(|r| {
            (
                r.session_turn_id.as_str(),
                ordinal(r.turn_pos).saturating_add(1),
            )
        })
        .collect();
    let scopes = step_scopes(db, run, iteration, &turns)?;
    let mut result = Vec::new();
    let committed: BTreeSet<_> = scopes.values().copied().collect();
    for row in db.session_attachments_meta(&run.session_id)? {
        let scope = match row.iteration_id {
            Some(id) => scopes.get(&id).copied(),
            None if row.turn_soul_id != run.turn_id => turn_positions
                .get(row.turn_soul_id.as_str())
                .map(|&turn| Scope { turn, iteration: 0 }),
            None => None,
        };
        let Some(scope) = scope else { continue };
        let step = (scope.iteration != 0).then_some(scope);
        if !visible.hidden(scope.turn, step)
            && row.attachment.info.audience != "user"
            && row.attachment.info.media_type.starts_with("image/")
        {
            result.push(Candidate {
                scope,
                attachment: row.attachment,
            });
        }
    }
    reinspections(
        db,
        run,
        iteration,
        &visible,
        &committed,
        &turn_positions,
        &mut result,
    )?;
    result.sort_by(|a, b| {
        b.scope
            .cmp(&a.scope)
            .then(a.attachment.info.position.cmp(&b.attachment.info.position))
    });
    Ok(result)
}

fn step_scopes(
    db: &dyn db::Store,
    run: &Run,
    iteration: u64,
    turns: &[&db::TurnHistory],
) -> db::Result<BTreeMap<String, Scope>> {
    let ids: Vec<_> = turns.iter().map(|r| r.session_turn_id.clone()).collect();
    let mut steps = db.iterations_meta(&ids)?;
    let mut scopes = BTreeMap::new();
    for turn in turns {
        for step in steps.remove(&turn.session_turn_id).unwrap_or_default() {
            if step.status == db::TurnStatus::Running
                || (turn.session_turn_id == run.turn_id && ordinal(step.position) >= iteration)
            {
                continue;
            }
            scopes.insert(
                step.id,
                Scope {
                    turn: ordinal(turn.turn_pos).saturating_add(1),
                    iteration: ordinal(step.position),
                },
            );
        }
    }
    Ok(scopes)
}

fn reinspections(
    db: &dyn db::Store,
    run: &Run,
    iteration: u64,
    visible: &fold::Visibility<'_>,
    committed: &BTreeSet<Scope>,
    turn_positions: &BTreeMap<&str, u64>,
    result: &mut Vec<Candidate>,
) -> db::Result<()> {
    // Explicit reinspection can recover a folded or human-only image. The reinspection
    // itself belongs to a step, so folding that step removes its request too.
    let saved = db.session_latest_ctx(&run.session_id)?.unwrap_or_default();
    if let Some(shown) = saved.get("image_reinspections").and_then(Value::as_object) {
        let all = db.session_attachments_meta(&run.session_id)?;
        for (id, at) in shown {
            let Some(turn) = at["turn_id"]
                .as_str()
                .and_then(|id| turn_positions.get(id))
                .copied()
            else {
                continue;
            };
            let Some(index) = at["iteration"].as_u64() else {
                continue;
            };
            let scope = Scope {
                turn,
                iteration: index,
            };
            if !committed.contains(&scope)
                || (at["turn_id"] == run.turn_id && index >= iteration)
                || visible.hidden(turn, Some(scope))
            {
                continue;
            }
            if let Some(row) = all.iter().find(|r| r.attachment.info.id == *id) {
                result.retain(|c| c.attachment.info.id != *id);
                result.push(Candidate {
                    scope,
                    attachment: row.attachment.clone(),
                });
            }
        }
    }
    Ok(())
}

fn scope_label(scope: Scope) -> String {
    if scope.iteration == 0 {
        format!("t{}", scope.turn)
    } else {
        scope.to_string()
    }
}

fn select(db: &dyn db::Store, candidates: Vec<Candidate>) -> db::Result<ImageReplay> {
    let mut replay = ImageReplay::default();
    let mut used = 0_usize;
    let mut count = 0_usize;
    for Candidate { scope, attachment } in candidates {
        let info = attachment.info;
        let size = usize::try_from(info.size).unwrap_or(usize::MAX);
        let encoded_size = size.saturating_add(2).saturating_div(3).saturating_mul(4);
        let reason = if !attachment.has_bytes || info.storage_uri.is_some() {
            Some("bytes unavailable")
        } else if !(1..=MAX_IMAGE_BYTES).contains(&info.size) {
            Some("image size limit")
        } else if !matches!(
            info.media_type.as_str(),
            "image/png" | "image/jpeg" | "image/gif" | "image/webp"
        ) {
            Some("unsupported image format")
        } else if count >= MAX_IMAGES
            || (count > 0 && used.saturating_add(encoded_size) > MAX_BASE64_BYTES)
        {
            Some("image replay budget")
        } else if let Some(bytes) = db.attachment_bytes(&info.id)? {
            if vis_tools::native::file_image(&bytes) == Some(info.media_type.as_str()) {
                let base64 = vis_codec::base64::base64_encode(&bytes);
                used = used.saturating_add(base64.len());
                count = count.saturating_add(1);
                replay.images.push((
                    scope,
                    info.id.clone(),
                    [
                        Content::Text {
                            text: format!(
                                "Image {} ({}) from {}",
                                info.id,
                                vis_engine::context::inline(
                                    info.filename.as_deref().unwrap_or("image")
                                ),
                                scope_label(scope)
                            ),
                        }
                        .into(),
                        Content::Image {
                            url: format!("data:{};base64,{base64}", info.media_type),
                            detail: None,
                        }
                        .into(),
                    ],
                ));
                None
            } else {
                Some("invalid image bytes")
            }
        } else {
            Some("bytes unavailable")
        };
        if let Some(reason) = reason {
            replay.omitted.push((scope,json!({"id":info.id,"filename":info.filename,"scope":scope_label(scope),"reason":reason})));
        }
    }
    Ok(replay)
}

impl NativeStore {
    pub(crate) fn replay_images(
        &self,
        run: Run,
        iteration: u64,
        ledger: Vec<Intent>,
    ) -> StoreFuture<'_, ImageReplay> {
        self.call(move |w| {
            let replay = select(&*w.db, candidates(&*w.db, &run, iteration, &ledger)?)?;
            let fields =
                serde_json::Map::from_iter([("session_omitted_images".into(), replay.snapshot())]);
            w.db.turn_merge_ctx(&run.turn_id, &run.run_id, fields)?;
            Ok(replay)
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use db::{AttachmentStore, SessionStore, TurnStore};
    const PNG: &str = "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mP8/x8AAusB9Y9kiZsAAAAASUVORK5CYII=";

    fn image(name: &str) -> db::NewAttachment {
        db::NewAttachment {
            filename: Some(name.into()),
            media_type: "image/png".into(),
            base64: Some(PNG.into()),
            audience: Some("both".into()),
            tool_call_id: Some("call".into()),
            ..Default::default()
        }
    }
    fn setup() -> (vis_store_sqlite::SqliteStore, Run) {
        let db = vis_store_sqlite::SqliteStore::memory().unwrap();
        let sid = db
            .session_create(&db::NewSession {
                root: "/pictures".into(),
                ..Default::default()
            })
            .unwrap();
        let turn = db
            .turn_create(&db::NewTurn {
                session_id: sid.clone(),
                ..Default::default()
            })
            .unwrap();
        let run = Run {
            session_id: sid,
            run_id: db.turn_states(&turn).unwrap()[0].state_id.clone(),
            turn_id: turn,
        };
        (db, run)
    }
    fn append(db: &dyn db::Store, run: &Run, images: Vec<db::NewAttachment>) {
        db.iteration_append(&db::NewIteration {
            turn_id: run.turn_id.clone(),
            attachments: images,
            ..Default::default()
        })
        .unwrap();
    }
    fn plan(db: &dyn db::Store, run: &Run, iteration: u64, ledger: &[Intent]) -> ImageReplay {
        select(db, candidates(db, run, iteration, ledger).unwrap()).unwrap()
    }
    fn labels(replay: &ImageReplay) -> Vec<String> {
        replay
            .parts()
            .filter_map(|p| {
                if let Content::Text { text } = &p.content {
                    Some(text.clone())
                } else {
                    None
                }
            })
            .collect()
    }

    #[test]
    fn replays_all_seven_across_steps_and_later_turns_and_folds_remove_them() {
        let (db, run) = setup();
        append(
            &db,
            &run,
            (0..7).map(|i| image(&format!("case-{i}"))).collect(),
        );
        assert_eq!(labels(&plan(&db, &run, 1, &[])).len(), 0);
        assert_eq!(labels(&plan(&db, &run, 2, &[])).len(), 7);
        append(&db, &run, vec![]);
        assert_eq!(labels(&plan(&db, &run, 3, &[])).len(), 7);
        db.turn_finish(
            &run.turn_id,
            &db::FinishTurn {
                status: Some(db::TurnStatus::Done),
                ..Default::default()
            },
        )
        .unwrap();
        let next = db
            .turn_create(&db::NewTurn {
                session_id: run.session_id.clone(),
                ..Default::default()
            })
            .unwrap();
        let run = Run {
            turn_id: next,
            ..run
        };
        assert_eq!(labels(&plan(&db, &run, 1, &[])).len(), 7);
        for (turns, scopes) in [(vec![1], vec![]), (vec![], vec!["t1/i1".into()])] {
            let fold = Intent {
                issued_turn: 2,
                issued_iteration: None,
                turns: turns.into_iter().collect(),
                scopes: scopes.into_iter().collect(),
                gist: Some("pictures reviewed".into()),
            };
            let replay = plan(&db, &run, 1, &[fold]);
            assert!(replay.images.is_empty());
            assert!(replay.omitted.is_empty());
        }
    }

    #[test]
    fn overflow_hides_only_the_removed_steps_images_until_the_next_request() {
        use vis_engine::driver::{CallRequest, Policy};
        use vis_providers::canonical::ToolCall;
        struct Ordinary;
        impl Policy for Ordinary {}
        let (db, run) = setup();
        append(&db, &run, vec![image("old")]);
        append(&db, &run, vec![image("new")]);
        let mut request = CallRequest {
            run: run.clone(),
            iteration: 3,
            route: None,
            attempt: 0,
            request: Default::default(),
            reasoning_default: Value::Null,
            standing_context: None,
            extra_body: None,
            turn_features: None,
            cache: None,
            history: None,
        };
        // Identical call IDs, output and pixels cannot identify the step.
        for iteration in 1..=2 {
            let call = ToolCall {
                id: "same".into(),
                name: "view".into(),
                input: json!({}),
            };
            let mut result = Message::new(
                Role::User,
                vec![
                    Content::ToolResult {
                        id: call.id.clone(),
                        text: "ok".into(),
                        is_error: false,
                    }
                    .into(),
                ],
            );
            result.parts.mark_result_scope(1, iteration);
            request.request_mut().messages.extend([
                Message::new(Role::Assistant, vec![Content::ToolCall(call).into()]),
                result,
            ]);
        }
        let count = |wire: &CallRequest| {
            wire.request
                .messages
                .iter()
                .flat_map(|m| &m.parts)
                .filter(|p| matches!(p.content, Content::Image { .. }))
                .count()
        };
        let mut first = request.clone();
        let mut replay = plan(&db, &run, 3, &[]);
        replay.project(&mut first);
        assert_eq!(count(&first), 2);
        for remaining in [1, 0] {
            let (_, messages) = Ordinary.overflow_projection(&request, 1).unwrap();
            request.request_mut().messages = messages;
            request.attempt += 1;
            let mut retry = request.clone();
            replay.project(&mut retry);
            assert_eq!(count(&retry), remaining);
        }
        assert_eq!(labels(&plan(&db, &run, 4, &[])).len(), 2);
    }

    #[test]
    fn newest_steps_win_and_each_omitted_image_has_one_session_entry() {
        let (db, run) = setup();
        append(
            &db,
            &run,
            (0..10).map(|i| image(&format!("old-{i}"))).collect(),
        );
        append(
            &db,
            &run,
            (0..10).map(|i| image(&format!("new-{i}"))).collect(),
        );
        let mut replay = plan(&db, &run, 3, &[]);
        let names = labels(&replay);
        assert_eq!(names.len(), 16);
        assert!(names[..10].iter().all(|n| n.contains("new-")));
        assert_eq!(replay.omitted.len(), 4);
        let omitted = replay.snapshot();
        assert!(
            omitted["items"]
                .as_array()
                .unwrap()
                .iter()
                .all(|r| r["reason"] == "image replay budget")
        );
        let mut request = vis_engine::driver::CallRequest {
            run: run.clone(),
            iteration: 3,
            route: None,
            attempt: 0,
            request: Default::default(),
            reasoning_default: Value::Null,
            standing_context: None,
            extra_body: None,
            turn_features: None,
            cache: None,
            history: None,
        };
        replay.project(&mut request);
        let text = request
            .request
            .messages
            .iter()
            .flat_map(|m| &m.parts)
            .filter_map(|p| {
                if let Content::Text { text } = &p.content {
                    Some(text.as_str())
                } else {
                    None
                }
            })
            .collect::<Vec<_>>()
            .join("\n");
        assert_eq!(text.matches("Images omitted:").count(), 1);
        assert!(!text.contains("```json"));
        for item in omitted["items"].as_array().unwrap() {
            assert_eq!(text.matches(item["id"].as_str().unwrap()).count(), 1);
        }
        // A subsequent request recomputes the same snapshot; no old note was saved.
        assert_eq!(plan(&db, &run, 3, &[]).snapshot(), omitted);
    }

    #[test]
    fn base64_budget_bounds_payload_and_keeps_the_newest_valid_image() {
        let (db, run) = setup();
        let mut bytes = vis_codec::base64::base64_decode(PNG).unwrap();
        bytes.resize(4 * 1024 * 1024, 0);
        let large = |name| db::NewAttachment {
            base64: Some(vis_codec::base64::base64_encode(&bytes)),
            ..image(name)
        };
        append(&db, &run, vec![large("old")]);
        append(&db, &run, vec![large("new")]);
        let replay = plan(&db, &run, 3, &[]);
        assert_eq!(labels(&replay).len(), 1);
        assert!(labels(&replay)[0].contains("new"));
        assert_eq!(replay.omitted[0].1["filename"], "old");
        assert_eq!(replay.omitted[0].1["reason"], "image replay budget");
    }

    #[test]
    fn previous_user_uploads_replay_but_current_uploads_are_not_duplicated() {
        let (db, run) = setup();
        db.turn_finish(
            &run.turn_id,
            &db::FinishTurn {
                status: Some(db::TurnStatus::Done),
                ..Default::default()
            },
        )
        .unwrap();
        let upload = db
            .turn_create(&db::NewTurn {
                session_id: run.session_id.clone(),
                attachments: vec![image("upload")],
                ..Default::default()
            })
            .unwrap();
        let run = Run {
            turn_id: upload,
            ..run
        };
        assert!(plan(&db, &run, 1, &[]).images.is_empty());
        db.turn_finish(
            &run.turn_id,
            &db::FinishTurn {
                status: Some(db::TurnStatus::Done),
                ..Default::default()
            },
        )
        .unwrap();
        let next = db
            .turn_create(&db::NewTurn {
                session_id: run.session_id.clone(),
                ..Default::default()
            })
            .unwrap();
        let run = Run {
            turn_id: next,
            ..run
        };
        let replay = plan(&db, &run, 1, &[]);
        assert_eq!(labels(&replay).len(), 1);
        assert!(labels(&replay)[0].ends_with("from t2"));
    }

    #[test]
    fn reinspection_restores_a_human_only_or_folded_image_once() {
        let (db, run) = setup();
        append(
            &db,
            &run,
            vec![db::NewAttachment {
                audience: Some("user".into()),
                ..image("hidden")
            }],
        );
        let id = db.session_attachments_meta(&run.session_id).unwrap()[0]
            .attachment
            .info
            .id
            .clone();
        assert!(plan(&db, &run, 2, &[]).images.is_empty());
        append(&db, &run, vec![]);
        let shown = json!({id.clone(): {"turn_id":run.turn_id,"iteration":2}});
        assert!(
            db.turn_merge_ctx(
                &run.turn_id,
                &run.run_id,
                serde_json::Map::from_iter([("image_reinspections".into(), shown)])
            )
            .unwrap()
        );
        let fold = Intent {
            issued_turn: 1,
            issued_iteration: None,
            turns: Default::default(),
            scopes: ["t1/i1".into()].into_iter().collect(),
            gist: Some("folded".into()),
        };
        let replay = plan(&db, &run, 3, std::slice::from_ref(&fold));
        assert_eq!(labels(&replay).len(), 1);
        assert!(labels(&replay)[0].contains(&id));
        assert!(labels(&replay)[0].contains("t1/i2"));
        let fold_both = Intent {
            scopes: ["t1/i1".into(), "t1/i2".into()].into_iter().collect(),
            ..fold
        };
        assert!(plan(&db, &run, 3, &[fold_both]).images.is_empty());
    }
}
