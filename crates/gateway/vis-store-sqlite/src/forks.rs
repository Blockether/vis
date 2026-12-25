use crate::{
    Error, Result, SqliteStore, blob_text, new_id, now_ms, one, payload, rows,
    sessions::latest_state,
    turns::{CHAIN, latest_turn},
};
use rusqlite::{Connection, params, params_from_iter, types::Value as SqlValue};
use serde_json::Value;
use std::collections::BTreeMap;
use vis_store::{PriorOutcome, SessionStateId, TurnStateId, TurnStatus};

/// The DDL owns the copy columns. Override only identity and lifecycle fields.
fn copy(
    db: &Connection,
    table: &'static str,
    fields: &str,
    old: &str,
    changes: &[(&str, SqlValue)],
) -> Result<()> {
    let mut statement = db.prepare_cached(&format!("SELECT {fields} FROM {table} WHERE id=?1"))?;
    let columns = statement
        .column_names()
        .map(str::to_owned)
        .collect::<Vec<_>>();
    let marks = vec!["?"; columns.len()].join(",");
    let values = statement.query_row([old], |row| {
        columns
            .iter()
            .enumerate()
            .map(|(i, name)| {
                changes
                    .iter()
                    .find(|(col, _)| col == name)
                    .map_or_else(|| row.get::<_, SqlValue>(i), |(_, value)| Ok(value.clone()))
            })
            .collect::<rusqlite::Result<Vec<_>>>()
    })?;
    db.execute(
        &format!(
            "INSERT INTO {table}({}) VALUES ({marks})",
            columns.join(",")
        ),
        params_from_iter(values),
    )?;
    Ok(())
}

fn iteration_copy_fields(db: &Connection) -> Result<String> {
    let statement = db.prepare_cached("SELECT * FROM session_turn_iteration LIMIT 0")?;
    Ok(statement
        .column_names()
        .filter(|name| !crate::sql::RETIRED_ITERATION_FIELDS.contains(name))
        .collect::<Vec<_>>()
        .join(","))
}

#[derive(Default)]
struct ForkIds {
    attachments: BTreeMap<String, String>,
}

struct CopiedRun<'a> {
    old_turn: &'a str,
    old_state: &'a TurnStateId,
    turn: &'a str,
    state: &'a TurnStateId,
}

impl CopiedRun<'_> {
    fn iteration(&self, scope: &Value) -> Option<u64> {
        if scope.get("turn_id")? != self.old_turn
            || scope.get("state_id")? != self.old_state.as_str()
        {
            return None;
        }
        scope.get("iteration")?.as_u64()
    }

    fn scope(&self, iteration: u64) -> Value {
        serde_json::json!({"turn_id":self.turn,"state_id":self.state,"iteration":iteration})
    }

    fn remap_scope(&self, scope: &Value, outcomes: &BTreeMap<u64, bool>) -> Option<Value> {
        let iteration = self.iteration(scope)?;
        let previous = scope
            .get("previous")
            .and_then(|prior| self.iteration(prior))
            .filter(|position| outcomes.get(position) == Some(&true))
            .map(|position| self.scope(position));
        // A missing iteration is still pending. A failed one cannot show an image.
        if outcomes.get(&iteration) == Some(&false) {
            return previous;
        }
        let mut mapped = self.scope(iteration);
        if let Some(previous) = previous {
            mapped.as_object_mut()?.insert("previous".into(), previous);
        }
        Some(mapped)
    }

    fn reinspections(&self, db: &Connection, ids: &ForkIds, text: &str) -> Result<SqlValue> {
        let Value::Object(shown) = payload::json(text)? else {
            return Err(Error::Invalid("Image reinspections must be an object."));
        };
        let outcomes = rows(
            db,
            "SELECT position,status='done' FROM session_turn_iteration WHERE session_turn_state_id=?1",
            [self.old_state.as_str()],
            |r| Ok((r.get::<_, u64>(0)?, r.get::<_, bool>(1)?)),
        )?
        .into_iter()
        .collect::<BTreeMap<_, _>>();
        let mut copied = serde_json::Map::new();
        for (id, scope) in shown {
            let Some(attachment) = ids.attachments.get(&id) else {
                continue;
            };
            if let Some(mapped) = self.remap_scope(&scope, &outcomes) {
                copied.insert(attachment.clone(), mapped);
            }
        }
        if copied.is_empty() {
            return Ok(SqlValue::Null);
        }
        Ok(payload::pack(&Value::Object(copied))?.into())
    }

    // Only folds and pressure inherit across retries. Image deltas belong to one run.
    fn turn_facts(&self, db: &Connection, ids: &ForkIds) -> Result<Vec<(&'static str, SqlValue)>> {
        let mut statement = db.prepare_cached(
            "SELECT fold_revision,pressure_measurement,pressure_stale,
                    CASE WHEN id=?2 THEN image_reinspections END AS shown
             FROM session_turn_state WHERE session_turn_soul_id=?1 ORDER BY version DESC",
        )?;
        let mut attempts = statement.query([self.old_turn, self.old_state.as_str()])?;
        let mut facts = vec![
            ("fold_revision", SqlValue::Null),
            ("pressure_measurement", SqlValue::Null),
            ("pressure_stale", SqlValue::Null),
        ];
        let mut shown = SqlValue::Null;
        while let Some(row) = attempts.next()? {
            for (field, value) in facts
                .iter_mut()
                .filter(|(_, value)| value == &SqlValue::Null)
            {
                *value = row.get(*field)?;
            }
            if let Some(text) = row.get::<_, Option<String>>("shown")? {
                shown = self.reinspections(db, ids, &text)?;
            }
        }
        facts.push(("image_reinspections", shown));
        Ok(facts)
    }
}

fn copy_turn(
    db: &Connection,
    old: &str,
    new_state: &SessionStateId,
    position: i64,
    now: i64,
    ids: &mut ForkIds,
) -> Result<String> {
    let id = new_id(db)?;
    let state = TurnStateId::new(new_id(db)?);
    let old_state = latest_turn(db, old)?.ok_or(Error::Invalid("Missing source turn"))?;
    db.execute("INSERT INTO session_turn_council_entry(session_turn_soul_id,position,council_entry_id)
        SELECT ?2,position,council_entry_id FROM session_turn_council_entry WHERE session_turn_soul_id=?1",params![old,id])?;
    db.execute("INSERT INTO session_turn_soul(id,session_state_id,position,user_request,request_kind,council_entry_id,created_at,display_request,checkpoint_pruned)
        SELECT ?2,?3,?4,user_request,request_kind,council_entry_id,min(created_at,?5-1),display_request,checkpoint_pruned FROM session_turn_soul WHERE id=?1",params![old,id,new_state.as_str(),position,now])?;
    let source = rows(
        db,
        "SELECT id FROM session_turn_iteration WHERE session_turn_state_id=?1 ORDER BY id",
        [old_state.as_str()],
        |r| r.get::<_, String>(0),
    )?;
    // The gallery sorts by iteration ID within a turn. Keep the order when
    // assigning the fresh IDs, independently of the transcript step order.
    let mut copies = source
        .iter()
        .map(|_| new_id(db))
        .collect::<Result<Vec<_>>>()?;
    copies.sort_unstable();
    let iterations: BTreeMap<_, _> = source.into_iter().zip(copies).collect();
    let mut attachments = BTreeMap::new();
    for (from, owner) in rows(
        db,
        "SELECT id,session_turn_iteration_id FROM session_attachment WHERE session_turn_soul_id=?1",
        [old],
        |r| Ok((r.get::<_, String>(0)?, r.get::<_, Option<String>>(1)?)),
    )? {
        if owner
            .as_ref()
            .is_none_or(|key| iterations.contains_key(key))
        {
            let to = new_id(db)?;
            ids.attachments.insert(from.clone(), to.clone());
            attachments.insert(from, (to, owner));
        }
    }
    let run = CopiedRun {
        old_turn: old,
        old_state: &old_state,
        turn: &id,
        state: &state,
    };
    let mut state_changes = run.turn_facts(db, ids)?;
    state_changes.extend([
        ("id", state.as_str().to_owned().into()),
        ("session_turn_soul_id", id.clone().into()),
        ("version", 0.into()),
        ("forked_from_session_turn_state_id", SqlValue::Null),
        // The insert trigger fills these keys for states with facts.
        ("fact_branch", SqlValue::Null),
        ("fact_position", SqlValue::Null),
    ]);
    if one(
        db,
        "SELECT 1 FROM session_turn_state WHERE id=?1 AND status='running'",
        [old_state.as_str()],
        |r| r.get::<_, i64>(0),
    )?
    .is_some()
    {
        let old_content = one(
            db,
            "SELECT content_json FROM session_turn_state WHERE id=?1",
            [old_state.as_str()],
            |r| blob_text(r, "content_json"),
        )?
        .flatten();
        let mut content = old_content
            .as_deref()
            .map(serde_json::from_str::<Vec<Value>>)
            .transpose()?
            .unwrap_or_default();
        content.push(serde_json::json!({"id":format!("{id}:forked"),"type":"notice","code":"turn_forked","message":"Forked from this point."}));
        state_changes.extend([
            ("status", TurnStatus::Interrupted.as_str().to_owned().into()),
            (
                "prior_outcome",
                PriorOutcome::Cancelled.as_str().to_owned().into(),
            ),
            ("content_json", serde_json::to_string(&content)?.into()),
        ]);
    }
    copy(
        db,
        "session_turn_state",
        "*",
        old_state.as_str(),
        &state_changes,
    )?;
    db.execute(
        "INSERT INTO session_fold_event(state_id,removed,added,result_count)
         SELECT ?2,e.removed,e.added,e.result_count FROM session_turn_state s
         JOIN session_fold_event e ON e.state_id=s.id
         WHERE s.session_turn_soul_id=?1 ORDER BY s.version,e.id",
        params![old, state.as_str()],
    )?;
    let fields = iteration_copy_fields(db)?;
    for from in rows(
        db,
        "SELECT id FROM session_turn_iteration WHERE session_turn_state_id=?1 ORDER BY position",
        [old_state.as_str()],
        |r| r.get::<_, String>(0),
    )? {
        // The same query in this transaction built the map.
        let Some(to) = iterations.get(&from) else {
            continue;
        };
        let mut changes = vec![
            ("id", to.clone().into()),
            ("session_turn_state_id", state.as_str().to_owned().into()),
        ];
        if let Some(bytes) = one(
            db,
            "SELECT user_input FROM session_turn_iteration WHERE id=?1",
            [&from],
            |r| r.get::<_, Option<String>>(0),
        )?
        .flatten()
        {
            let mut input = payload::json(&bytes)?;
            if remap_attachment_ids(&mut input, |id| {
                attachments.get(id).map(|(new, _)| new.as_str())
            }) {
                changes.push(("user_input", payload::pack(&input)?.into()));
            }
        }
        copy(db, "session_turn_iteration", &fields, &from, &changes)?;
    }
    for (call, record) in crate::steps::state_steps(db, &old_state)? {
        let call = call.and_then(|from| iterations.get(&from));
        crate::steps::put_copy(db, &state, &id, record, call.map(String::as_str))?;
    }
    for (from, (to, owner)) in attachments {
        copy(
            db,
            "session_attachment",
            "*",
            &from,
            &[
                ("id", to.clone().into()),
                ("session_turn_soul_id", id.clone().into()),
                (
                    "session_turn_iteration_id",
                    owner
                        .and_then(|key| iterations.get(&key))
                        .map_or(SqlValue::Null, |id| id.clone().into()),
                ),
            ],
        )?;
        db.execute(
            "INSERT INTO session_attachment_meta(attachment_id,key,value)
             SELECT ?2,key,value FROM session_attachment_meta
             WHERE attachment_id=?1 AND key IN ('audio','transcription','live','origin')",
            params![from, to],
        )?;
    }
    Ok(id)
}

impl SqliteStore {
    /// Copy the transcript to a new session with its own root, in one
    /// transaction. The hook stages host state before commit and can run
    /// again with new IDs on retry.
    pub(crate) fn session_fork_with_state(
        &self,
        sid: &str,
        through: &str,
        root: &str,
        before_commit: &mut vis_store::BeforeCommit<'_>,
    ) -> vis_store::Result<Option<String>> {
        if through.is_empty() {
            return Err(vis_store::Error::Invalid(
                "persistance/missing-through-turn-id",
            ));
        }
        self.write(|db| {
            let Some(current)=latest_state(db,sid)? else{return Ok(None)};
            let turns=rows(db,&format!("{CHAIN} SELECT q.id FROM chain c CROSS JOIN session_turn_soul q ON q.session_state_id=c.id
                WHERE EXISTS(SELECT 1 FROM session_turn_state s WHERE s.session_turn_soul_id=q.id) ORDER BY c.depth DESC,q.position,q.created_at"),[sid],|r|r.get::<_,String>(0))?;
            let Some(last)=turns.iter().position(|id|id==through) else{return Ok(None)};
            let id=new_id(db)?;let state=SessionStateId::new(new_id(db)?);let now=now_ms();
            let root_id = crate::roots::insert_root(db, root)?;
            db.execute("INSERT INTO session_soul(id,channel,runtime_id,owner_id,created_at,claimed_at,forked_from_session_id,forked_from_turn_id,llm_pref_provider,llm_pref_model,llm_pref_at,llm_pref_account)
                SELECT ?2,channel,runtime_id,coalesce(owner_id,'local'),?3,?3,id,?4,llm_pref_provider,llm_pref_model,llm_pref_at,llm_pref_account FROM session_soul WHERE id=?1",params![sid,id,now,through])?;
            db.execute("INSERT INTO session_state(id,session_soul_id,root_id,title,version,llm_root_provider,llm_root_model,created_at)
                SELECT ?2,?3,?4,coalesce(title,'')||' (fork)',0,llm_root_provider,llm_root_model,?5 FROM session_state WHERE id=?1",params![current.as_str(),state.as_str(),id,root_id,now])?;
            db.execute("INSERT INTO session_setting(owner_id,setting_id,value) SELECT ?2,setting_id,value FROM session_setting WHERE owner_id=?1",params![sid,id])?;
            db.execute("UPDATE session_soul AS dest SET (project_id,project_position)=(
                SELECT s.project_id,coalesce((SELECT max(member.project_position)+1
                FROM session_soul member WHERE member.project_id=s.project_id),0) FROM session_soul s WHERE s.id=?1)
                WHERE dest.id=?2",params![sid,id])?;
            db.execute("INSERT INTO space_member(space_id,session_id,added_at) SELECT space_id,?2,?3 FROM space_member WHERE session_id=?1",params![sid,id,now])?;
            let mut ids = ForkIds::default();
            let mut remap = Vec::with_capacity(last + 1);
            for (position, turn) in (1_i64..).zip(turns.iter().take(last + 1)) {
                let copied = copy_turn(db, turn, &state, position, now, &mut ids)?;
                remap.push((turn.clone(), copied));
            }
            let whole = last + 1 == turns.len();
            let checkpoints = crate::checkpoints::fork(db, sid, &id, &remap, whole)?;
            before_commit(&id, &checkpoints)?;
            Ok(Some(id))
        })
    }
}

/// Replace attachment IDs in the saved user input of a copied turn.
fn remap_attachment_ids<'a>(input: &mut Value, id_for: impl Fn(&str) -> Option<&'a str>) -> bool {
    let mut changed = false;
    for message in input.as_array_mut().into_iter().flatten() {
        let files = message.get_mut("attachments").and_then(Value::as_array_mut);
        for file in files.into_iter().flatten() {
            if let Some(id) = file.get_mut("id")
                && let Some(new) = id.as_str().and_then(&id_for)
            {
                *id = Value::String(new.to_owned());
                changed = true;
            }
        }
    }
    changed
}

#[cfg(test)]
mod tests {
    use super::{Connection, CopiedRun, ForkIds, Result, SqlValue, TurnStateId, payload};
    use serde_json::json;

    #[test]
    fn fork_keeps_pending_images_and_falls_back_after_failure() -> Result<()> {
        let db = Connection::open_in_memory()?;
        db.execute_batch(
            "CREATE TABLE session_turn_iteration(session_turn_state_id,position,status);
             INSERT INTO session_turn_iteration VALUES ('s',1,'done'),('s',2,'failed');",
        )?;
        let run = CopiedRun {
            old_turn: "t",
            old_state: &TurnStateId::new("s"),
            turn: "copy",
            state: &TurnStateId::new("new"),
        };
        let mut ids = ForkIds::default();
        ids.attachments.insert("a".into(), "x".into());
        ids.attachments.insert("b".into(), "y".into());
        let previous = json!({"turn_id":"t","state_id":"s","iteration":1});
        let shown = json!({
            "a":{"turn_id":"t","state_id":"s","iteration":2,"previous":previous},
            "b":{"turn_id":"t","state_id":"s","iteration":3,"previous":previous}
        });
        let done = json!({"turn_id":"copy","state_id":"new","iteration":1});
        let expected = json!({
            "x":done,
            "y":{"turn_id":"copy","state_id":"new","iteration":3,"previous":done}
        });
        assert_eq!(
            run.reinspections(&db, &ids, &payload::pack(&shown)?)?,
            SqlValue::Text(payload::pack(&expected)?)
        );
        Ok(())
    }

    #[test]
    fn fork_takes_latest_non_null_value_per_fact() -> Result<()> {
        let db = Connection::open_in_memory()?;
        db.execute_batch(
            "CREATE TABLE session_turn_state(id,session_turn_soul_id,version,
                fold_revision,pressure_measurement,pressure_stale,image_reinspections);
             INSERT INTO session_turn_state VALUES
                ('old','t',0,1,'{}',0,'{}'),
                ('s','t',1,2,NULL,1,NULL);",
        )?;
        let run = CopiedRun {
            old_turn: "t",
            old_state: &TurnStateId::new("s"),
            turn: "copy",
            state: &TurnStateId::new("new"),
        };
        let facts = run.turn_facts(&db, &ForkIds::default())?;
        assert!(facts.contains(&("fold_revision", SqlValue::Integer(2))));
        assert!(facts.contains(&("pressure_measurement", SqlValue::Text("{}".into()))));
        assert!(facts.contains(&("pressure_stale", SqlValue::Integer(1))));
        assert!(facts.contains(&("image_reinspections", SqlValue::Null)));
        Ok(())
    }
}
