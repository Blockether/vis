use crate::types::*;
use crate::{Error, Result, SqliteStore, one, payload, rows};
use rusqlite::{Connection, params};
use vis_codec::storage::{StoredValue as S, pack};

fn kw(name: &str) -> S {
    S::Keyword(None, name.into())
}
fn field<'a>(row: &'a S, key: &str) -> Option<&'a S> {
    match row {
        S::Map(v) | S::SortedMap(v) => v
            .iter()
            .find(|(k, _)| matches!(k,S::Keyword(None,n)|S::String(n) if n==key))
            .map(|(_, x)| x),
        _ => None,
    }
}
fn set(row: &mut S, key: &str, value: S) -> Result<()> {
    if let S::Map(v) = row {
        if let Some((_, val)) = v
            .iter_mut()
            .find(|(k, _)| matches!(k,S::Keyword(None,n)|S::String(n) if n==key))
        {
            *val = value;
        } else {
            v.push((kw(key), value));
        }
        Ok(())
    } else {
        Err(Error::Invalid("An Activity record needs a map."))
    }
}
fn state(name: &str) -> Result<ActivityState> {
    match name {
        "idle" => Ok(ActivityState::Idle),
        "running" => Ok(ActivityState::Running),
        "succeeded" => Ok(ActivityState::Succeeded),
        "failed" => Ok(ActivityState::Failed),
        "cancelled" => Ok(ActivityState::Cancelled),
        _ => Err(Error::Invalid("Invalid Activity state.")),
    }
}
fn terminal(state: ActivityState) -> Result<ActivityState> {
    if matches!(state, ActivityState::Idle | ActivityState::Running) {
        Err(Error::Invalid("Activity outcome must be terminal."))
    } else {
        Ok(state)
    }
}
fn encode_metadata(counts: ActivityCounts) -> Result<Vec<u8>> {
    Ok(pack(&S::Map(vec![
        (kw("state"), kw(counts.state().name())),
        (
            kw("counts"),
            S::Map(vec![
                (kw("running"), S::Integer(counts.running)),
                (kw("succeeded"), S::Integer(counts.succeeded)),
                (kw("failed"), S::Integer(counts.failed)),
                (kw("cancelled"), S::Integer(counts.cancelled)),
            ]),
        ),
    ]))?)
}
fn decode_metadata(bytes: &[u8], revision: i64) -> Result<ActivityMetadata> {
    let v = payload::unpack(bytes)?;
    let n = |key| match field(&v, "counts").and_then(|m| field(m, key)) {
        Some(S::Integer(v)) => *v,
        _ => 0,
    };
    let counts = ActivityCounts {
        running: n("running"),
        succeeded: n("succeeded"),
        failed: n("failed"),
        cancelled: n("cancelled"),
    };
    Ok(ActivityMetadata {
        state: counts.state(),
        counts,
        revision,
    })
}
fn decode_record(raw: (String, i64, String, bool, Vec<u8>)) -> Result<ActivityRecord> {
    let (id, sequence, kind, visible, raw) = raw;
    Ok(ActivityRecord {
        id,
        sequence,
        state: state(&kind)?,
        visible,
        row: payload::unpack(&raw)?,
    })
}
fn record(row: &rusqlite::Row<'_>) -> rusqlite::Result<(String, i64, String, bool, Vec<u8>)> {
    Ok((
        row.get(0)?,
        row.get(1)?,
        row.get(2)?,
        row.get(3)?,
        row.get(4)?,
    ))
}
fn history(db: &Connection, id: &str) -> Result<Option<(String, ActivityMetadata)>> {
    one(
        db,
        "SELECT session_soul_id,metadata,revision FROM activity_history WHERE id=?1",
        [id],
        |r| {
            Ok((
                r.get::<_, String>(0)?,
                r.get::<_, Vec<u8>>(1)?,
                r.get::<_, i64>(2)?,
            ))
        },
    )?
    .map(|(sid, bytes, rev)| Ok((sid, decode_metadata(&bytes, rev)?)))
    .transpose()
}
fn save_metadata(
    db: &Connection,
    id: &str,
    counts: ActivityCounts,
    revision: i64,
) -> Result<ActivityMetadata> {
    db.execute(
        "UPDATE activity_history SET metadata=?2,revision=?3 WHERE id=?1",
        params![id, encode_metadata(counts)?, revision],
    )?;
    Ok(ActivityMetadata {
        state: counts.state(),
        counts,
        revision,
    })
}
impl SqliteStore {
    pub fn activity_settle(
        &self,
        aid: &str,
        outcome: ActivityState,
        summary: &str,
        selection: &ActivitySelection,
    ) -> vis_store::Result<Option<ActivityMetadata>> {
        terminal(outcome)?;
        self.write(|db|{
            let Some((_,mut m))=history(db,aid)? else{return Ok(None)};
            let mut after=0;let mut settled=0;
            if m.counts.running==0 {return Ok(Some(m))}
            loop {
                let batch=rows(db,"SELECT id,sequence,state,visible,payload FROM activity_invocation WHERE history_id=?1 AND state='running' AND sequence>?2 ORDER BY sequence LIMIT 32",params![aid,after],record)?;
                if batch.is_empty(){break}
                for item in batch {
                    after=item.1;
                    if selection.only.as_ref().is_some_and(|ids|!ids.contains(&item.0))||selection.except.contains(&item.0){continue}
                    let mut r=decode_record(item)?;
                    set(&mut r.row,"state",kw(outcome.name()))?;set(&mut r.row,"summary",S::String(summary.into()))?;
                    db.execute("UPDATE activity_invocation SET state=?3,visible=1,payload=?4 WHERE history_id=?1 AND id=?2",params![aid,r.id,outcome.name(),pack(&r.row)?])?;settled+=1;
                }
            }
            if settled>0{m.counts.amount(ActivityState::Running,-settled);m.counts.amount(outcome,settled);m=save_metadata(db,aid,m.counts,m.revision+1)?;}
            Ok(Some(m))
        })
    }
    pub fn activity_running_owners(&self) -> vis_store::Result<Vec<(String, ActivityOwner)>> {
        self.read(|db|rows(db,"SELECT h.id,h.owner_pid,h.owner_started_at FROM activity_history h WHERE h.owner_pid IS NOT NULL AND EXISTS(SELECT 1 FROM activity_invocation i WHERE i.history_id=h.id AND i.state='running')",[],|r|Ok((r.get(0)?,ActivityOwner{pid:r.get(1)?,started_at:r.get(2)?}))))
    }
}

impl ActivityStore for SqliteStore {
    /// `reduce` receives the prior durable row. It supplies the complete next row
    /// without external effects. Identity and lifecycle state come from the store.
    fn activity_apply(
        &self,
        sid: &str,
        aid: &str,
        event: &ActivityEdge<'_>,
        reduce: &mut dyn FnMut(
            Option<&vis_codec::storage::StoredValue>,
        ) -> vis_store::Result<vis_codec::storage::StoredValue>,
    ) -> vis_store::Result<ActivityMetadata> {
        self.write(|db|{
            let known=history(db,aid)?;
            if known.as_ref().is_some_and(|(owner,_)|owner!=sid){return Err(Error::Invalid("Activity history belongs to another session."))}
            let old=one(db,"SELECT id,sequence,state,visible,payload FROM activity_invocation WHERE history_id=?1 AND id=?2",params![aid,event.id],record)?.map(decode_record).transpose()?;
            let state=match (event.phase,old.as_ref().map(|r|r.state)) {
                (ActivityPhase::Start,None)|(ActivityPhase::Content,Some(ActivityState::Running))=>ActivityState::Running,
                (ActivityPhase::Terminal(outcome),Some(ActivityState::Running))=>terminal(outcome)?,
                _=>return Err(Error::Invalid("Invalid Activity lifecycle transition.")),
            };
            let mut row=reduce(old.as_ref().map(|r|&r.row))?;
            let seq=old.as_ref().map_or(event.sequence,|r|r.sequence);
            set(&mut row,"id",S::String(event.id.into()))?;set(&mut row,"sequence",S::Integer(seq))?;set(&mut row,"state",kw(state.name()))?;
            let visible=state!=ActivityState::Running || field(&row,"show-start")!=Some(&S::Bool(false));
            let (mut counts,revision)=if let Some((_,m))=known{(m.counts,m.revision)}else{
                let c=ActivityCounts::default();
                db.execute("INSERT INTO activity_history(id,session_soul_id,metadata,owner_pid,owner_started_at) VALUES(?1,?2,?3,?4,?5)",params![aid,sid,encode_metadata(c)?,event.owner.pid,event.owner.started_at])?;(c,0)
            };
            db.execute("INSERT INTO activity_invocation(history_id,id,sequence,state,visible,payload) VALUES(?1,?2,?3,?4,?5,?6) ON CONFLICT(history_id,id) DO UPDATE SET state=excluded.state,visible=excluded.visible,payload=excluded.payload",params![aid,event.id,seq,state.name(),visible,pack(&row)?])?;
            if let Some(old)=old{counts.amount(old.state,-1);} counts.amount(state,1);
            save_metadata(db,aid,counts,revision+1)
        })
    }

    /// The presenter owns search text. The predicate receives a complete row.
    fn activity_records(
        &self,
        sid: &str,
        aid: &str,
        after: i64,
        limit: usize,
        keep: &mut dyn FnMut(&vis_codec::storage::StoredValue) -> bool,
    ) -> vis_store::Result<Option<ActivityPage>> {
        if after < 0 || limit == 0 {
            return Err(vis_store::Error::Invalid(
                "Invalid Activity page parameters.",
            ));
        }
        self.read(|db|{
            let Some((owner,metadata))=history(db,aid)? else{return Ok(None)};
            if owner!=sid {return Ok(None)}
            let mut selected=Vec::new();let mut cursor=after;let mut more=false;
            'page: loop {
                let batch=rows(db,"SELECT id,sequence,state,visible,payload FROM activity_invocation WHERE history_id=?1 AND sequence>?2 AND visible=1 ORDER BY sequence LIMIT ?3",params![aid,cursor,32],record)?;
                let done=batch.len()<32;
                for raw in batch {cursor=raw.1;let r=decode_record(raw)?;if keep(&r.row){if selected.len()==limit{more=true;break 'page;}selected.push(r);}}
                if done{break}
            }
            let next_after=if more{selected.last().map(|r|r.sequence)}else{None};
            Ok(Some(ActivityPage{history_id:aid.into(),metadata,after,next_after,records:selected}))
        })
    }
}
