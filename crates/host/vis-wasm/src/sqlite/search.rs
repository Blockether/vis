use super::{SqliteStore, statement};
use serde_json::{Value, json};
use std::{cmp::Reverse, collections::BTreeMap};
use vis_core::store::{StoreError::Failed, StoreResult};

const SESSION: &str = "JOIN session_state s ON s.id=q.session_state_id JOIN session_soul cs ON cs.id=s.session_soul_id";
const VISIBLE: &str =
    "cs.parent_state_id IS NULL AND cs.claimed_at IS NOT NULL AND (?2 IS NULL OR cs.channel=?2)
    AND (?3 IS NULL OR cs.id IN (SELECT value FROM json_each(?3)))";

fn prefix_match(text: &str) -> String {
    let mut words = text
        .split(|c: char| !(c.is_ascii_alphanumeric() || c == '_'))
        .filter(|s| !s.is_empty())
        .map(|s| format!("\"{s}\""))
        .collect::<Vec<_>>();
    if let Some(last) = words.last_mut().filter(|word| word.len() > 3) {
        last.push('*');
    }
    words.join(" ")
}

fn hits(expr: &str, reply: bool, channel: Option<&str>, ids: &Option<String>) -> Value {
    let (fts, from, at) = if reply {
        ("transcript_reply_fts", "JOIN session_turn_iteration i ON i.rowid=f.rowid
            JOIN session_turn_state t ON t.id=i.session_turn_state_id JOIN session_turn_soul q ON q.id=t.session_turn_soul_id", "i.created_at")
    } else {
        (
            "transcript_request_fts",
            "JOIN session_turn_soul q ON q.rowid=f.rowid",
            "q.created_at",
        )
    };
    let snippet = |index| format!("snippet({fts},{index},char(1),'','…',20)");
    let second = if reply { snippet(1) } else { "NULL".into() };
    statement(
        &format!(
            "SELECT cs.id,{at} at,q.request_kind,{} AS first,{second} AS second FROM {fts} f {from}
        {SESSION} WHERE {fts} MATCH ?1 AND {VISIBLE} ORDER BY f.rowid DESC LIMIT 20000",
            snippet(0)
        ),
        json!([expr, channel, ids]),
    )
}

pub(super) async fn search(
    store: &SqliteStore,
    channel: Option<String>,
    query: String,
    scope: Option<Vec<String>>,
) -> StoreResult<BTreeMap<String, Value>> {
    let query = query.trim();
    if query.is_empty() || scope.as_ref().is_some_and(Vec::is_empty) {
        return Ok(BTreeMap::new());
    }
    let scope = scope
        .as_ref()
        .map(serde_json::to_string)
        .transpose()
        .map_err(|_| Failed)?;
    let channel = channel.as_deref().filter(|channel| *channel != "all");
    let mut calls = vec![statement(&format!("SELECT cs.id FROM session_soul cs JOIN session_state s
        ON s.id=(SELECT id FROM session_state WHERE session_soul_id=cs.id ORDER BY version DESC LIMIT 1)
        WHERE instr(lower(s.title),?1)>0 AND {VISIBLE} ORDER BY cs.created_at DESC LIMIT 200"),json!([query.to_lowercase(),channel,scope]))];
    let expression = prefix_match(query);
    if !expression.is_empty() {
        calls.extend([
            hits(&expression, false, channel, &scope),
            hits(&expression, true, channel, &scope),
        ]);
    }
    let rows = store.queries(&calls).await?;
    let mut groups = BTreeMap::<String, (bool, Vec<(u8, i64, Value)>)>::new();
    for row in rows[0].as_array().ok_or(Failed)? {
        groups.entry(super::text(row, "id")?).or_default().0 = true;
    }
    for (reply, batch) in rows.as_array().ok_or(Failed)?.iter().skip(1).enumerate() {
        let mut counts = BTreeMap::new();
        for row in batch.as_array().ok_or(Failed)? {
            let id = row["id"].as_str().ok_or(Failed)?;
            if counts.len() == 200 && !counts.contains_key(id) {
                continue;
            }
            let count = counts.entry(id).or_insert(0_u8);
            if *count == 6 {
                continue;
            }
            *count += 1;
            let first = row["first"].as_str();
            let second = row["second"].as_str();
            let has_match = |text: Option<&str>| text.is_some_and(|s| s.contains('\u{1}'));
            let (rank, side, snippet) = if reply == 0 {
                (1, "request", first)
            } else if !has_match(first) && has_match(second) {
                (3, "thinking", second)
            } else {
                (2, "reply", first)
            };
            let snippet = snippet
                .map(|s| s.replace('\u{1}', "").trim().to_owned())
                .filter(|s| !s.is_empty());
            let at = super::integer(row, "at")?;
            groups.entry(id.into()).or_default().1.push((
                rank,
                at,
                json!({"side":side,"snippet":snippet,"at":at,"request_kind":row["request_kind"]}),
            ));
        }
    }
    Ok(groups.into_iter().map(|(id, (title, mut hits))| {
        hits.sort_by_key(|(rank,at,_)| (*rank,Reverse(*at)));
        let has = |rank| hits.iter().any(|(r,_,_)| *r == rank);
        let snippet = |request| hits.iter().filter(|(rank,_,_)| (*rank == 1) == request)
            .find_map(|(_,_,row)|row["snippet"].as_str());
        let info = json!({"rank":if title {0} else {hits.first().map_or(3, |(rank,_,_)| *rank)},
            "is_in_title":title,"is_in_request":has(1),"is_in_reply":has(2),"is_in_thinking":has(3),
            "request_snippet":snippet(true),"reply_snippet":snippet(false),"hits":hits.iter().take(6).map(|(_,_,row)| row).collect::<Vec<_>>()});
        (id, info)
    }).collect())
}
