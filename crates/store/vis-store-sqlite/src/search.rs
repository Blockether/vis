use crate::types::*;
use crate::{Error, RequestKind, Result, SqliteStore, rows, turns::read_council};
use rusqlite::{Connection, params};
use std::collections::BTreeMap;

const REQUEST: &str = "transcript_request_fts";
const REPLY: &str = "transcript_reply_fts";
const VISIBLE: &str =
    "cs.parent_state_id IS NULL AND cs.claimed_at IS NOT NULL AND (?3 IS NULL OR cs.channel=?3)";

fn quote(value: &str) -> String {
    format!("\"{}\"", value.replace('"', "\"\""))
}

fn prefix_match(text: &str) -> Option<String> {
    let mut words = text
        .split(|c: char| !(c.is_ascii_alphanumeric() || c == '_'))
        .filter(|term| !term.is_empty())
        .map(quote)
        .collect::<Vec<_>>();
    let last = words.last_mut()?;
    if last.len() > 3 {
        last.push('*');
    }
    Some(words.join(" "))
}

fn scope(s: &str, ids: Option<&[String]>) -> Result<(Option<String>, String)> {
    Ok((ids.map(serde_json::to_string).transpose()?, s.trim().into()))
}

fn snippet(s: Option<String>) -> Option<String> {
    s.map(|s| s.replace('\u{1}', "").trim().to_owned())
        .filter(|s| !s.is_empty())
}

type MatchRow = (String, String, String, i64, i64, Option<String>);

/// Snippet of the first and second FTS column of one row.
type Snippets = (Option<String>, Option<String>);

/// Snippets of the kept FTS rows only, by rowid. One MATCH scan from the
/// oldest kept row: a `rowid IN` lookup expands a prefix term again for each
/// row, so the set test stays inside CASE and snippet() runs only for kept rows.
fn snippets(
    db: &Connection,
    fts: &str,
    reply: bool,
    query: &str,
    kept: &[MatchRow],
) -> Result<BTreeMap<i64, Snippets>> {
    let Some(oldest) = kept.iter().map(|hit| hit.4).min() else {
        return Ok(BTreeMap::new());
    };
    let snip = |column: u8| {
        format!(
            "CASE WHEN rowid IN (SELECT value FROM json_each(?2)) \
             THEN snippet({fts},{column},char(1),'','…',20) END"
        )
    };
    let s1 = if reply { snip(1) } else { "NULL".to_owned() };
    let rids = serde_json::to_string(&kept.iter().map(|hit| hit.4).collect::<Vec<_>>())?;
    let sql = format!(
        "SELECT rowid,{},{s1} FROM {fts} WHERE {fts} MATCH ?1 AND rowid>=?3",
        snip(0)
    );
    let wanted = kept
        .iter()
        .map(|hit| hit.4)
        .collect::<std::collections::BTreeSet<_>>();
    Ok(rows(db, &sql, params![query, rids, oldest], |r| {
        Ok((r.get::<_, i64>(0)?, (r.get(1)?, r.get(2)?)))
    })?
    .into_iter()
    .filter(|(rid, _)| wanted.contains(rid))
    .collect())
}

fn hits(
    db: &Connection,
    reply: bool,
    query: &str,
    ids: Option<&str>,
    channel: Option<&str>,
) -> Result<Vec<(String, SearchHit)>> {
    let (fts, joins, early, at, part) = if reply {
        (
            REPLY,
            "JOIN session_turn_iteration i ON i.rowid=f.rid JOIN session_turn_state st ON st.id=i.session_turn_state_id JOIN session_turn_soul q ON q.id=st.session_turn_soul_id",
            "session_turn_iteration i JOIN session_turn_state st ON st.id=i.session_turn_state_id JOIN session_turn_soul q ON q.id=st.session_turn_soul_id JOIN session_state s ON s.id=q.session_state_id WHERE i.rowid=transcript_reply_fts.rowid",
            "i.created_at",
            "i.id",
        )
    } else {
        (
            REQUEST,
            "JOIN session_turn_soul q ON q.rowid=f.rid",
            "session_turn_soul q JOIN session_state s ON s.id=q.session_state_id WHERE q.rowid=transcript_request_fts.rowid",
            "q.created_at",
            "NULL",
        )
    };
    let sql=format!("SELECT cs.id,q.id,q.request_kind,{at},f.rid,{part} FROM
        (SELECT rowid rid FROM {fts} WHERE {fts} MATCH ?1 AND (?2 IS NULL OR EXISTS (SELECT 1 FROM {early}
        AND s.session_soul_id IN (SELECT value FROM json_each(?2)))) ORDER BY rowid DESC LIMIT 20000) f {joins}
        JOIN session_state s ON s.id=q.session_state_id JOIN session_soul cs ON cs.id=s.session_soul_id WHERE {VISIBLE} ORDER BY f.rid DESC");
    let matches = rows(db, &sql, params![query, ids, channel], |r| {
        Ok((
            r.get::<_, String>(0)?,
            r.get::<_, String>(1)?,
            r.get::<_, String>(2)?,
            r.get::<_, i64>(3)?,
            r.get::<_, i64>(4)?,
            r.get::<_, Option<String>>(5)?,
        ))
    })?;
    // Keep at most 6 hits for each of 200 sessions before snippets: snippet()
    // reads and scans each row's text and cost 95% of a broad query.
    let mut counts = BTreeMap::<String, usize>::new();
    let mut kept = Vec::new();
    for hit in matches {
        if counts.len() == 200 && !counts.contains_key(&hit.0) {
            continue;
        }
        let count = counts.entry(hit.0.clone()).or_default();
        if *count < 6 {
            *count += 1;
            kept.push(hit);
        }
    }
    let mut snippets = snippets(db, fts, reply, query, &kept)?;
    let mut council_cache = BTreeMap::new();
    let mut result = Vec::new();
    for (sid, turn, kind, at, rid, part) in kept {
        let (s0, s1) = snippets.remove(&rid).unwrap_or_default();
        let (side, text) = if !reply {
            (SearchSide::Request, s0)
        } else if s0.as_ref().is_some_and(|s| s.contains('\u{1}')) {
            (SearchSide::Reply, s0)
        } else if s1.as_ref().is_some_and(|s| s.contains('\u{1}')) {
            (SearchSide::Thinking, s1)
        } else {
            (SearchSide::Reply, s0)
        };
        let (request_kind, council) = if kind == "user" {
            (RequestKind::User, None)
        } else {
            let entry = match council_cache.entry(turn.clone()) {
                std::collections::btree_map::Entry::Occupied(e) => e.into_mut(),
                std::collections::btree_map::Entry::Vacant(e) => {
                    let value = read_council(db, e.key())?;
                    e.insert(value)
                }
            };
            (RequestKind::Council, entry.clone())
        };
        result.push((
            sid,
            SearchHit {
                turn_id: turn,
                turn_position: 0,
                part,
                side,
                snippet: snippet(text),
                at,
                request_kind,
                council,
            },
        ));
    }
    Ok(result)
}

fn to_match(query: &SearchQuery) -> Result<String> {
    let join = |op: &str, nodes: &[SearchQuery]| -> Result<String> {
        if nodes.is_empty() {
            return Err(Error::Invalid("Search needs a child."));
        }
        Ok(format!(
            "({})",
            nodes
                .iter()
                .map(to_match)
                .collect::<Result<Vec<_>>>()?
                .join(op)
        ))
    };
    match query {
        SearchQuery::Text(text) => {
            let terms = text.split_whitespace().map(quote).collect::<Vec<_>>();
            match terms.as_slice() {
                [] => Err(Error::Invalid("Search needs text.")),
                [term] => Ok(term.clone()),
                _ => Ok(format!("({})", terms.join(" AND "))),
            }
        }
        SearchQuery::Expr(SearchExpr::Term(s) | SearchExpr::Phrase(s)) => Ok(quote(s)),
        SearchQuery::Expr(SearchExpr::Prefix(s)) => Ok(format!("{}*", quote(s))),
        SearchQuery::Expr(SearchExpr::Near(q)) => {
            if q.terms.is_empty() {
                return Err(Error::Invalid("Search near needs terms."));
            }
            Ok(format!(
                "NEAR({}, {})",
                q.terms
                    .iter()
                    .map(|s| quote(s))
                    .collect::<Vec<_>>()
                    .join(" "),
                q.within
            ))
        }
        SearchQuery::Expr(SearchExpr::Any(nodes)) => join(" OR ", nodes),
        SearchQuery::Expr(SearchExpr::All(nodes)) => {
            let (negative, positive): (Vec<_>, Vec<_>) = nodes
                .iter()
                .cloned()
                .partition(|q| matches!(q, SearchQuery::Expr(SearchExpr::Not(_))));
            let mut query = join(" AND ", &positive)?;
            for node in negative {
                if let SearchQuery::Expr(SearchExpr::Not(node)) = node {
                    query.push_str(" NOT ");
                    query.push_str(&to_match(&node)?);
                }
            }
            Ok(query)
        }
        SearchQuery::Expr(SearchExpr::Not(_)) => {
            Err(Error::Invalid("Search not must be inside all."))
        }
    }
}

impl SqliteStore {
    pub fn session_search_ids(
        &self,
        channel: Option<&str>,
        query: &str,
    ) -> vis_store::Result<Vec<String>> {
        Ok(self
            .session_search(channel, query, None)?
            .into_iter()
            .map(|s| s.id)
            .collect())
    }

    pub fn search(
        &self,
        query: &SearchQuery,
        options: &SearchOptions,
    ) -> vis_store::Result<Vec<FieldHit>> {
        if matches!(query,SearchQuery::Text(text) if text.trim().is_empty()) {
            return Ok(Vec::new());
        }
        let query = to_match(query)?;
        let limit = options.limit.unwrap_or(50).max(1);
        self.read(|db| {
            let mut result=Vec::new();
            for (fts,owner,field,column,index) in [
                (REQUEST,"session_turn_soul","user_request","user_request",0),
                (REPLY,"session_turn_iteration","answer_text","llm_assistant_prose",0),
                (REPLY,"session_turn_iteration","thinking_text","llm_thinking",1),
            ] {
                if options.owner_table.as_deref().is_some_and(|v|v!=owner)||options.field.as_deref().is_some_and(|v|v!=field){continue;}
                result.extend(rows(db,&format!("SELECT o.id,snippet({fts},{index},'[',']','…',32),bm25({fts}) score FROM {fts} JOIN {owner} o ON o.rowid={fts}.rowid WHERE {fts} MATCH ?1 ORDER BY score LIMIT ?2"),params![format!("{column} : ({query})"),limit],|r|Ok(FieldHit {owner_table:owner.into(),owner_id:r.get(0)?,field:field.into(),snippet:r.get(1)?,rank:r.get(2)?}))?);
            }
            result.sort_by(|a,b|a.rank.total_cmp(&b.rank));
            result.truncate(limit as usize);
            Ok(result)
        })
    }
}

impl SqliteStore {
    pub(crate) fn session_search(
        &self,
        channel: Option<&str>,
        query: &str,
        session_ids: Option<&[String]>,
    ) -> vis_store::Result<Vec<SearchSession>> {
        let (ids, q) = scope(query, session_ids)?;
        if q.is_empty() || session_ids.is_some_and(<[String]>::is_empty) {
            return Ok(Vec::new());
        }
        let channel = channel.filter(|&c| c != "all");
        self.read(|db| {
            let title=rows(db,&format!("SELECT cs.id FROM session_soul cs JOIN session_state s ON s.id=(SELECT id FROM session_state WHERE session_soul_id=cs.id ORDER BY version DESC LIMIT 1)
                WHERE instr(lower(s.title),?1)>0 AND (?2 IS NULL OR cs.id IN (SELECT value FROM json_each(?2))) AND {VISIBLE} ORDER BY cs.created_at DESC LIMIT 200"),params![q.to_lowercase(),ids,channel],|r|r.get::<_,String>(0))?;
            let mut groups=title.into_iter().map(|id|(id,(true,Vec::new()))).collect::<BTreeMap<_,_>>();
            if let Some(expr)=prefix_match(&q) {
                for reply in [false,true] {
                    for (id,hit) in hits(db,reply,&expr,ids.as_deref(),channel)? {groups.entry(id).or_default().1.push(hit);}
                }
            }
            let keys=serde_json::to_string(&groups.keys().collect::<Vec<_>>())?;
            let activity=rows(db,"SELECT cs.id,coalesce(max((SELECT CASE WHEN f.status<>'running' THEN
                (SELECT max(i.created_at) FROM session_turn_iteration i WHERE i.session_turn_state_id=f.id) END
                FROM session_turn_state f WHERE f.session_turn_soul_id=q.id ORDER BY version DESC LIMIT 1)),cs.created_at)
                FROM session_soul cs LEFT JOIN session_state s ON s.session_soul_id=cs.id LEFT JOIN session_turn_soul q ON q.session_state_id=s.id
                WHERE cs.id IN (SELECT value FROM json_each(?1)) GROUP BY cs.id",[&keys],|r|Ok((r.get::<_,String>(0)?,r.get::<_,i64>(1)?)))?.into_iter().collect::<BTreeMap<_,_>>();
            let found = serde_json::to_string(&groups.values().flat_map(|(_, hits)| hits.iter().map(|hit| &hit.turn_id)).collect::<Vec<_>>())?;
            let positions = turn_positions(db, &keys, &found)?;
            groups.retain(|_, (is_in_title, hits)| attach_positions(hits, &positions, *is_in_title));
            let mut result=Vec::with_capacity(groups.len());
            for (id,(is_in_title,mut hits)) in groups {
                hits.sort_by_key(|h|(h.side,std::cmp::Reverse(h.at)));
                let has=|side|hits.iter().any(|h|h.side==side);
                let is_in_request=has(SearchSide::Request);
                let is_in_reply=has(SearchSide::Reply);
                let is_in_thinking=has(SearchSide::Thinking);
                let request_snippet=hits.iter().filter(|h|h.side==SearchSide::Request).find_map(|h|h.snippet.clone());
                let reply_snippet=hits.iter().filter(|h|h.side!=SearchSide::Request).find_map(|h|h.snippet.clone());
                let rank=if is_in_title{0}else if is_in_request{1}else if is_in_reply{2}else{3};
                hits.truncate(6);
                result.push(SearchSession {id,rank,is_in_title,is_in_request,is_in_reply,is_in_thinking,request_snippet,reply_snippet,hits});
            }
            result.sort_by(|a,b|activity.get(&b.id).cmp(&activity.get(&a.id)).then(a.rank.cmp(&b.rank)).then(a.id.cmp(&b.id)));
            Ok(result)
        })
    }
}

fn attach_positions(
    hits: &mut Vec<SearchHit>,
    positions: &BTreeMap<String, usize>,
    is_in_title: bool,
) -> bool {
    hits.retain_mut(|hit| {
        let Some(&position) = positions.get(&hit.turn_id) else {
            return false;
        };
        hit.turn_position = position;
        true
    });
    is_in_title || !hits.is_empty()
}

fn turn_positions(db: &Connection, sessions: &str, found: &str) -> Result<BTreeMap<String, usize>> {
    let order = crate::sql::ORDER.trim_start_matches("ORDER BY ");
    let sql = format!("WITH RECURSIVE chain(sid,id,parent_state_id,depth) AS (
        SELECT s.session_soul_id,s.id,s.parent_state_id,0 FROM json_each(?1) j
        JOIN session_state s ON s.id=(SELECT id FROM session_state WHERE session_soul_id=j.value ORDER BY version DESC LIMIT 1)
        UNION ALL SELECT c.sid,s.id,s.parent_state_id,c.depth+1 FROM chain c JOIN session_state s ON s.id=c.parent_state_id),
        positions AS (SELECT q.id,row_number() OVER (PARTITION BY c.sid ORDER BY {order})-1 ordinal
        FROM chain c JOIN session_turn_soul q ON q.session_state_id=c.id
        WHERE EXISTS(SELECT 1 FROM session_turn_state WHERE session_turn_soul_id=q.id))
        SELECT id,ordinal FROM positions WHERE id IN (SELECT value FROM json_each(?2))");
    Ok(rows(db, &sql, params![sessions, found], |r| {
        Ok((r.get(0)?, r.get(1)?))
    })?
    .into_iter()
    .collect())
}
