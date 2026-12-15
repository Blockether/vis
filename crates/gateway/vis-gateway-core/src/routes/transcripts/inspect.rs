use super::*;
use std::collections::BTreeMap;

type Selectors = BTreeMap<String, String>;

const VIEWS: &[&str] = &[
    "index",
    "blocks",
    "diagnosis",
    "usage",
    "council",
    "events",
    "full",
    "logs",
];

fn selectors(view: &str) -> Option<&'static [&'static str]> {
    Some(match view {
        "index" => &["turn", "offset", "limit", "search"],
        "blocks" => &["turn", "iteration", "block", "offset", "limit", "search"],
        "diagnosis" | "usage" => &["turn"],
        "council" => &["turn", "iteration", "offset", "limit"],
        "events" | "full" => &["turn", "offset", "limit"],
        "logs" => &["log", "offset", "limit"],
        _ => return None,
    })
}

fn bad(message: impl Into<String>) -> ApiError {
    ApiError::new(400, "invalid-request", message)
}

fn position(query: &Selectors, key: &str, zero: bool) -> Result<Option<i64>, ApiError> {
    query
        .get(key)
        .map(|s| {
            s.trim()
                .parse::<i64>()
                .ok()
                .filter(|&p| p >= i64::from(!zero))
                .ok_or_else(|| {
                    bad(format!(
                        "{key} must be a {} integer.",
                        if zero { "non-negative" } else { "positive" }
                    ))
                })
        })
        .transpose()
}

pub(super) fn trajectory<'a>(
    g: &'a Gateway,
    _: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let raw = path_id(p, "sid");
        let facts = sessions::lookup(g, &raw)
            .await?
            .ok_or_else(|| not_found("session", &raw))?;
        let svc = g.services().snapshots.as_ref().ok_or_else(|| {
            ApiError::new(503, "store-unavailable", "Session export is not available.")
        })?;
        let value = svc
            .trajectory(
                facts.session.id,
                g.config.version.clone().unwrap_or_else(|| "dev".into()),
                g.config.token.clone(),
            )
            .await?
            .ok_or_else(|| not_found("session", &raw))?;
        answer(200, value)
    })
}

pub(super) fn route<'a>(
    g: &'a Gateway,
    req: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, "sid");
        let fields = req
            .raw_query
            .as_deref()
            .unwrap_or_default()
            .split('&')
            .filter(|s| !s.is_empty())
            .filter_map(|pair| {
                let (key, value) = pair.split_once('=').unwrap_or((pair, ""));
                Some((
                    crate::http::decode(key, true)?,
                    crate::http::decode(value, true),
                ))
            })
            .collect::<BTreeMap<_, _>>();
        validate_keys(fields.keys())?;
        let fields = fields
            .into_iter()
            .filter_map(|(k, v)| Some((k, v?)))
            .collect();
        answer(200, inspect(g, &id, &fields).await?)
    })
}

pub async fn agent_can_read_history(g: &Gateway, actor: &str) -> Result<bool, ApiError> {
    Ok(read_access(g, actor).await? != ReadAccess::Disabled)
}

#[derive(PartialEq, Eq)]
enum ReadAccess {
    Disabled,
    Parent(String),
    Enabled,
}

async fn read_access(g: &Gateway, actor: &str) -> Result<ReadAccess, ApiError> {
    if crate::routes::settings::effective_setting(g, Some(actor), "introspection").await?
        == Some(Value::Bool(true))
    {
        return Ok(ReadAccess::Enabled);
    }
    Ok(g.services()
        .store
        .agent_get(actor.to_owned())
        .await?
        .as_ref()
        .and_then(|row| row.get("parent_id")?.as_str())
        .map_or(ReadAccess::Disabled, |id| ReadAccess::Parent(id.into())))
}

/// Read the same projection as the inspect route under the calling agent's grants.
pub async fn read_agent_history(
    g: &Gateway,
    actor: &str,
    target: Option<&str>,
    fields: &Selectors,
) -> Result<Value, ApiError> {
    let target = crate::agents::resolve(g, actor, target.unwrap_or(actor)).await?;
    match read_access(g, actor).await? {
        ReadAccess::Enabled => (),
        ReadAccess::Parent(parent) if parent.eq_ignore_ascii_case(&target) => (),
        ReadAccess::Disabled | ReadAccess::Parent(_) => {
            return Err(ApiError::new(
                403,
                "history-forbidden",
                "Session introspection is off. Only a subagent may read its immediate parent.",
            ));
        }
    }
    inspect(g, &target, fields).await
}

fn validate_keys<'a>(mut keys: impl Iterator<Item = &'a String>) -> Result<(), ApiError> {
    let known = [
        "view",
        "log",
        "search",
        "turn",
        "iteration",
        "block",
        "offset",
        "limit",
    ];
    if let Some(key) = keys.find(|k| !known.contains(&k.as_str())) {
        return Err(bad(format!("Unknown session selector: {key}")));
    }
    Ok(())
}

fn checked_view(fields: &Selectors) -> Result<String, ApiError> {
    validate_keys(fields.keys())?;
    let view = fields
        .get("view")
        .map(|v| v.trim().to_owned())
        .unwrap_or_else(|| "index".into());
    let allowed = selectors(&view).ok_or_else(|| {
        bad(format!(
            "Unknown session view {view}. Views: {}.",
            VIEWS.join(", ")
        ))
    })?;
    let extra: Vec<_> = fields
        .keys()
        .filter(|k| *k != "view" && !allowed.contains(&k.as_str()))
        .map(String::as_str)
        .collect();
    if !extra.is_empty() {
        let fits: Vec<_> = VIEWS
            .iter()
            .filter(|v| selectors(v).is_some_and(|keys| extra.iter().all(|k| keys.contains(k))))
            .map(|v| format!("view=\"{v}\""))
            .collect();
        let hint = if fits.is_empty() {
            String::new()
        } else {
            format!(" {} accepts {}.", fits.join(" or "), extra.join(", "))
        };
        return Err(bad(format!(
            "View {view} does not accept {}. Use {}.{hint}",
            extra.join(", "),
            allowed.join(", ")
        )));
    }
    Ok(view)
}

fn search_term(fields: &Selectors) -> Result<Option<&str>, ApiError> {
    let search = fields.get("search").map(String::as_str);
    if search.is_some_and(|s| !s.chars().any(char::is_alphanumeric)) {
        return Err(bad("search must have at least one word."));
    }
    Ok(search)
}

fn session_summary(facts: &crate::store::SessionFacts) -> Value {
    let s = &facts.session;
    let sid = &s.id;
    let mut session = json!({"id":sid,"channel":s.channel,"title":s.title.as_deref().map(|t| preview(t,160)),
            "goal_status":s.goal.as_ref().and_then(|goal| goal["status"].as_str()),"created_at":s.created_at,
            "model":s.model,"turn_count":facts.turn_count});
    for (k, v) in [
        ("provider", json!(s.provider)),
        ("forked_from", json!(s.forked_from)),
    ] {
        if !v.is_null() {
            session[k] = v;
        }
    }
    session
}

async fn inspect(g: &Gateway, id: &str, fields: &Selectors) -> Result<Value, ApiError> {
    let facts = sessions::lookup(g, id)
        .await?
        .ok_or_else(|| not_found("session", id))?;
    let view = checked_view(fields)?;
    let turn = position(fields, "turn", false)?;
    let iteration = position(fields, "iteration", false)?;
    let block = position(fields, "block", false)?;
    let page_limit = position(fields, "limit", false)?;
    let limit = page_limit.unwrap_or(6).min(50);
    let search = search_term(fields)?;
    let offset = position(fields, "offset", true)?.unwrap_or(0);
    let sid = &facts.session.id;
    let session = session_summary(&facts);
    let mut result = json!({"op":"read_session","schema_version":3,"scope":"session","view":view,
            "session_id":sid,"session":session});
    let store = &g.services().store;
    let load = |offset, limit| {
        store.transcript(
            sid.clone(),
            TranscriptQuery {
                offset,
                limit: Some(limit),
                attachments: TranscriptAttachments::Descriptors,
            },
        )
    };
    if let Some(turn) = turn.filter(|t| *t > facts.turn_count) {
        return Err(bad(format!("Turn {turn} does not exist.")));
    }
    if let Some(turn) = turn.filter(|_| view != "index" || search.is_some()) {
        result["selected_turn"] = json!(turn);
    }
    if let Some(query) = search {
        let mut hits = Search::new(query, offset, page_limit.unwrap_or(10).min(50));
        let total = facts.turn_count;
        let start = turn.map_or(0, |p| p - 1);
        hits.scan(
            g,
            sid,
            start..turn.unwrap_or(total),
            (view == "blocks", iteration, block),
        )
        .await?;
        hits.finish(&mut result, turn.map_or(total, |_| 1));
        return Ok(result);
    }
    match view.as_str() {
        "index" => {
            if let Some(turn) = turn {
                let page = load(Some(turn - 1), 1).await?;
                let row = page
                    .rows
                    .first()
                    .ok_or_else(|| bad(format!("Turn {turn} does not exist.")))?;
                result["turn"] = detail(row, offset, page_limit.unwrap_or(4096).min(65_536));
            } else {
                let start = facts
                    .turn_count
                    .saturating_sub(offset.saturating_add(limit))
                    .max(0);
                let count = facts.turn_count.saturating_sub(offset).clamp(0, limit);
                result["turns"] = json!(
                    load(Some(start), count)
                        .await?
                        .rows
                        .iter()
                        .rev()
                        .map(index)
                        .collect::<Vec<_>>()
                );
                let latest = load(None, 1).await?;
                result["current_turn"] = latest.rows.last().map_or(Value::Null, current);
                let next = offset.saturating_add(limit);
                result["next_offset"] = json!((next < facts.turn_count).then_some(next));
            }
        }
        "logs" => {
            let query = crate::services::LogQuery {
                log: fields.get("log").map(|log| log.trim().to_owned()),
                offset: u64::try_from(offset).ok(),
                limit: page_limit.and_then(|limit| u64::try_from(limit).ok()),
            };
            let page = g
                .services()
                .sessions
                .session_logs(sid.clone(), query)
                .await?;
            if let (Some(out), Value::Object(fields)) = (result.as_object_mut(), page) {
                out.extend(fields);
            }
        }
        "usage" if turn.is_none() => {
            result["usage"] = store
                .session_usage(sid.clone())
                .await?
                .map(sessions::cache_metrics)
                .unwrap_or(Value::Null)
        }
        "blocks" => {
            let mut page = load(
                Some(turn.map_or(offset, |p| p - 1)),
                if turn.is_some() { 1 } else { limit },
            )
            .await?;
            select_blocks(&mut page.rows, iteration, block);
            block_cursor(
                &mut result,
                &mut page.rows,
                turn,
                iteration,
                offset,
                limit,
                facts.turn_count,
            );
            result["transcript"] = json!({"turns":page.rows.into_iter().map(|row| super::hydrate(row,None)).collect::<Vec<_>>()});
        }
        _ => {
            return Err(ApiError::new(
                503,
                "inspection-unavailable",
                "This session view is not available.",
            ));
        }
    }
    Ok(result)
}

fn block_cursor(
    result: &mut Value,
    rows: &mut [TranscriptTurn],
    turn: Option<i64>,
    iteration: Option<i64>,
    offset: i64,
    limit: i64,
    turns: i64,
) {
    let next = match (turn, iteration) {
        (None, _) => {
            let next = offset.saturating_add(limit);
            json!((next < turns).then_some(next))
        }
        (Some(_), None) => json!(
            rows.first_mut()
                .and_then(|row| page_iterations(row, offset, limit))
        ),
        _ => return,
    };
    if let Some(fields) = result.as_object_mut() {
        fields.insert("next_offset".into(), next);
    }
}

fn page_iterations(row: &mut TranscriptTurn, offset: i64, limit: i64) -> Option<usize> {
    let count = row.iterations.len();
    let start = usize::try_from(offset).unwrap_or(count).min(count);
    let end = start
        .saturating_add(usize::try_from(limit).unwrap_or(count))
        .min(count);
    row.iterations.truncate(end);
    row.iterations.drain(..start);
    (end < count).then_some(end)
}

fn select_blocks(rows: &mut [TranscriptTurn], iteration: Option<i64>, block: Option<i64>) {
    if let Some(pos) = iteration {
        for row in rows.iter_mut() {
            row.iterations
                .retain(|i| i["position"].as_i64() == Some(pos));
        }
    }
    if let Some(pos) = block {
        for row in rows.iter_mut() {
            for i in &mut row.iterations {
                if let Some(forms) = i["forms"].as_array_mut() {
                    let selected = forms.get((pos - 1) as usize).cloned();
                    *forms = selected.into_iter().collect();
                }
            }
        }
    }
}

fn preview(text: &str, limit: usize) -> String {
    let mut chars = text.chars();
    let mut value: String = chars.by_ref().take(limit).collect();
    if chars.next().is_some() {
        value.push('…');
    }
    value
}

struct Search {
    words: Vec<String>,
    score: usize,
    total: i64,
    offset: i64,
    limit: i64,
    rows: Vec<Value>,
}

impl Search {
    async fn scan(
        &mut self,
        g: &Gateway,
        sid: &str,
        range: std::ops::Range<i64>,
        selectors: (bool, Option<i64>, Option<i64>),
    ) -> Result<(), ApiError> {
        let start = range.start;
        let mut end = range.end;
        if end - start > 10_000 {
            return Err(bad("Select one turn to search this large session."));
        }
        let (blocks, iteration, block) = selectors;
        while end > start {
            let size = (end - start).min(32);
            end -= size;
            let page = g
                .services()
                .store
                .transcript(
                    sid.to_owned(),
                    TranscriptQuery {
                        offset: Some(end),
                        limit: Some(size),
                        attachments: TranscriptAttachments::Descriptors,
                    },
                )
                .await?;
            for row in page.rows.into_iter().rev() {
                self.row(&row, blocks, iteration, block);
            }
        }
        Ok(())
    }

    fn new(query: &str, offset: i64, limit: i64) -> Self {
        let mut words = Vec::new();
        for word in query.to_lowercase().split_whitespace() {
            if !words.iter().any(|w| w == word) {
                words.push(word.to_owned());
                if words.len() == 8 {
                    break;
                }
            }
        }
        Self {
            words,
            score: 0,
            total: 0,
            offset,
            limit,
            rows: Vec::new(),
        }
    }

    fn row(
        &mut self,
        row: &TranscriptTurn,
        blocks: bool,
        iteration: Option<i64>,
        block: Option<i64>,
    ) {
        let turn = row.fields["position"].as_i64().unwrap_or_default();
        if !blocks {
            self.pieces(
                turn,
                None,
                "request",
                row.fields["request"].as_str().unwrap_or(""),
            );
            self.pieces(turn, None, "answer", &saved_answer(&row.fields));
            return;
        }
        for it in &row.iterations {
            let n = it["position"].as_i64().unwrap_or_default();
            if iteration.is_some_and(|p| p != n) {
                continue;
            }
            for (i, form) in it["forms"].as_array().into_iter().flatten().enumerate() {
                let i = i as i64 + 1;
                if block.is_some_and(|p| p != i) {
                    continue;
                }
                for (part, text) in [
                    ("code", form["src"].as_str()),
                    ("stdout", form["stdout"].as_str()),
                    (
                        "error",
                        form["error"].as_str().or(form["error"]["message"].as_str()),
                    ),
                ] {
                    if let Some(text) = text {
                        self.pieces(turn, Some((n, i)), part, text);
                    }
                }
            }
        }
    }

    fn pieces(&mut self, turn: i64, pos: Option<(i64, i64)>, part: &str, text: &str) {
        let mut at = 0;
        for mut line in text.split_inclusive(['\r', '\n']) {
            while !line.is_empty() {
                let cut = line.char_indices().nth(300).map_or(line.len(), |(i, _)| i);
                let (piece, rest) = line.split_at(cut);
                let low = piece.to_lowercase();
                let score = self
                    .words
                    .iter()
                    .filter(|w| low.contains(w.as_str()))
                    .count();
                if score > self.score {
                    self.score = score;
                    self.total = 0;
                    self.rows.clear();
                }
                if score > 0 && score == self.score {
                    if self.total >= self.offset
                        && self.total < self.offset.saturating_add(self.limit)
                    {
                        let mut row =
                            json!({"turn":turn,"part":part,"text":piece.trim(),"offset":at});
                        if let Some((it, b)) = pos {
                            row["iteration"] = json!(it);
                            row["block"] = json!(b);
                        }
                        self.rows.push(row);
                    }
                    self.total += 1;
                }
                at += piece.chars().count();
                line = rest;
            }
        }
    }

    fn finish(self, result: &mut Value, turns: i64) {
        result["search"] = json!({"words":self.words,"matched_words":self.score,"turns":turns});
        result["matches"] = json!(self.rows);
        result["match_count"] = json!(self.total);
        let next = self.offset.saturating_add(self.limit);
        result["next_offset"] = json!((next < self.total).then_some(next));
    }
}

fn status(turn: &Value) -> &str {
    match turn["status"].as_str() {
        Some("done" | "completed") => "done",
        Some("error" | "failed") => "error",
        Some("interrupted" | "cancelled") => "interrupted",
        _ => "running",
    }
}

fn saved_answer(turn: &Value) -> String {
    turn["content"]
        .as_array()
        .into_iter()
        .flatten()
        .filter_map(|block| {
            block["markdown"].as_str().or_else(|| {
                (block["type"] == "text")
                    .then(|| block["text"].as_str())
                    .flatten()
            })
        })
        .collect::<Vec<_>>()
        .join("\n")
}

fn index(row: &TranscriptTurn) -> Value {
    let x = &row.fields;
    let mut out = json!({"id":row.id,"position":x["position"],"iteration_count":row.iterations.len(),
        "status":status(x),"outcome":status(x)});
    if x["request_kind"] == "council" {
        out["request_kind"] = json!("council");
    }
    if let Some(request) = x["request"].as_str() {
        out["request_preview"] = json!(preview(request, 160));
    } else if x["request_kind"] != "council" {
        out["request_preview"] = Value::Null;
    }
    let answer = saved_answer(x);
    if !answer.trim().is_empty() {
        out["answer_preview"] = json!(preview(&answer, 160));
    }
    out
}

fn detail(row: &TranscriptTurn, offset: i64, limit: i64) -> Value {
    let x = &row.fields;
    let answer = saved_answer(x);
    let answer = (!answer.trim().is_empty()).then_some(answer);
    let length = answer.as_ref().map_or(0, |s| s.chars().count());
    let start = usize::try_from(offset).unwrap_or(usize::MAX).min(length);
    let end = (start + limit as usize).min(length);
    let slice = answer.map(|s| s.chars().skip(start).take(end - start).collect::<String>());
    let mut result = json!({"id":row.id,"position":x["position"],"status":status(x),"outcome":status(x),
        "answer":slice,"answer_chars":length,"answer_next_offset":(end<length).then_some(end),
        "iterations":row.iterations.iter().map(|it| {
            let mut item = json!({"position":it["position"],"status":status(it),
                "block_count":it["forms"].as_array().map_or(0,Vec::len)});
            let label = |key: &str| Some(format!("{}/{}",it[key]["provider"].as_str()?,it[key]["model"].as_str()?));
            let actual = label("llm_actual");
            let selected = label("llm_selected");
            if selected.is_some() && selected != actual { item["selected_model"] = json!(selected); }
            if actual.is_some() { item["model"] = json!(actual); }
            if let Some(error) = it["forms"].as_array().into_iter().flatten().find_map(|f| f["error"].as_str().or(f["error"]["message"].as_str())) {
                item["error"] = json!(preview(error,160));
            }
            item
        }).collect::<Vec<_>>()});
    if x["request_kind"] == "council" {
        result["request_kind"] = json!("council");
        if x["council"].is_object() {
            result["council"] = x["council"].clone();
        }
    } else {
        result["user_request"] = x["request"].clone();
    }
    result
}

fn current(row: &TranscriptTurn) -> Value {
    let x = &row.fields;
    let mut total = json!({});
    for key in [
        "input_tokens",
        "input_cache_read_tokens",
        "input_regular_tokens",
        "input_cache_write_tokens",
        "output_tokens",
        "output_reasoning_tokens",
        "total_cost",
    ] {
        if !x[key].is_null() {
            total[key] = x[key].clone();
        }
    }
    for key in ["provider", "model"] {
        if !x[key].is_null() {
            total[key] = x[key].clone();
        }
    }
    if let (Some(provider), Some(model)) = (x["provider"].as_str(), x["model"].as_str()) {
        total["provider_model"] = format!("{provider}/{model}").into();
    }
    let mut out = json!({"id":row.id,"position":x["position"],"status":status(x),"cost":total});
    if let Some(position) = row.iterations.last().and_then(|it| it["position"].as_i64()) {
        out["iteration"] = json!({"current":position});
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    fn error(pairs: &[(&str, &str)]) -> String {
        let fields = pairs
            .iter()
            .map(|(k, v)| ((*k).to_owned(), (*v).to_owned()))
            .collect();
        checked_view(&fields).unwrap_err().envelope().to_string()
    }

    #[test]
    fn blocks_page_the_iterations_of_a_selected_turn() {
        let mut row = TranscriptTurn {
            id: "t".into(),
            fields: json!({}),
            iterations: (1..=8).map(|p| json!({"position":p})).collect(),
        };
        let next = page_iterations(&mut row, 2, 3);
        assert_eq!(next, Some(5));
        assert_eq!(row.iterations.len(), 3);
        assert_eq!(row.iterations[0]["position"], 3);
    }

    #[test]
    fn view_errors_name_the_views_that_fit() {
        // Session e8c315b8 guessed views after both errors: neither named one.
        let wrong = error(&[("turn", "1"), ("iteration", "5")]);
        assert!(wrong.contains(r#"view=\"blocks\""#), "{wrong}");
        let unknown = error(&[("view", "iteration")]);
        for view in VIEWS {
            assert!(unknown.contains(view), "{unknown}");
        }
    }
}
