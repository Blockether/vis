use super::*;
use std::{
    collections::{BTreeMap, BTreeSet},
    fmt::Write,
};
use vis_codec::base64::base64_encode;

const DATA: &str = "<script id=\"vis-transcript-data\" type=\"application/json\">null</script>";

async fn document(g: &Gateway, id: &str, with_files: bool) -> Result<Option<Value>, ApiError> {
    let Some(facts) = sessions::lookup(g, id).await? else {
        return Ok(None);
    };
    let soul = sessions::soul(g, &facts);
    let fields = ["id", "title", "agent_name", "root", "model", "model_pref"];
    let session: serde_json::Map<_, _> = fields
        .into_iter()
        .filter_map(|k| soul.get(k).map(|v| (k.into(), v.clone())))
        .collect();
    let store = &g.services().store;
    let id = facts.session.id;
    let page = store
        .transcript(
            id.clone(),
            TranscriptQuery {
                attachments: if with_files {
                    TranscriptAttachments::Full
                } else {
                    TranscriptAttachments::Descriptors
                },
                ..Default::default()
            },
        )
        .await?;
    let turns: Vec<_> = page.rows.into_iter().map(|t| hydrate(t, None)).collect();
    let child_ids = store.session_child_ids(id.clone()).await?;
    let order: BTreeMap<_, _> = child_ids
        .iter()
        .enumerate()
        .map(|(i, id)| (id.as_str(), i))
        .collect();
    let mut agents = BTreeMap::new();
    let mut files = BTreeMap::new();
    for turn in &turns {
        for agent in array(&turn["agents"]) {
            let Some(id) = agent["session_id"].as_str() else {
                continue;
            };
            agents.entry(id).or_insert(agent);
        }
        if !with_files {
            continue;
        }
        for step in array(&turn["steps"]) {
            for descriptor in array(&step["attachments"]) {
                let Some(iid) = descriptor["iteration_id"].as_str() else {
                    continue;
                };
                let Some(index) = descriptor["index"]
                    .as_u64()
                    .and_then(|i| usize::try_from(i).ok())
                else {
                    continue;
                };
                if let Some(file) = store.artifact_bytes(id.clone(), iid.into(), index).await? {
                    files.insert(
                        format!("{iid}/{index}"),
                        json!({"media_type":file.media_type,"base64":base64_encode(&file.bytes)}),
                    );
                }
            }
        }
    }
    let mut agents: Vec<_> = agents.into_values().collect();
    agents.sort_by_key(|a| {
        (
            a["created_at"].as_i64().unwrap_or_default(),
            a["session_id"]
                .as_str()
                .and_then(|id| order.get(id))
                .copied()
                .unwrap_or(usize::MAX),
        )
    });
    let usage = store.session_usage(id).await?.map(sessions::usage_metrics);
    Ok(Some(
        json!({"session":session,"usage":usage,"turns":turns,"child_session_ids":child_ids,"agents":agents,"attachments":files}),
    ))
}

pub(super) fn md<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, "sid");
        let data = document(g, &id, false)
            .await?
            .ok_or_else(|| not_found("session", &id))?;
        Ok(Response::bytes(
            200,
            "text/markdown; charset=utf-8",
            markdown(&data).into_bytes(),
        ))
    })
}

pub(super) fn html<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, "sid");
        if !valid_uuid(&id) {
            return Err(not_found("session", &id));
        }
        let reason = "HTML export needs the Vis web app. Export Markdown or a snapshot.";
        let template = g
            .services()
            .sessions
            .transcript_template()
            .await?
            .ok_or_else(|| ApiError::new(503, "web_app_missing", reason).public(reason))?;
        let data = document(g, &id, true)
            .await?
            .ok_or_else(|| not_found("session", &id))?;
        let mut pending = VecDeque::new();
        let mut seen = BTreeSet::from([id.to_ascii_lowercase()]);
        let mut descendants = BTreeMap::new();
        pending.extend(
            array(&data["child_session_ids"])
                .iter()
                .filter_map(Value::as_str)
                .map(str::to_owned),
        );
        let mut chunks = Chunks::default();
        let mut export = page(data, &mut chunks);
        while let Some(sid) = pending.pop_front() {
            if !seen.insert(sid.clone()) {
                continue;
            }
            if let Some(child) = document(g, &sid, true).await? {
                pending.extend(
                    array(&child["child_session_ids"])
                        .iter()
                        .filter_map(Value::as_str)
                        .map(str::to_owned),
                );
                descendants.insert(sid, page(child, &mut chunks));
            }
        }
        export["descendants"] = json!(descendants);
        let html = fill(&template, &export, &chunks.markup)?;
        Ok(Response::bytes(
            200,
            "text/html; charset=utf-8",
            html.into_bytes(),
        ))
    })
}

#[derive(Default)]
struct Chunks {
    ids: BTreeMap<String, String>,
    markup: String,
}

impl Chunks {
    fn push(&mut self, data: String) -> String {
        if let Some(id) = self.ids.get(&data) {
            return id.clone();
        }
        let id = format!("vis-chunk-{}", self.ids.len() + 1);
        // Attachments are also read from the database, not assumed to be safe markup.
        let safe = data
            .bytes()
            .all(|c| c.is_ascii_alphanumeric() || matches!(c, b'+' | b'/' | b'='));
        let _ = write!(
            self.markup,
            "<script type=\"application/octet-stream\" id=\"{id}\">{}</script>",
            if safe { &data } else { "" }
        );
        self.ids.insert(data, id.clone());
        id
    }
}

fn page(mut data: Value, chunks: &mut Chunks) -> Value {
    data["failed_tools"] = json!(failed_tools(array(&data["turns"])));
    if let Some(turns) = data["turns"].as_array_mut() {
        for turn in turns {
            if !array(&turn["steps"]).is_empty()
                && let Some(map) = turn.as_object_mut()
                && let Some(steps) = map.remove("steps")
            {
                let bytes = vis_codec::wire::canonical_json_str(&steps);
                let encoded =
                    base64_encode(&miniz_oxide::deflate::compress_to_vec(bytes.as_bytes(), 6));
                map.insert("steps_chunk".into(), json!(chunks.push(encoded)));
            }
            if let Some(attachments) = turn.get_mut("attachments").and_then(Value::as_array_mut) {
                for att in attachments {
                    if let Some(encoded) = att["base64"].as_str().filter(|s| !s.is_empty()) {
                        let chunk = chunks.push(encoded.into());
                        if let Some(fields) = att.as_object_mut() {
                            fields.remove("base64");
                            fields.insert("chunk".into(), json!(chunk));
                        }
                    }
                }
            }
        }
    }
    if let Some(files) = data["attachments"].as_object_mut() {
        for file in files.values_mut() {
            *file = json!({"media_type":file["media_type"],"chunk":chunks.push(string(&file["base64"]).into())});
        }
    }
    data
}

fn fill(template: &str, data: &Value, chunks: &str) -> Result<String, ApiError> {
    let bad = || {
        ApiError::new(
            500,
            "internal-error",
            "The HTML export page has no single transcript data element.",
        )
    };
    let (begin, end) = template.split_once(DATA).ok_or_else(bad)?;
    if end.contains(DATA) {
        return Err(bad());
    }
    let json = vis_codec::wire::canonical_json_str(data).replace('<', "\\u003c");
    Ok(format!(
        "{begin}<script id=\"vis-transcript-data\" type=\"application/json\">{json}</script>{chunks}{end}"
    ))
}

fn array(value: &Value) -> &[Value] {
    value.as_array().map_or(&[], Vec::as_slice)
}
fn string(value: &Value) -> &str {
    value.as_str().unwrap_or_default()
}
fn nonblank(value: &Value) -> Option<&str> {
    value.as_str().filter(|v| !v.trim().is_empty())
}

fn form_code(form: &Value) -> &str {
    ["display_code", "code", "source", "src"]
        .into_iter()
        .find_map(|k| form[k].as_str())
        .unwrap_or_default()
        .trim()
}

fn error_text(error: &Value) -> String {
    error
        .as_str()
        .or_else(|| error["message"].as_str())
        .map_or_else(|| vis_codec::wire::canonical_json_str(error), str::to_owned)
}

fn failed_tools(turns: &[Value]) -> Vec<Value> {
    let mut failed = Vec::new();
    for (i, turn) in turns.iter().enumerate() {
        for step in array(&turn["steps"]) {
            for form in array(&step["blocks"]) {
                // Only a tool call of the model names its call.
                if nonblank(&form["tool_call_id"]).is_none() || form["error"].is_null() {
                    continue;
                }
                let error = error_text(&form["error"]);
                let message = error
                    .lines()
                    .map(str::trim)
                    .find(|s| !s.is_empty())
                    .unwrap_or_default();
                let scope =
                    nonblank(&form["scope"]).map_or_else(|| format!("t{}", i + 1), str::to_owned);
                let language = nonblank(&form["display_language"]).unwrap_or("python");
                failed.push(json!({"turn_id":turn["turn_id"],"scope":scope,"message":message,"code":form_code(form),"language":language}));
            }
        }
    }
    failed
}

mod markdown;
use markdown::markdown;

#[cfg(test)]
mod tests {
    use super::*;

    // User report: the export counts tool failures, so it must also list them.
    #[test]
    fn an_export_lists_each_tool_call_with_an_error_in_order() {
        let turns = json!([
            {"turn_id":"a","steps":[{"blocks":[
                {"tool_call_id":"c1","scope":"t1/i2","code":"patch(path, edits)",
                 "error":{"message":"\npatch refused\nedit 3/3"}},
                {"tool_call_id":"c2","scope":"t1/i2","code":"show()","stdout":"ok"},
                {"scope":"t1/i3","error":"not a call of the model"},
            ]}]},
            {"turn_id":"b","steps":[{"blocks":[
                {"tool_call_id":"c3","code":"sleep(9)","display_language":"rust","error":"timed out"},
            ]}]},
        ]);
        assert_eq!(
            json!(failed_tools(turns.as_array().unwrap())),
            json!([
                {"turn_id":"a","scope":"t1/i2","message":"patch refused","code":"patch(path, edits)","language":"python"},
                {"turn_id":"b","scope":"t2","message":"timed out","code":"sleep(9)","language":"rust"},
            ])
        );
    }

    #[test]
    fn export_chunks_restore_raw_deflate_steps_and_original_artifact_bytes() {
        let steps = json!([{"id":"iteration","thinking":"One complete thought."}]);
        let source = json!({"turns":[{"steps":steps,"attachments":[{"base64":"AQID"}]}],
            "attachments":{"iteration/0":{"media_type":"image/png","base64":"AQID"}}});
        let mut chunks = Chunks::default();
        let doc = page(source, &mut chunks);
        let html = fill(DATA, &doc, &chunks.markup).unwrap();
        let read = |key: &Value| {
            let id = key.as_str().unwrap();
            let tag = format!("<script type=\"application/octet-stream\" id=\"{id}\">");
            let chunk = html
                .split_once(&tag)
                .unwrap()
                .1
                .split_once("</script>")
                .unwrap()
                .0;
            vis_codec::base64::base64_decode(chunk).expect("a base64 chunk")
        };
        let compressed = read(&doc["turns"][0]["steps_chunk"]);
        let raw = miniz_oxide::inflate::decompress_to_vec(&compressed).unwrap();
        assert_eq!(serde_json::from_slice::<Value>(&raw).unwrap(), steps);
        let artifact = &doc["attachments"]["iteration/0"]["chunk"];
        assert_eq!(read(artifact), [1, 2, 3]);
        assert_eq!(doc["turns"][0]["attachments"][0]["chunk"], *artifact);
    }

    #[test]
    fn embedded_data_and_chunks_cannot_add_script_tags() {
        let unsafe_text = "</script><script>window.pwned=1</script>";
        let data = json!({"turns":[{"steps":[{"assistant_prose": unsafe_text}],"attachments":[{"base64":unsafe_text}]}], "session":{"title":unsafe_text}});
        let mut chunks = Chunks::default();
        let rendered = fill(DATA, &page(data, &mut chunks), &chunks.markup).unwrap();
        assert_eq!(rendered.matches("<script").count(), 3);
        assert!(!rendered.contains(unsafe_text));
        let content = rendered
            .trim_start_matches("<script id=\"vis-transcript-data\" type=\"application/json\">");
        let (json, _) = content.split_once("</script>").unwrap();
        assert!(!json.contains('<'));
        assert_eq!(
            serde_json::from_str::<Value>(json).unwrap()["session"]["title"],
            unsafe_text
        );
        assert!(fill("", &Value::Null, "").is_err());
        assert!(fill(&DATA.repeat(2), &Value::Null, "").is_err());
    }
}
