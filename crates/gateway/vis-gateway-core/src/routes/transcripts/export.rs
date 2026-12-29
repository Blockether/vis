use super::*;
use crate::store::ArtifactBytes;
use serde::Serialize;
use std::{
    collections::{BTreeMap, BTreeSet},
    fmt::Write,
};
use vis_contract::{
    agents::Agent, base64::base64_encode, sessions::ModelPref, steps::StepBlock,
    turns::TurnAttachment, usage::UsageTotals,
};

const DATA: &str = "<script id=\"vis-transcript-data\" type=\"application/json\">null</script>";

/// One session as an export reads it.
struct Document {
    session: ExportedSession,
    usage: Option<UsageTotals>,
    turns: Vec<TranscriptTurn>,
    child_ids: Vec<String>,
    /// Its subagents, oldest first.
    agents: Vec<Agent>,
    files: BTreeMap<String, ArtifactBytes>,
}

#[derive(Serialize)]
struct ExportedSession {
    id: String,
    title: Option<String>,
    agent_name: &'static str,
    #[serde(skip_serializing_if = "Option::is_none")]
    root: Option<String>,
    model: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    model_pref: Option<ModelPref>,
}

/// The subagents of `turns`, oldest first. The first row of a subagent counts.
fn subagents(turns: &[TranscriptTurn], child_ids: &[String]) -> Vec<Agent> {
    let mut found = BTreeMap::new();
    for agent in turns.iter().flat_map(|turn| &turn.agents).flatten() {
        found.entry(agent.session_id.as_str()).or_insert(agent);
    }
    let mut agents: Vec<_> = found.into_iter().collect();
    agents.sort_by_key(|(id, agent)| {
        let place = child_ids.iter().position(|child| child == id);
        (agent.created_at, place.unwrap_or(usize::MAX))
    });
    agents.into_iter().map(|(_, agent)| agent.clone()).collect()
}

/// The bytes of every file of the steps, by `<iteration>/<index>`.
async fn files(
    g: &Gateway,
    id: &str,
    turns: &[TranscriptTurn],
) -> Result<BTreeMap<String, ArtifactBytes>, ApiError> {
    let steps = turns.iter().flat_map(|turn| &turn.steps);
    let rows: Vec<_> = steps.flat_map(|step| &step.attachments).flatten().collect();
    let mut files = BTreeMap::new();
    for row in rows {
        let Ok(index) = usize::try_from(row.index) else {
            continue;
        };
        let store = &g.services().store;
        let file = store.artifact_bytes(id.into(), row.iteration_id.clone(), index);
        if let Some(file) = file.await? {
            files.insert(format!("{}/{index}", row.iteration_id), file);
        }
    }
    Ok(files)
}

async fn document(g: &Gateway, id: &str, with_files: bool) -> Result<Option<Document>, ApiError> {
    let Some(facts) = sessions::lookup(g, id).await? else {
        return Ok(None);
    };
    let store = &g.services().store;
    let id = facts.session.id;
    let query = TranscriptQuery {
        attachments: if with_files {
            TranscriptAttachments::Full
        } else {
            TranscriptAttachments::Descriptors
        },
        ..Default::default()
    };
    let page = store.transcript(id.clone(), query).await?;
    let turns: Vec<_> = page.rows.into_iter().map(hydrate).collect();
    let child_ids = store.session_child_ids(id.clone()).await?;
    let files = if with_files {
        files(g, &id, &turns).await?
    } else {
        BTreeMap::new()
    };
    let usage = store.session_usage(id.clone()).await?;
    Ok(Some(Document {
        agents: subagents(&turns, &child_ids),
        session: ExportedSession {
            id,
            title: facts.session.title,
            agent_name: "Vis",
            root: facts.root,
            model: facts.session.model,
            model_pref: facts.session.model_pref,
        },
        usage,
        turns,
        child_ids,
        files,
    }))
}

pub(super) fn md<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, Param::Sid);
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
        let id = path_id(p, Param::Sid);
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
        let mut seen = BTreeSet::from([id.to_ascii_lowercase()]);
        let mut descendants = BTreeMap::new();
        let mut pending = VecDeque::from(data.child_ids.clone());
        let mut chunks = Chunks::default();
        let mut export = page(data, &mut chunks);
        while let Some(sid) = pending.pop_front() {
            if !seen.insert(sid.clone()) {
                continue;
            }
            if let Some(child) = document(g, &sid, true).await? {
                pending.extend(child.child_ids.iter().cloned());
                descendants.insert(sid, page(child, &mut chunks));
            }
        }
        export.descendants = Some(descendants);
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

/// A session in the JSON of the export page. `contract/fixtures/transcript-export.json` has one.
#[derive(Serialize)]
struct Page {
    session: ExportedSession,
    usage: Option<UsageTotals>,
    turns: Vec<TurnPage>,
    child_session_ids: Vec<String>,
    agents: Vec<Agent>,
    attachments: BTreeMap<String, FileChunk>,
    failed_tools: Vec<FailedTool>,
    /// The subagents at every depth. Only the exported session has them.
    #[serde(skip_serializing_if = "Option::is_none")]
    descendants: Option<BTreeMap<String, Self>>,
}

#[derive(Serialize)]
struct FileChunk {
    media_type: String,
    chunk: String,
}

fn page(document: Document, chunks: &mut Chunks) -> Page {
    let failed_tools = failed_tools(&document.turns);
    let turns = document.turns.into_iter();
    let turns = turns.map(|turn| turn_page(turn, chunks)).collect();
    let files = document.files.into_iter().map(|(key, file)| {
        let file = FileChunk {
            media_type: file.media_type,
            chunk: chunks.push(base64_encode(&file.bytes)),
        };
        (key, file)
    });
    Page {
        session: document.session,
        usage: document.usage,
        turns,
        child_session_ids: document.child_ids,
        agents: document.agents,
        attachments: files.collect(),
        failed_tools,
        descendants: None,
    }
}

/// A turn with chunks in place of its steps and of the bytes of its files.
#[derive(Serialize)]
struct TurnPage {
    /// Its files are below. It has no steps when a chunk has them.
    #[serde(flatten)]
    turn: TranscriptTurn,
    #[serde(skip_serializing_if = "Option::is_none")]
    steps_chunk: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    attachments: Option<Vec<TurnFile>>,
}

#[derive(Serialize)]
struct TurnFile {
    #[serde(flatten)]
    file: TurnAttachment,
    #[serde(skip_serializing_if = "Option::is_none")]
    chunk: Option<String>,
}

fn turn_page(mut turn: TranscriptTurn, chunks: &mut Chunks) -> TurnPage {
    let steps = std::mem::take(&mut turn.steps);
    let steps_chunk = (!steps.is_empty()).then(|| {
        let steps = canonical_json_str(&steps);
        let packed = miniz_oxide::deflate::compress_to_vec(steps.as_bytes(), 6);
        chunks.push(base64_encode(&packed))
    });
    let files = turn.attachments.take().map(|files| {
        let files = files.into_iter().map(|mut file| {
            let bytes = file.base64.value().filter(|bytes| !bytes.is_empty());
            let chunk = bytes.map(|bytes| chunks.push(bytes.clone()));
            if chunk.is_some() {
                file.base64 = Nullable::Absent;
            }
            TurnFile { file, chunk }
        });
        files.collect()
    });
    TurnPage {
        turn,
        steps_chunk,
        attachments: files,
    }
}

fn fill(template: &str, data: &impl Serialize, chunks: &str) -> Result<String, ApiError> {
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
    let json = canonical_json_str(data).replace('<', "\\u003c");
    Ok(format!(
        "{begin}<script id=\"vis-transcript-data\" type=\"application/json\">{json}</script>{chunks}{end}"
    ))
}

fn nonblank(text: &str) -> Option<&str> {
    Some(text).filter(|text| !text.trim().is_empty())
}

/// The code that a reader sees.
fn code(block: &StepBlock) -> &str {
    let shown = block.display_code.as_ref().or_else(|| block.code.value());
    shown.map_or("", |code| code.trim())
}

fn language(block: &StepBlock) -> &str {
    let named = block.display_language.as_deref().and_then(nonblank);
    named.unwrap_or("text")
}

/// A tool call of the model that failed.
#[derive(Debug, Serialize)]
struct FailedTool {
    turn_id: String,
    scope: String,
    /// The first line of the error.
    message: String,
    code: String,
    language: String,
}

fn failed_tools(turns: &[TranscriptTurn]) -> Vec<FailedTool> {
    let mut failed = Vec::new();
    for (index, turn) in (1..).zip(turns) {
        for block in turn.steps.iter().flat_map(|step| &step.blocks) {
            // Only a tool call of the model names its call.
            let call = block.tool_call_id.as_deref().and_then(nonblank);
            let (Some(_), Some(error)) = (call, &block.error) else {
                continue;
            };
            let scope = block.scope.as_deref().and_then(nonblank);
            failed.push(FailedTool {
                turn_id: turn.turn_id.to_string(),
                scope: scope.map_or_else(|| format!("t{index}"), str::to_owned),
                message: error.trim().lines().next().unwrap_or("").trim().to_owned(),
                code: code(block).to_owned(),
                language: language(block).to_owned(),
            });
        }
    }
    failed
}

mod markdown;
use markdown::markdown;

#[cfg(test)]
mod tests {
    use super::*;
    use crate::store::empty_turn;
    use serde_json::{Value, json};
    use vis_contract::{
        ids::{BlockId, StepId},
        steps::StepStatus,
    };

    fn block(index: u64) -> StepBlock {
        let id = BlockId::at(&StepId::at("a", 1), index);
        StepBlock::new(id, index, StepStatus::Done)
    }

    fn turn(id: &str, blocks: Vec<StepBlock>) -> TranscriptTurn {
        TranscriptTurn {
            steps: vec![Step::new(StepId::at(id, 1), 1, 1, StepStatus::Done, blocks)],
            ..empty_turn(id)
        }
    }

    /// A picture of a request with its bytes.
    fn picture(base64: &str) -> TurnAttachment {
        serde_json::from_value(json!({
            "id": "f", "source": "user", "tool_call_id": null, "position": 0, "kind": "image",
            "media_type": "image/png", "filename": null, "reference": null, "version": 1,
            "audience": "both", "storage_uri": null, "size": 3, "base64": base64,
            "transcription": null, "transcription_segments": null
        }))
        .unwrap()
    }

    fn document(title: &str, turns: Vec<TranscriptTurn>) -> Document {
        Document {
            session: ExportedSession {
                id: "s".into(),
                title: Some(title.into()),
                agent_name: "Vis",
                root: None,
                model: None,
                model_pref: None,
            },
            usage: None,
            turns,
            child_ids: Vec::new(),
            agents: Vec::new(),
            files: BTreeMap::new(),
        }
    }

    // User report: the export counts tool failures, so it must also list them.
    #[test]
    fn an_export_lists_each_tool_call_with_an_error_in_order() {
        let turns = [
            turn(
                "a",
                vec![
                    StepBlock {
                        tool_call_id: Some("c1".into()),
                        scope: Some("t1/i2".into()),
                        code: Nullable::Value("patch(path, edits)".into()),
                        error: Some("\npatch refused\nedit 3/3".into()),
                        ..block(0)
                    },
                    StepBlock {
                        tool_call_id: Some("c2".into()),
                        scope: Some("t1/i2".into()),
                        code: Nullable::Value("show()".into()),
                        stdout: Some("ok".into()),
                        ..block(1)
                    },
                    StepBlock {
                        scope: Some("t1/i3".into()),
                        error: Some("not a call of the model".into()),
                        ..block(2)
                    },
                ],
            ),
            turn(
                "b",
                vec![StepBlock {
                    tool_call_id: Some("c3".into()),
                    code: Nullable::Value("sleep(9)".into()),
                    display_language: Some("echo".into()),
                    error: Some("timed out".into()),
                    ..block(0)
                }],
            ),
        ];
        assert_eq!(
            json!(failed_tools(&turns)),
            json!([
                {"turn_id":"a","scope":"t1/i2","message":"patch refused","code":"patch(path, edits)","language":"text"},
                {"turn_id":"b","scope":"t2","message":"timed out","code":"sleep(9)","language":"echo"},
            ])
        );
    }

    #[test]
    fn export_chunks_restore_raw_deflate_steps_and_original_artifact_bytes() {
        let mut turn = turn("a", Vec::new());
        turn.steps[0].thinking = Some("One complete thought.".into());
        turn.attachments = Some(vec![picture("AQID")]);
        let steps = json!(turn.steps);
        let mut source = document("Files", vec![turn]);
        let file = ArtifactBytes {
            media_type: "image/png".into(),
            bytes: vec![1, 2, 3],
        };
        source.files.insert("iteration/0".into(), file);
        let mut chunks = Chunks::default();
        let doc = json!(page(source, &mut chunks));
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
            vis_contract::base64::base64_decode(chunk).expect("a base64 chunk")
        };
        let compressed = read(&doc["turns"][0]["steps_chunk"]);
        let raw = miniz_oxide::inflate::decompress_to_vec(&compressed).unwrap();
        assert_eq!(serde_json::from_slice::<Value>(&raw).unwrap(), steps);
        let artifact = &doc["attachments"]["iteration/0"]["chunk"];
        assert_eq!(read(artifact), [1, 2, 3]);
        let file = &doc["turns"][0]["attachments"][0];
        assert_eq!(file["chunk"], *artifact);
        assert!(file.get("base64").is_none());
    }

    #[test]
    fn embedded_data_and_chunks_cannot_add_script_tags() {
        let unsafe_text = "</script><script>window.pwned=1</script>";
        let mut turn = turn("a", Vec::new());
        turn.steps[0].assistant_prose = Some(unsafe_text.into());
        turn.attachments = Some(vec![picture(unsafe_text)]);
        let mut chunks = Chunks::default();
        let data = page(document(unsafe_text, vec![turn]), &mut chunks);
        let rendered = fill(DATA, &json!(data), &chunks.markup).unwrap();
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
