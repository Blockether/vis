//! The prompt audit: the parts of each system prompt, their audited baseline and the
//! decisions about them, in `.vis/prompt-audit` of the session root.

use super::common::*;
use super::sessions;
use crate::{
    ApiError, Body, Gateway, Method, Param, Params, Request, Response,
    http::unwritten,
    prompt_audit::{self as audit, ChangeRequest, Decision},
    services::{ApiFuture, AuditLedger, AuditWrite, PromptOptions},
    store::{ModelPin, NewSession, SessionFacts, SettingOwner},
    turns::{Call, Operation, Query, Submission},
};
use serde::{Deserialize, Deserializer, Serialize};
use serde_json::{Map, Value, json};
use std::collections::BTreeMap;
use vis_contract::{
    foreign,
    prompt::{
        PromptAudit, PromptAuditAccepted, PromptAuditAuditor, PromptAuditAuthor,
        PromptAuditDecision, PromptAuditPart, PromptAuditSent, PromptAuditVariant,
        PromptAuditVerdict, SessionPrompt,
    },
    sessions::SessionRole,
};

pub(super) const ROUTES: super::Area = &[
    (Method::Get, "/v1/sessions/:sid/prompt-audit", read),
    (
        Method::Post,
        "/v1/sessions/:sid/prompt-audit/decisions",
        decide,
    ),
    (
        Method::Post,
        "/v1/sessions/:sid/prompt-audit/decisions/:id/resolve",
        resolve,
    ),
    (
        Method::Post,
        "/v1/sessions/:sid/prompt-audit/accept",
        accept,
    ),
    (
        Method::Post,
        "/v1/sessions/:sid/prompt-audit/auditor",
        auditor,
    ),
    (Method::Post, "/v1/sessions/:sid/prompt-audit/send", send),
];

/// The setting of an audited session that names its auditor.
const AUDITOR: &str = "prompt_audit_auditor";

/// The audit is a developer tool: a release gateway does not serve it.
fn dev(g: &Gateway) -> Result<(), ApiError> {
    if g.config.kind == crate::BuildKind::Dev {
        Ok(())
    } else {
        Err(ApiError::new(
            404,
            "not-found",
            "the prompt audit needs a developer build",
        ))
    }
}

/// The audit of one session: its facts, its ledger, its auditor and the parts of
/// every variant.
struct Audit {
    facts: SessionFacts,
    ledger: AuditLedger,
    auditor: Option<String>,
    variants: Vec<PromptAuditVariant>,
}

impl Audit {
    fn part(&self, variant: &str, key: &str) -> Option<&PromptAuditPart> {
        audit::part(&self.variants, variant, key)
    }

    fn stale(&self, row: &Decision) -> bool {
        let part = self.part(&row.variant, &row.key);
        part.map(|part| part.digest.as_str()) != Some(row.digest.as_str())
    }

    /// The decisions of the ledger, oldest first.
    fn decisions(&self) -> Vec<Decision> {
        audit::folded(self.ledger.decisions.as_deref().unwrap_or_default())
    }

    /// The decisions on the wire, oldest first.
    fn decided(&self) -> Vec<PromptAuditDecision> {
        self.decisions()
            .iter()
            .map(|row| audit::decision(row, self.stale(row)))
            .collect()
    }

    fn body(self) -> PromptAudit {
        let decisions = self.decided();
        let open = decisions.iter().filter(|row| row.resolved.is_none());
        PromptAudit {
            root: self.facts.root.unwrap_or_default(),
            verdicts: PromptAuditVerdict::ALL.to_vec(),
            open: u64::try_from(open.count()).unwrap_or(u64::MAX),
            variants: self.variants,
            decisions,
            auditor: self.auditor.map(|id| PromptAuditAuditor {
                session_id: id.into(),
            }),
        }
    }
}

/// The body of a decision or of its closing note. A value of another type counts as absent.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Asked {
    #[serde(deserialize_with = "audit::text")]
    variant: String,
    #[serde(deserialize_with = "audit::text")]
    key: String,
    #[serde(deserialize_with = "audit::verdict")]
    verdict: Option<PromptAuditVerdict>,
    #[serde(deserialize_with = "audit::text")]
    note: String,
    #[serde(deserialize_with = "ids")]
    ids: Option<Vec<String>>,
}

/// The texts of a list. Nothing when there is no list.
fn ids<'de, D: Deserializer<'de>>(from: D) -> Result<Option<Vec<String>>, D::Error> {
    let Value::Array(ids) = Value::deserialize(from)? else {
        return Ok(None);
    };
    foreign::words(Value::Array(ids))
        .map(Some)
        .map_err(serde::de::Error::custom)
}

fn read<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let audit = load(g, req, &path_id(p, Param::Sid)).await?;
        answer(200, audit.body())
    })
}

fn decide<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let audit = load(g, req, &path_id(p, Param::Sid)).await?;
        let b: Asked = foreign::view(req.body_json().await?);
        let verdict = b
            .verdict
            .ok_or_else(|| invalid("verdict must be keep, rewrite, move or question"))?;
        let variant = required(b.variant, "variant must name a variant of this audit")?;
        let key = required(b.key, "key must name a part key")?;
        let part = audit.part(&variant, &key).ok_or_else(|| {
            ApiError::new(400, "unknown-part", "This audit has no such part.")
                .extra("variant", &variant)
                .extra("key", &key)
        })?;
        let row = Decision {
            id: crate::council::call_id(g)?,
            at: now(g),
            by: Some(by(req)),
            digest: part.digest.clone(),
            key,
            variant,
            verdict: Some(verdict),
            note: b.note,
            ..Decision::default()
        };
        g.services()
            .audit
            .audit_write(audit.facts.clone(), AuditWrite::Decision(line(&row)?))
            .await?;
        answer(200, audit::decision(&row, false))
    })
}

fn line(row: &impl Serialize) -> Result<String, ApiError> {
    vis_codec::json::to_string(row).map_err(unwritten)
}

fn resolve<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        dev(g)?;
        let id = path_id(p, Param::Id);
        let audit = load(g, req, &path_id(p, Param::Sid)).await?;
        let b: Asked = foreign::view(req.body_json().await?);
        let note = required(b.note, "note must say what closed the decision")?;
        let rows = audit.decisions().into_iter();
        let Some(mut row) = rows.into_iter().find(|row| row.id == id) else {
            return Err(ApiError::new(404, "unknown-decision", "Unknown decision.")
                .extra("decision_id", id)
                .public("Unknown decision."));
        };
        let write = line(&audit::Resolve {
            id: &id,
            note: &note,
            at: now(g),
        })?;
        row.resolved = Some(note);
        g.services()
            .audit
            .audit_write(audit.facts.clone(), AuditWrite::Decision(write))
            .await?;
        answer(200, audit::decision(&row, audit.stale(&row)))
    })
}

fn accept<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let audit = load(g, req, &path_id(p, Param::Sid)).await?;
        let b: Asked = foreign::view(req.body_json().await?);
        let doc = audit::baseline(&audit.variants, now(g), &b.note);
        // A person can read and edit the file.
        let doc = serde_json::to_string_pretty(&doc).map_err(unwritten)?;
        g.services()
            .audit
            .audit_write(audit.facts.clone(), AuditWrite::Baseline(doc))
            .await?;
        let names = audit.variants.into_iter().map(|row| row.variant);
        let variants = names.collect();
        answer(200, PromptAuditAccepted { variants })
    })
}

fn auditor<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        dev(g)?;
        let id = path_id(p, Param::Sid);
        let session = sessions::lookup(g, &id)
            .await?
            .ok_or_else(|| not_found("session", &id))?;
        let stored = stored_auditor(g, &session.session.id).await?;
        caller(req, &session, stored.as_deref())?;
        if let Some(id) = &stored
            && g.services().store.session_get(id.clone()).await?.is_some()
        {
            let session_id = id.as_str().into();
            return answer(200, PromptAuditAuditor { session_id });
        }
        let pin = match (&session.session.provider, &session.session.model) {
            (Some(provider), Some(model)) => Some(ModelPin {
                provider: provider.clone(),
                model: model.clone(),
            }),
            _ => None,
        };
        let input = g
            .services()
            .sessions
            .prepare(NewSession {
                root: session.root.clone(),
                project_id: session.session.project_id.clone(),
                channel: Some(session.session.channel.clone()),
                runtime_id: Some(session.session.runtime_id.clone()),
                external_id: Some(format!("prompt-audit:{}", session.session.id)),
                title: Some("Prompt audit".into()),
                model: pin.clone(),
                model_pref: pin,
                idempotency_key: Some(format!("prompt-audit:{}", session.session.id)),
                ..Default::default()
            })
            .await?;
        let created = g.services().store.session_create(input).await?;
        let auditor = created.facts.session.id.clone();
        if created.is_new {
            g.services().events.created(&created.facts);
            g.services().sessions.warm_prompt(&created.facts);
            set_role(g, &created.facts, &session.session.id).await?;
        }
        if stored.as_deref() != Some(auditor.as_str()) {
            set_auditor(g, &session.session.id, &auditor).await?;
        }
        let session_id = auditor.into();
        answer(200, PromptAuditAuditor { session_id })
    })
}

fn send<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let audit = load(g, req, &path_id(p, Param::Sid)).await?;
        let b: Asked = foreign::view(req.body_json().await?);
        let is_asked = |id: &String| b.ids.as_ref().is_none_or(|ids| ids.contains(id));
        let decided = audit.decided().into_iter();
        let open = decided.filter(|row| row.resolved.is_none() && is_asked(&row.id));
        let chosen: Vec<_> = open
            .map(|decision| {
                let part = audit.part(&decision.variant, &decision.key);
                ChangeRequest {
                    path: part.and_then(|part| part.path.clone()),
                    content: part.map(|part| part.content.clone()).unwrap_or_default(),
                    decision,
                }
            })
            .collect();
        if chosen.is_empty() {
            return Err(ApiError::new(
                400,
                "no-change-requests",
                "There is no open change request to send.",
            ));
        }
        let sid = audit.facts.session.id.clone();
        let mut request = audit::change_request(&sid, &chosen);
        if !b.note.is_empty() {
            request.push_str(&format!("\nNote from the person: {}\n", b.note));
        }
        let count = chosen.len();
        let reply = g
            .services()
            .turns
            .call(Call {
                op: Operation::Submit(Box::new(Submission {
                    request,
                    display_request: Some(format!("Prompt audit: apply {count} change request(s)")),
                    ..Default::default()
                })),
                session: audit.facts.clone(),
                turn_id: String::new(),
                query: Query::for_request(req),
            })
            .await?;
        let Body::Bytes(bytes) = reply.body else {
            return Err(ApiError::new(502, "invalid-reply", "Cannot read the turn."));
        };
        let turn: PromptAuditSent = serde_json::from_slice(&bytes)
            .map_err(|_| ApiError::new(502, "invalid-reply", "Cannot read the turn."))?;
        answer(202, turn)
    })
}

/// Load the audit of a session: its ledger and every variant of its prompt.
async fn load(g: &Gateway, req: &Request, id: &str) -> Result<Audit, ApiError> {
    dev(g)?;
    let facts = sessions::lookup(g, id)
        .await?
        .ok_or_else(|| not_found("session", id))?;
    let ledger = g.services().audit.audit_read(facts.clone()).await?;
    let owner = SettingOwner::Session(facts.session.id.clone());
    let settings = g.services().store.settings_read(owner).await?;
    let auditor = settings
        .get(AUDITOR)
        .and_then(Value::as_str)
        .map(str::to_owned);
    caller(req, &facts, auditor.as_deref())?;
    let base = baseline(&ledger);
    let variants = variants(g, &facts, &base).await?;
    Ok(Audit {
        facts,
        ledger,
        auditor,
        variants,
    })
}

/// The audited variants of the ledger by their names, empty when the project has none.
fn baseline(ledger: &AuditLedger) -> Map<String, Value> {
    let text = ledger.baseline.as_deref();
    text.and_then(|text| serde_json::from_str(text).ok())
        .unwrap_or_default()
}

/// Every runtime as leader and as subagent, for the interactive flag of the session.
/// The runtime of the session as leader comes first.
async fn variants(
    g: &Gateway,
    facts: &SessionFacts,
    base: &Map<String, Value>,
) -> Result<Vec<PromptAuditVariant>, ApiError> {
    let first = rendered(g, facts, PromptOptions::default()).await?;
    let mut runtimes = vec![&first.runtime.id];
    for id in &first.runtimes {
        if !runtimes.contains(&id) {
            runtimes.push(id);
        }
    }
    let mut out = Vec::new();
    for (index, runtime) in runtimes.into_iter().enumerate() {
        for &audience in SessionRole::ALL {
            let name = audit::variant(runtime, audience, first.interactive);
            let audited = base.get(&name).map(foreign::view).unwrap_or_default();
            if index == 0 && audience == SessionRole::Leader {
                out.push(audit::snapshot(&first, &audited));
                continue;
            }
            let options = PromptOptions {
                runtime: Some(runtime.clone()),
                audience: Some(audience),
                interactive: Some(first.interactive),
            };
            let prompt = rendered(g, facts, options).await?;
            out.push(audit::snapshot(&prompt, &audited));
        }
    }
    Ok(out)
}

async fn rendered(
    g: &Gateway,
    facts: &SessionFacts,
    options: PromptOptions,
) -> Result<SessionPrompt, ApiError> {
    let reply = g
        .services()
        .sessions
        .prompt(facts.clone(), options)
        .await?
        .ok_or_else(|| not_found("session", &facts.session.id))?;
    serde_json::from_slice(&reply.json)
        .map_err(|_| ApiError::new(500, "internal-error", "Cannot read the prompt."))
}

/// A runtime or an extension passes its bound session. It may read and write the audit
/// of that session and of the session that it audits.
fn caller(req: &Request, facts: &SessionFacts, auditor: Option<&str>) -> Result<(), ApiError> {
    let Some(caller) = req.agent_session() else {
        return Ok(());
    };
    if caller == facts.session.id || auditor == Some(caller) {
        return Ok(());
    }
    let message = "Use the prompt audit of your own session, or of the session that you audit.";
    Err(ApiError::new(403, "forbidden-session", message).public(message))
}

/// The current time in Unix seconds. The ledger keeps no milliseconds.
fn now(g: &Gateway) -> i64 {
    let seconds = g.ports().clock.wall_ms().saturating_div(1000);
    i64::try_from(seconds).unwrap_or(i64::MAX)
}

/// A call of a runtime or an extension bound to a session is a call of an agent.
fn by(req: &Request) -> PromptAuditAuthor {
    if req.agent_session().is_some() {
        PromptAuditAuthor::Agent
    } else {
        PromptAuditAuthor::Human
    }
}

/// The text of a body field, refused when it is missing.
fn required(text: String, why: &'static str) -> Result<String, ApiError> {
    if text.is_empty() {
        return Err(invalid(why));
    }
    Ok(text)
}

/// The role of the auditor session, in its own system prompt.
fn role_text(id: &str) -> String {
    format!(
        "You are the prompt auditor of session {id}. You help the person judge the system prompt \
         of that session: which parts it holds, who owns each one, its size and its history.\n\n\
         Read the audit with GET /v1/sessions/{id}/prompt-audit. It holds every variant (a \
         runtime, a role and the interactive flag), each part with its owner, its tokens, its \
         digest, its text and its status against the audited baseline.\n\n\
         Record what the person decides with POST /v1/sessions/{id}/prompt-audit/decisions and \
         the body {{\"variant\", \"key\", \"verdict\", \"note\"}}. The verdicts are keep, rewrite, \
         move and question. Close a decision only when the change is in the code: POST \
         /v1/sessions/{id}/prompt-audit/decisions/<id>/resolve and the body \
         {{\"note\": \"done in <sha>\"}}.\n\n\
         Answer short. Ask before you change prompt text. The person sends the open change \
         requests to the agent from the same panel."
    )
}

/// The auditor of a session, from the settings of that session.
async fn stored_auditor(g: &Gateway, sid: &str) -> Result<Option<String>, ApiError> {
    let settings = g
        .services()
        .store
        .settings_read(SettingOwner::Session(sid.to_owned()))
        .await?;
    Ok(settings
        .get(AUDITOR)
        .and_then(Value::as_str)
        .map(str::to_owned))
}

/// Name the auditor of a session in the settings of that session.
async fn set_auditor(g: &Gateway, sid: &str, auditor: &str) -> Result<(), ApiError> {
    let owner = SettingOwner::Session(sid.to_owned());
    let expected = g.services().store.settings_read(owner.clone()).await?;
    let mut changes = BTreeMap::new();
    changes.insert(AUDITOR.to_owned(), Some(json!(auditor)));
    g.services()
        .store
        .settings_write(owner, expected, changes)
        .await?;
    Ok(())
}

/// Put the role of the auditor in the session settings, so that it is part of the prompt.
/// `audited` is the session whose prompt the auditor judges.
async fn set_role(g: &Gateway, facts: &SessionFacts, audited: &str) -> Result<(), ApiError> {
    let owner = SettingOwner::Session(facts.session.id.clone());
    let expected = g.services().store.settings_read(owner.clone()).await?;
    let mut changes = BTreeMap::new();
    changes.insert("system_prompt".to_owned(), Some(json!(role_text(audited))));
    g.services()
        .store
        .settings_write(owner, expected, changes)
        .await?;
    Ok(())
}
