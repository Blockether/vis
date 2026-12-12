//! The `secrets.*` host calls. A block lists, stores, deletes and reads the secrets
//! of its session. No answer carries a value: only `secrets.get` returns one, to the
//! block that asked, and the boundary masks the block's own printed output.

use serde_json::{Map, Value, json};
use vis_core::{
    ApiError, Gateway,
    secrets::{Origin, SecretError, SecretRow, Source},
};

use super::{DELETE_SECRET, GET_SECRET, LIST_SECRETS, SET_SECRET};

/// Start of every marker, as in `vis_secrets_masking::MARKER_PREFIX`. Text without
/// it names no secret, so a door does no work for it.
pub(in crate::host) const MARKER: &str = "[secret:";

/// Whether `text` names a secret that a door must put back.
pub(in crate::host) fn has_marker(text: &str) -> bool {
    text.contains(MARKER)
}

pub(super) async fn call(
    gw: &Gateway,
    sid: &str,
    activation: &str,
    tool: &str,
    args: Value,
) -> Result<Value, ApiError> {
    let fields = args.as_object().cloned().unwrap_or_default();
    let name = |key: &str| fields.get(key).and_then(Value::as_str);
    match tool {
        LIST_SECRETS => {
            only(&fields, &[])?;
            gw.secrets_load(sid).await?;
            Ok(json!({"secrets": gw.secrets().borrow().list(sid)}))
        }
        GET_SECRET => {
            only(&fields, &["name"])?;
            active(gw, sid, activation)?;
            let name = name("name").ok_or_else(invalid)?;
            gw.secrets_load(sid).await?;
            let value = gw.secrets().borrow().value(sid, name).map(str::to_owned);
            Ok(value.map_or(Value::Null, Value::String))
        }
        DELETE_SECRET => {
            only(&fields, &["name"])?;
            active(gw, sid, activation)?;
            let name = name("name").ok_or_else(invalid)?.to_owned();
            gw.secrets_load(sid).await?;
            let gone = gw
                .secrets()
                .borrow_mut()
                .delete(Some(sid), &name)
                .map_err(|e| refused(&e))?;
            if gone {
                gw.services()
                    .store
                    .secret_delete(Some(sid.to_owned()), name)
                    .await?;
            }
            Ok(json!(gone))
        }
        SET_SECRET => {
            only(&fields, &["name", "value", "kind", "scope", "hosts"])?;
            active(gw, sid, activation)?;
            let row = row(gw, sid, &fields)?;
            gw.secrets_load(sid).await?;
            gw.secrets()
                .borrow_mut()
                .put(row.clone())
                .map_err(|e| refused(&e))?;
            gw.secrets_announce(sid, vec![row.clone()], Origin::Tool)
                .await?;
            Ok(row.info())
        }
        _ => Err(invalid()),
    }
}

/// The row of one `secrets.set` call.
fn row(gw: &Gateway, sid: &str, fields: &Map<String, Value>) -> Result<SecretRow, ApiError> {
    let text = |key: &str| fields.get(key).and_then(Value::as_str);
    let name = text("name").ok_or_else(invalid)?;
    let value = text("value").ok_or_else(invalid)?;
    let kind = text("kind").unwrap_or("secret");
    if kind.is_empty() || kind.len() > 64 {
        return Err(invalid());
    }
    let global = match text("scope") {
        None | Some("session") => false,
        Some("global") => true,
        Some(_) => return Err(invalid()),
    };
    let hosts = match fields.get("hosts") {
        None | Some(Value::Null) => None,
        Some(Value::Array(items)) if items.len() <= 64 => Some(
            items
                .iter()
                .map(|item| {
                    item.as_str()
                        .filter(|host| (1..=253).contains(&host.len()))
                        .map(str::to_owned)
                        .ok_or_else(invalid)
                })
                .collect::<Result<Vec<_>, _>>()?,
        ),
        Some(_) => return Err(invalid()),
    };
    Ok(SecretRow {
        session: (!global).then(|| sid.to_owned()),
        name: name.to_owned(),
        kind: kind.to_owned(),
        source: Source::User,
        value: value.to_owned(),
        hosts,
        created_at: i64::try_from(gw.ports().clock.wall_ms()).unwrap_or(i64::MAX),
    })
}

/// Refuse a call that names a field it does not take.
fn only(fields: &Map<String, Value>, keys: &[&str]) -> Result<(), ApiError> {
    fields
        .keys()
        .all(|key| keys.contains(&key.as_str()))
        .then_some(())
        .ok_or_else(invalid)
}

/// Refuse a call that is not made by the active block of the session.
fn active(gw: &Gateway, sid: &str, activation: &str) -> Result<(), ApiError> {
    gw.services()
        .turns
        .active_activation(sid, activation)
        .then_some(())
        .ok_or_else(|| {
            ApiError::new(
                409,
                "inactive-session",
                "A secret call requires the active session block.",
            )
        })
}

fn invalid() -> ApiError {
    ApiError::new(400, "invalid-request", "Invalid secret arguments.")
}

/// The typed refusal of one secret call. The message names no value.
fn refused(error: &SecretError) -> ApiError {
    let kind = match error {
        SecretError::Invalid(_) => (400, "invalid-request"),
        SecretError::Config(_) => (409, "secret-config"),
        SecretError::Unknown(_) => (404, "secret-unknown"),
        SecretError::Host { .. } => (403, "secret-refused"),
        SecretError::Tainted(_) => (409, "secret-tainted"),
    };
    ApiError::new(kind.0, kind.1, error.to_string())
}

/// Put the values of the markers in `text` back, for a call through `tool` that reaches
/// `hosts` when the caller knows them. A secret with a host list keeps its marker
/// unless `hosts` are known and all in its list. The error names no value.
pub(in crate::host) async fn restore(
    gw: &Gateway,
    sid: &str,
    text: &str,
    tool: &str,
    hosts: Option<&[String]>,
) -> Result<String, String> {
    if !has_marker(text) {
        return Ok(text.to_owned());
    }
    gw.secrets_load(sid)
        .await
        .map_err(|_| "Cannot read the secrets of this session.".to_owned())?;
    let door = vis_core::secrets::Door { tool, hosts };
    gw.secrets()
        .borrow()
        .restore(sid, text, door, false)
        .map(|restored| restored.text)
        .map_err(|error| error.to_string())
}

/// Put the values back into every string of `value`, for a call through `tool`.
pub(in crate::host) async fn restore_value(
    gw: &Gateway,
    sid: &str,
    value: &mut Value,
    tool: &str,
    hosts: Option<&[String]>,
) -> Result<(), String> {
    match value {
        Value::String(text) => {
            if !has_marker(text) {
                return Ok(());
            }
            *text = restore(gw, sid, text, tool, hosts).await?;
            Ok(())
        }
        Value::Array(items) => {
            for item in items {
                Box::pin(restore_value(gw, sid, item, tool, hosts)).await?;
            }
            Ok(())
        }
        Value::Object(fields) => {
            for item in fields.values_mut() {
                Box::pin(restore_value(gw, sid, item, tool, hosts)).await?;
            }
            Ok(())
        }
        Value::Null | Value::Bool(_) | Value::Number(_) => Ok(()),
    }
}

#[cfg(test)]
mod tests {
    use std::rc::Rc;

    use serde_json::json;
    use vis_core::{
        Config, Gateway, Ports,
        ports::Readiness,
        secrets::{SecretRow, Source},
        testing::{CountedIds, InlineSpawner, ManualClock, ready},
    };

    use super::{restore, restore_value};

    const SID: &str = "s";

    fn gateway() -> Gateway {
        let gw = Gateway::new(
            Config::default(),
            Ports {
                clock: Rc::new(ManualClock::default()),
                random: Rc::new(CountedIds::default()),
                spawner: Rc::new(InlineSpawner),
            },
            Readiness::Ready,
        );
        let row = |name: &str, value: &str, hosts: Option<Vec<String>>| SecretRow {
            session: Some(SID.into()),
            name: name.into(),
            kind: "password".into(),
            source: Source::User,
            value: value.into(),
            hosts,
            created_at: 0,
        };
        gw.secrets().borrow_mut().load(
            SID,
            vec![
                row("PW", "long-password-1", None),
                row(
                    "GH",
                    "ghp-long-value-1",
                    Some(vec!["api.github.com".into()]),
                ),
            ],
        );
        gw
    }

    #[test]
    fn a_block_gets_the_value_back() {
        let gw = gateway();
        let code = "bash('psql -p [secret:PW]')";
        let back = ready(restore(&gw, SID, code, "block", None)).unwrap();
        assert_eq!(back, "bash('psql -p long-password-1')");
    }

    #[test]
    fn a_secret_with_hosts_reaches_only_its_hosts() {
        let gw = gateway();
        // A block can reach any host: the marker stays.
        let code = "token = '[secret:GH]'";
        assert_eq!(ready(restore(&gw, SID, code, "block", None)).unwrap(), code);
        let good = ["api.github.com".to_owned()];
        let mut args = json!({"auth": ["[secret:GH]"]});
        ready(restore_value(&gw, SID, &mut args, "mcp:gh", Some(&good))).unwrap();
        assert_eq!(args, json!({"auth": ["ghp-long-value-1"]}));
        let bad = ["evil.example".to_owned()];
        let mut args = json!({"auth": "[secret:GH]"});
        let error = ready(restore_value(&gw, SID, &mut args, "mcp:x", Some(&bad))).unwrap_err();
        assert!(
            error.contains("evil.example") && !error.contains("ghp-long"),
            "{error}"
        );
    }

    #[test]
    fn an_unknown_name_is_refused() {
        let gw = gateway();
        let error = ready(restore(&gw, SID, "[secret:NOPE]", "block", None)).unwrap_err();
        assert!(error.contains("NOPE"), "{error}");
    }
}
