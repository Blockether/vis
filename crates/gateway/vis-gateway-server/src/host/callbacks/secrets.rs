//! The `secrets.*` host calls. A block lists and reads the secrets of its session; it
//! cannot store or delete one, so a model cannot unmask a value or plant one. No answer carries a value: only `secrets.get` returns one, to the
//! block that asked, and the boundary masks the block's own printed output.

use serde::Deserialize;
use serde_json::{Value, json};
use vis_contract::{foreign, secrets::SecretList};
use vis_gateway_core::{ApiError, Gateway, secrets::Secrets};
use vis_guest::runtime::Object;

use super::{GET_SECRET, LIST_SECRETS};

/// Start of every marker, as in `vis_secrets_masking::MARKER_PREFIX`. Text without
/// it names no secret, so a door does no work for it.
pub(in crate::host) const MARKER: &str = "[secret:";

/// Whether `text` names a secret that a door must put back.
pub(in crate::host) fn has_marker(text: &str) -> bool {
    text.contains(MARKER)
}

/// The arguments of `secrets.get`.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Named {
    #[serde(deserialize_with = "foreign::filled")]
    name: Option<String>,
}

pub(super) async fn call(
    gw: &Gateway,
    sid: &str,
    activation: &str,
    tool: &str,
    args: Object,
) -> Result<Value, ApiError> {
    match tool {
        LIST_SECRETS => {
            active(gw, sid, activation)?;
            let secrets = gw.with_secrets(sid, |secrets| secrets.list(sid)).await?;
            Ok(json!(SecretList { secrets }))
        }
        GET_SECRET => {
            active(gw, sid, activation)?;
            let Named { name } = foreign::view(args);
            let name = name.ok_or_else(invalid)?;
            let read = |secrets: &mut Secrets| {
                let value = secrets.value(sid, &name).map(str::to_owned);
                secrets.is_jailed(sid).then_some(value)
            };
            let Some(value) = gw.with_secrets(sid, read).await? else {
                return Err(ApiError::new(
                    403,
                    "secret-unjailed",
                    "A secret goes only into a jailed block, and the jail of this session is off.",
                ));
            };
            // Direct reads have no destination host to check.
            if gw.services().turns.injection_risk(sid) {
                return Err(ApiError::new(
                    403,
                    "secret-tainted",
                    "This turn cannot read secrets directly.",
                ));
            }
            Ok(value.map_or(Value::Null, Value::String))
        }
        _ => Err(invalid()),
    }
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
    let door = vis_gateway_core::secrets::Door { tool, hosts };
    let is_risky = gw.services().turns.injection_risk(sid);
    gw.with_secrets(sid, |secrets| secrets.restore(sid, text, door, is_risky))
        .await
        .map_err(|_| "Cannot read the secrets of this session.".to_owned())?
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
    use std::sync::Arc;
    use vis_guest::runtime::Object;

    use serde_json::json;
    use vis_gateway_core::{
        Config, Gateway, Ports,
        ports::Readiness,
        secrets::{SecretRow, Source},
        testing::{CountedIds, InlineSpawner, ManualClock, ready},
    };

    use super::{restore, restore_value};

    const SID: &str = "s";

    fn gateway() -> Gateway {
        gateway_with(Default::default())
    }

    fn gateway_with(services: vis_gateway_core::services::Services) -> Gateway {
        let gw = Gateway::with_services(
            Config::default(),
            Ports {
                clock: Arc::new(ManualClock::default()),
                random: Arc::new(CountedIds::default()),
                spawner: Arc::new(InlineSpawner),
            },
            Readiness::Ready,
            services,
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
        gw.secrets().lock().load(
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
        gw.secrets().lock().set_jailed(SID, true);
        gw
    }

    #[test]
    fn an_untrusted_result_closes_direct_reads_but_keeps_host_checks() {
        struct Restricted;
        impl vis_gateway_core::turns::Turns for Restricted {
            fn injection_risk(&self, sid: &str) -> bool {
                sid == SID
            }
            fn active_activation(&self, _: &str, _: &str) -> bool {
                true
            }
        }
        let gw = gateway_with(vis_gateway_core::services::Services {
            turns: Arc::new(Restricted),
            ..Default::default()
        });
        let pw = format!("{}PW]", super::MARKER);
        assert!(ready(restore(&gw, SID, &pw, "block", None)).is_err());
        let direct = ready(super::call(
            &gw,
            SID,
            "a",
            super::GET_SECRET,
            Object::from_iter([("name".into(), json!("PW"))]),
        ));
        assert!(direct.is_err());
        let gh = format!("{}GH]", super::MARKER);
        let good = ["api.github.com".to_owned()];
        assert_eq!(
            ready(restore(&gw, SID, &gh, "mcp:gh", Some(&good))).unwrap(),
            "ghp-long-value-1"
        );
    }

    #[test]
    fn a_closed_block_reads_no_names_of_secrets() {
        struct Block(bool);
        impl vis_gateway_core::turns::Turns for Block {
            fn active_activation(&self, _: &str, _: &str) -> bool {
                self.0
            }
        }
        let is_answered = |is_active| {
            let gw = gateway_with(vis_gateway_core::services::Services {
                turns: Arc::new(Block(is_active)),
                ..Default::default()
            });
            ready(super::call(
                &gw,
                SID,
                "a",
                super::LIST_SECRETS,
                Object::new(),
            ))
            .is_ok()
        };
        assert_eq!([true, false].map(is_answered), [true, false]);
    }

    #[test]
    fn a_block_outside_the_jail_gets_no_value() {
        let gw = gateway();
        gw.secrets().lock().set_jailed(SID, false);
        let code = format!("print('{}PW]')", super::MARKER);
        let error = ready(restore(&gw, SID, &code, "block", None)).unwrap_err();
        assert!(
            error.contains("jail") && !error.contains("long-password"),
            "{error}"
        );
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
    fn an_unknown_name_stays_as_text() {
        let gw = gateway();
        let text = "fixture: [secret:NOPE]";
        assert_eq!(ready(restore(&gw, SID, text, "block", None)).unwrap(), text);
    }
}
