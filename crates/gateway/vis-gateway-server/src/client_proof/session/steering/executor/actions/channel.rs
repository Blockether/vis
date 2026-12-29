//! Only an authenticated host with a live offer can dispatch. No listener.
use super::{Admissions, Chat, Client, Desk, Invalid, Mention, Offer, Sha256, Stamp};
use crate::client_proof::portal::hex;
use vis_contract::space_agent::{
    SpaceAgentAccepted as Accepted, SpaceAgentAsk as Ask, SpaceAgentEntry, SpaceAgentOffer,
};
use vis_store_sqlite::spaces::chat::agent::Entry;

fn audience(space: &str, stamps: &[Stamp]) -> Vec<String> {
    let mut ids: Vec<_> = stamps
        .iter()
        .map(|stamp| {
            hex(&Sha256::new()
                .chain_update(b"vis:space-reader\0")
                .chain_update(space.as_bytes())
                .chain_update(stamp)
                .finalize())
        })
        .collect();
    ids.sort();
    ids
}
fn number(id: i64) -> Result<u64, Invalid> {
    if !(1..=9_007_199_254_740_991).contains(&id) {
        return Err(Invalid);
    }
    u64::try_from(id).map_err(|_| Invalid)
}
// Generated records decode known fields. Reject sequences, unknown keys and
// explicit nulls too. The typed decode rejects duplicate known fields.
fn read<T: serde::de::DeserializeOwned>(bytes: &[u8], allowed: &[&str]) -> Result<T, Invalid> {
    use std::collections::BTreeMap;
    if bytes.len() > 64 * 1024 {
        return Err(Invalid);
    }
    let fields: BTreeMap<String, Option<serde::de::IgnoredAny>> =
        serde_json::from_slice(bytes).map_err(|_| Invalid)?;
    if fields
        .iter()
        .any(|(key, value)| value.is_none() || !allowed.contains(&key.as_str()))
    {
        return Err(Invalid);
    }
    serde_json::from_slice(bytes).map_err(|_| Invalid)
}
fn ask(bytes: &[u8]) -> Result<Ask, Invalid> {
    let q: Ask = read(bytes, &["scope", "space", "agent", "question", "message"])?;
    if q.question.trim().is_empty() || q.question.chars().count() > 4096 {
        return Err(Invalid);
    }
    Ok(q)
}

impl Offer {
    pub(crate) fn view(&self) -> Result<SpaceAgentOffer, Invalid> {
        let t = self.target();
        let space = t.space.as_str();
        Ok(SpaceAgentOffer {
            scope: hex(&t.scope),
            space: space.into(),
            agent: hex(&t.agent),
            audience: audience(space, self.audience()),
            message: t.message.map(number).transpose()?,
        })
    }
    pub(crate) fn matches_question(&self, bytes: &[u8]) -> Result<Ask, Invalid> {
        let q = ask(bytes)?;
        let view = self.view()?;
        if q.scope != view.scope
            || q.space != view.space
            || q.agent != view.agent
            || q.message != view.message
        {
            return Err(Invalid);
        }
        Ok(q)
    }
    pub(crate) fn receive<R: Admissions>(
        self,
        desk: &mut Desk<'_, R>,
        chat: &Chat,
        sender: &Client<'_, R>,
        bytes: &[u8],
    ) -> Result<(Mention, Accepted), Invalid> {
        let q = self.matches_question(bytes)?;
        let target = self.target().clone();
        let mention = self.ask(desk, chat, sender, &target, &q.question)?;
        Ok((
            mention,
            Accepted {
                scope: q.scope,
                space: q.space,
                accepted: true,
            },
        ))
    }
}

/// Project only authorized history rows. A person's display name is never provenance.
pub(crate) fn entry(row: Entry) -> Result<Option<SpaceAgentEntry>, Invalid> {
    match row {
        Entry::Person(_) => Ok(None),

        Entry::Agent {
            id,
            agent,
            body,
            files,
            ..
        } => Ok(Some(SpaceAgentEntry {
            id: number(id)?,
            agent: hex(&agent),
            files: if files.is_empty() {
                None
            } else {
                Some(
                    files
                        .into_iter()
                        .map(|file| {
                            Ok(vis_contract::space_agent::SpaceAgentFile {
                                name: file.name,
                                media_type: file.media_type,
                                size: file.size.try_into().map_err(|_| Invalid)?,
                            })
                        })
                        .collect::<Result<Vec<_>, Invalid>>()?,
                )
            },
            body,
        })),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[derive(serde::Deserialize)]
    struct Exchange {
        offer: SpaceAgentOffer,
        ask: Ask,

        accepted: Accepted,
        entry: SpaceAgentEntry,
    }
    #[test]
    fn private_space_question_limits() {
        #[derive(serde::Deserialize)]
        struct Case {
            text: String,
            repeat: usize,
            valid: bool,
        }
        #[derive(serde::Deserialize)]
        struct Limits {
            questions: Vec<Case>,
        }
        let limits: Limits = serde_json::from_str(include_str!(
            "../../../../../../../../../contract/fixtures/space-agent-limits.json"
        ))
        .unwrap();
        let mut fixture: Exchange = serde_json::from_str(include_str!(
            "../../../../../../../../../contract/fixtures/space-agent.json"
        ))
        .unwrap();
        for case in limits.questions {
            fixture.ask.question = case.text.repeat(case.repeat);
            let bytes = vis_codec::json::to_vec(&fixture.ask).unwrap();
            assert_eq!(ask(&bytes).is_ok(), case.valid);
        }
    }
    #[test]
    fn private_space_exchange_rejects_authority_fields() {
        let fixture: Exchange = serde_json::from_str(include_str!(
            "../../../../../../../../../contract/fixtures/space-agent.json"
        ))
        .unwrap();
        let bytes = vis_codec::json::to_vec(&fixture.ask).unwrap();
        let question = ask(&bytes).unwrap();
        assert_eq!(fixture.offer.scope, question.scope);
        assert_eq!(fixture.accepted.scope, question.scope);
        assert_eq!(fixture.offer.message, question.message);

        assert_eq!(fixture.entry.agent, question.agent);
        assert!(
            ask(br#"{"scope":"x","agent":"a","space":"s","question":"q","session":"private"}"#)
                .is_err()
        );
        assert!(
            ask(br#"{"scope":"x","agent":"a","space":"s","question":"q","message":null}"#).is_err()
        );
        assert!(
            ask(br#"{"scope":"x","agent":"a","space":"s","question":"q","question":"r"}"#).is_err()
        );
    }
}
