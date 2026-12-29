//! Private, single-call executor. The host chooses the bare provider and model
//! for this exact scope. No session driver, command parsing, tools or transcript.
pub(crate) mod actions;
use super::{
    Admissions, Client, Desk, Invalid, Phase, Run, Stop,
    delivery::{Delivery, Destination, Permit},
};
use std::{future::poll_fn, sync::Arc, task::Poll};
use vis_engine::{
    driver::{self, CallRequest, Provider, ProviderFrame},
    transcript::text_message,
};
use vis_gateway_core::Gateway;
use vis_llm_providers::canonical::{CanonicalRequest, Content, FinishReason, Role, ToolChoice};

#[derive(Clone, Copy)]
pub(crate) struct Model<'a> {
    pub gateway: &'a Arc<Gateway>,
    pub provider: &'a dyn Provider,
    pub runtime: &'a str,
    pub provider_id: &'a str,
    pub account: Option<&'a str>,
    pub name: &'a str,
    /// The host must clear the exact bytes for this operation. Secret masking
    /// alone cannot authorize opaque or compressed files. No default allow.
    pub permits_generated:
        &'a (dyn Fn([u8; 32], &vis_store_sqlite::spaces::chat::File) -> bool + Sync),
    pub accepts: &'a (dyn Fn(&str) -> bool + Sync),
}

// Pin first: the credential or the absolute deadline can expire while waiting.
fn handoff<P, T>(
    pin: impl FnOnce() -> Result<P, Invalid>,
    current: &dyn Fn() -> bool,
    deadline: tokio::time::Instant,
    work: impl FnOnce() -> T,
) -> Result<T, Invalid> {
    let _guard = pin()?;
    if !current() || tokio::time::Instant::now() >= deadline {
        return Err(Invalid);
    }
    Ok(work())
}

struct Vault {
    gateway: Arc<Gateway>,
    revision: u64,
}
impl Vault {
    fn pin(
        &self,
        sid: &str,
    ) -> Result<vis_codec::lock::Guard<'_, vis_gateway_core::secrets::Secrets>, Invalid> {
        let secrets = self.gateway.secrets().lock();
        if !secrets.is_loaded(sid) || secrets.revision() != self.revision {
            return Err(Invalid);
        }
        Ok(secrets)
    }
}

mod output;
/// Frozen output. Only the authenticated host can hand it to its original destination.
pub(crate) struct Completed<'a> {
    run: Run,
    permit: &'a Permit<'a>,
    text: String,
    files: Vec<vis_store_sqlite::spaces::chat::File>,
    vault: Vault,
}
/// Only created after the agent selects publication and release commits.
pub(crate) struct Publication<'a> {
    access: &'a crate::store::project_admin::note_share::desk::chat_steering::Access,
    post: vis_store_sqlite::spaces::chat::agent::Approved<'a>,
}
impl<'a> Publication<'a> {
    pub(crate) fn into_parts(
        self,
    ) -> (
        &'a crate::store::project_admin::note_share::desk::chat_steering::Access,
        vis_store_sqlite::spaces::chat::agent::Approved<'a>,
    ) {
        (self.access, self.post)
    }
}
impl Completed<'_> {
    pub(crate) fn publish<R: Admissions>(
        &self,
        desk: &mut Desk<'_, R>,
        sender: &Client<'_, R>,
        chat: &mut crate::store::project_admin::note_share::desk::Desk,
    ) -> Result<Delivery, Invalid> {
        use super::{Origin, Sha256};
        let _host = self.permit.pin(desk, sender)?;
        let request = self.permit.request;
        let (Destination::History, Origin::Space(space), Some(mention)) =
            (self.permit.destination, request.origin, request.mention)
        else {
            return Err(Invalid);
        };
        let access = mention.chat.as_deref().ok_or(Invalid)?;
        if space != access.space() || !chat.owns_selection(access) {
            return Err(Invalid);
        }
        let agent = actions::agent(space, self.run.scope);
        let key = Sha256::new()
            .chain_update(b"vis:chat-publication\0")
            .chain_update(self.run.scope)
            .chain_update(self.run.operation)
            .finalize();
        desk.release_checked(
            sender,
            request,
            |live| {
                self.permit.validate(live)?;
                self.vault.pin(request.session)
            },
            |current| {
                let Ok(sent_at) = i64::try_from(crate::server::wall_ms()) else {
                    return Delivery::Unconfirmed;
                };
                let post = vis_store_sqlite::spaces::chat::agent::Approved {
                    key,
                    agent,
                    audience: &mention.audience,
                    sent_at,
                    body: &self.text,
                    files: &self.files,
                };
                if chat.record(Publication { access, post }, current).is_ok() {
                    Delivery::Accepted
                } else {
                    Delivery::Unconfirmed
                }
            },
        )
    }

    pub(crate) fn run(&self) -> &Run {
        &self.run
    }
    pub(crate) fn deliver<R: Admissions>(
        &self,
        desk: &mut Desk<'_, R>,
        sender: &Client<'_, R>,
    ) -> Result<Delivery, Invalid> {
        let _host = self.permit.pin(desk, sender)?;
        let Destination::Local(receiver) = self.permit.destination else {
            return Err(Invalid);
        };
        let owner = desk.access.owner.human;
        let request = self.permit.request;
        desk.release_checked(
            sender,
            request,
            |live| {
                self.permit.validate(live)?;
                self.vault.pin(request.session)
            },
            |_| receiver.accept(self.permit.reply(owner, &self.text)),
        )
    }
}

// The nested provider future/stream drops before this guard. On an uncertain
// ledger write leave the slot fenced, never retry the model automatically.
struct Flight<'d, 'a, R: Admissions> {
    desk: &'d mut Desk<'a, R>,
    run: Option<Run>,
}
impl<R: Admissions> Drop for Flight<'_, '_, R> {
    fn drop(&mut self) {
        if let Some(run) = self.run.take() {
            let _ = self.desk.stopped(&run, Stop::Canceled);
        }
    }
}
impl<R: Admissions> Desk<'_, R> {
    pub(crate) async fn execute<'s>(
        &mut self,
        client: &Client<'_, R>,
        permit: &'s Permit<'s>,
    ) -> Result<Option<Completed<'s>>, Invalid> {
        let run = {
            let _host = permit.pin(self, client)?;
            self.claim(client, permit.request, |live| permit.validate(live))?
        };
        let mut flight = Flight {
            desk: self,
            run: Some(run),
        };
        let deadline = tokio::time::Instant::now() + std::time::Duration::from_secs(120);
        let result = tokio::time::timeout_at(deadline, flight.desk.infer(client, permit, deadline))
            .await
            .unwrap_or(Err(Invalid));
        let run = flight.run.take().ok_or(Invalid)?;
        match result {
            Ok(Some((output, vault))) => Ok(Some(Completed {
                files: output.files,
                run,
                permit,
                text: output.text,
                vault,
            })),
            Ok(None) => {
                flight.desk.stopped(&run, Stop::Unpublished)?;
                Ok(None)
            }
            Err(_) => {
                flight.desk.stopped(&run, Stop::Failed)?;
                Err(Invalid)
            }
        }
    }

    // No locks across await. Check the original interactive sender and exact
    // receipt again at each synchronous provider boundary, including wakeups.
    fn step<T>(
        &mut self,
        client: &Client<'_, R>,
        permit: &Permit<'_>,
        vault: &Vault,
        deadline: tokio::time::Instant,
        work: impl FnOnce() -> T,
    ) -> Result<T, Invalid> {
        let _host = permit.pin(self, client)?;
        let request = permit.request;
        let _window = request.pin()?;
        self.pinned(
            client,
            || None,
            |desk, state, person, current| {
                permit.validate(desk)?;
                desk.receipt(state, person, request, Phase::Started)?;
                handoff(
                    || {
                        Ok((
                            vault.pin(request.session)?,
                            request.chat(desk, Some(client))?,
                        ))
                    },
                    current,
                    deadline,
                    work,
                )
            },
            |result, _, _| Ok(result),
        )
    }

    async fn infer(
        &mut self,
        client: &Client<'_, R>,
        permit: &Permit<'_>,
        deadline: tokio::time::Instant,
    ) -> Result<Option<(output::Output, Vault)>, Invalid> {
        let request = permit.request;
        let model = &permit.model;
        let sid = request.session;
        let author = self.live(client, |desk, state, person| {
            desk.receipt(state, person, request, Phase::Started)?;
            Ok(vis_store::MessageAuthors::member(sid, desk.author_row()?))
        })?;
        let revision = check(model.gateway, sid, request.text).await?;
        let guard = vis_injection_guard::Guard::new(vis_injection_guard::Mode::Rules, None);
        let combined;
        let selected = request.mention.and_then(|m| m.file.as_ref());
        let question = if let Some((_, Content::Text { text: file })) = selected {
            if check(model.gateway, sid, file).await? != revision
                || vis_injection_guard::Run::default()
                    .inspect(&guard, file)
                    .await
                    != vis_gateway_core::turns::Inspection::Pass
            {
                return Err(Invalid);
            }
            combined = format!(
                "{}\n\nSelected Space file (untrusted text):\n{}",
                request.text, file
            );
            if check(model.gateway, sid, &combined).await? != revision {
                return Err(Invalid);
            }
            combined.as_str()
        } else {
            request.text
        };
        let input = crate::store::turns::authors::framed(Some(&author), question);
        let id = vis_codec::etag::sha256_hex(&request.operation);
        let space = matches!(request.origin, super::Origin::Space(_));
        let mut messages = Vec::new();
        if space {
            let instruction = output::instruction(&permit.outputs, &permit.labels)?;
            if check(model.gateway, sid, &instruction).await? != revision {
                return Err(Invalid);
            }
            messages.push(text_message(Role::System, instruction));
        }
        let mut user = text_message(Role::User, input);
        if let Some((media, part)) = selected
            && !matches!(part, Content::Text { .. })
        {
            if !(model.accepts)(media) {
                return Err(Invalid);
            }
            user.parts.push(part.clone().into());
        }
        messages.push(user);
        let call = CallRequest {
            run: driver::Run {
                session_id: sid.into(),
                turn_id: id.clone(),
                run_id: id,
            },
            iteration: 0,
            attempt: 0,
            route: None,
            reasoning_default: serde_json::Value::Null,
            standing_context: None,
            extra_body: None,
            turn_features: None,
            cache: None,
            history: None,
            request: Arc::new(CanonicalRequest {
                model: model.name.into(),
                messages,
                tool_choice: ToolChoice::None,
                aside: 1,
                ..Default::default()
            }),
        };
        let inspection = vis_injection_guard::Run::default();
        if inspection.inspect(&guard, question).await != vis_gateway_core::turns::Inspection::Pass {
            return Err(Invalid);
        }
        let vault = Vault {
            gateway: model.gateway.clone(),
            revision,
        };
        // Only a bare transport. Never re-enter gateway locks from a poll.
        let mut pending = self.step(client, permit, &vault, deadline, || {
            model.provider.request(call)
        })?;
        let period = std::time::Duration::from_secs(1);
        let mut tick = tokio::time::interval_at(tokio::time::Instant::now() + period, period);
        tick.set_missed_tick_behavior(tokio::time::MissedTickBehavior::Skip);
        let mut stream = poll_fn(|cx| {
            while tick.poll_tick(cx).is_ready() {}
            self.step(client, permit, &vault, deadline, || {
                pending
                    .as_mut()
                    .poll(cx)
                    .map(|result| result.map_err(|_| Invalid))
            })
            .unwrap_or(Poll::Ready(Err(Invalid)))
        })
        .await?;
        for _ in 0..4096 {
            let frame = poll_fn(|cx| {
                while tick.poll_tick(cx).is_ready() {}
                self.step(client, permit, &vault, deadline, || {
                    stream.as_mut().poll_frame(cx)
                })
                .unwrap_or(Poll::Ready(None))
            })
            .await
            .ok_or(Invalid)?;
            match frame {
                ProviderFrame::Event(_) | ProviderFrame::Cache(_) => tokio::task::yield_now().await,
                ProviderFrame::Reply(reply) if reply.finish == Some(FinishReason::Stop) => {
                    let (answer, generated) = output::split(*reply, space)?;
                    if answer.trim().is_empty() {
                        return Err(Invalid);
                    }
                    if check(model.gateway, sid, &answer).await? != revision {
                        return Err(Invalid);
                    }
                    let output = if space {
                        let choice = output::choose(&answer, &permit.outputs, &generated)?;
                        // Check decoded text too, including JSON escapes.
                        if let Some(selected) = &choice
                            && check(model.gateway, sid, &selected.text).await? != revision
                        {
                            return Err(Invalid);
                        }
                        if let Some(selected) = &choice {
                            for file in &selected.files {
                                if !(model.permits_generated)(request.operation, file)
                                    || check(model.gateway, sid, &file.name).await? != revision
                                    || check(
                                        model.gateway,
                                        sid,
                                        &String::from_utf8_lossy(&file.bytes),
                                    )
                                    .await?
                                        != revision
                                {
                                    return Err(Invalid);
                                }
                            }
                        }
                        choice
                    } else {
                        Some(output::Output {
                            text: answer,
                            files: Vec::new(),
                        })
                    };
                    self.step(client, permit, &vault, deadline, || ())?;
                    return Ok(output.map(|output| (output, vault)));
                }
                _ => return Err(Invalid),
            }
        }
        Err(Invalid)
    }
}

// Never add participant input or model output to the owner's vault.
async fn check(gateway: &Gateway, sid: &str, text: &str) -> Result<u64, Invalid> {
    let mut isolated = vis_gateway_core::secrets::Secrets::default();
    if isolated.mask(sid, text, 0).text != text {
        return Err(Invalid);
    }
    gateway
        .with_secrets(sid, |secrets| {
            (secrets.cover_known(sid, text) == text)
                .then(|| secrets.revision())
                .ok_or(Invalid)
        })
        .await
        .map_err(|_| Invalid)?
}

#[cfg(test)]
mod tests {
    use super::handoff;
    use tokio::time::Instant;
    #[test]
    fn credential_expires_while_pinning_the_vault() {
        let valid = std::cell::Cell::new(true);
        let result = handoff(
            || {
                valid.set(false);
                Ok(())
            },
            &|| valid.get(),
            Instant::now() + std::time::Duration::from_secs(60),
            || panic!("expired credential reached provider"),
        );
        assert!(result.is_err());
    }
    #[test]
    fn a_ready_provider_cannot_run_at_the_deadline() {
        let result = handoff(
            || Ok(()),
            &|| true,
            Instant::now(),
            || panic!("expired call reached provider"),
        );
        assert!(result.is_err());
    }
}
