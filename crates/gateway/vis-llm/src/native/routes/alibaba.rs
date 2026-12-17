//! Alibaba plan quota from the Model Studio console. Vis signs in to the console
//! with an AccessKey pair, or with the STS key of an Alibaba Cloud sign-in.

use super::Routes;
use crate::Definition;
use crate::native::credentials::random_tag;
use serde_json::{Value, json};
use vis_llm_providers::{
    alibaba_console::{
        self, AccessKey, Answer, Site,
        oauth::{self, Grant, Session},
    },
    limits::{self, empty_report},
    ports::{ClockPort, TimerPort},
};

/// The providers whose quota the console shows.
pub(super) const PROVIDERS: [&str; 2] = ["alibaba-coding-plan", "alibaba-token-plan"];

/// Renew an STS key this long before it ends.
const STS_EARLY_MS: i64 = 60_000;

/// How Vis signs in to the console.
pub(super) enum Access {
    Pair(AccessKey),
    SignIn,
}

/// The console site of an Alibaba plan, from its inference host.
fn console_site(def: &Definition, preset_url: &str) -> Option<Site> {
    if !PROVIDERS.contains(&def.id.as_str()) {
        return None;
    }
    alibaba_console::site(def.base_url.as_deref().unwrap_or(preset_url))
}

impl Routes {
    /// The console site of an Alibaba plan and how to sign in there. The site
    /// follows the inference host; another host gets no console. A saved
    /// Alibaba Cloud sign-in comes before an AccessKey pair.
    pub(super) fn console_access(
        &self,
        def: &Definition,
        preset_url: &str,
    ) -> Option<(Site, Access)> {
        if !PROVIDERS.contains(&def.id.as_str()) {
            return None;
        }
        let site = console_site(def, preset_url)?;
        if self.credentials.console_session(site).is_some() {
            return Some((site, Access::SignIn));
        }
        self.credentials
            .access_key(&def.id)
            .map(|key| (site, Access::Pair(key)))
    }

    /// The console site of the provider `id`, configured or preset.
    pub(super) fn console_site_of(&self, id: &str) -> Option<Site> {
        let def = self.definition(id);
        let preset = def.preset_or_custom();
        console_site(&def, preset.base_url)
    }

    /// Read an Alibaba plan quota from the console. The console token is kept
    /// until it expires; a signed-out token is minted again once.
    pub(super) async fn console_usage(
        &self,
        id: &str,
        site: Site,
        access: &Access,
        budget: u64,
    ) -> Value {
        let previous = self
            .reports
            .borrow()
            .get(id)
            .and_then(|entry| entry.last_good.clone());
        // Bound both attempts together, including sign-in and the retry delay.
        let read = async {
            let first = self.console_attempt(id, site, access, budget).await;
            if !limits::incomplete_console_read(&first, previous.as_ref()) {
                return first;
            }
            self.time.sleep_ms(250).await;
            self.console_attempt(id, site, access, budget).await
        };
        crate::transport::before(self.time.as_ref(), alibaba_console::TIMEOUT_MS, read)
            .await
            .unwrap_or_else(|()| empty_report(id, "error", self.time.wall_ms()))
    }

    async fn console_attempt(&self, id: &str, site: Site, access: &Access, budget: u64) -> Value {
        let wall = self.time.wall_ms();
        let timeout = budget.clamp(6_000, 7_000);
        for _ in 0..2 {
            let key = match access {
                Access::Pair(key) => key.clone(),
                Access::SignIn => match self.sts_key(id, site, wall, timeout).await {
                    Ok(key) => key,
                    Err(report) => return report,
                },
            };
            let (token, was_cached) = match self.console_token(id, site, &key, wall, timeout).await
            {
                Ok(minted) => minted,
                Err(report) => return report,
            };
            let Some(request) = alibaba_console::usage_request(id, site, &token) else {
                return empty_report(id, "unsupported", wall);
            };
            let Ok((code, body)) = self.exchange(request, timeout).await else {
                return empty_report(id, "error", wall);
            };
            let answer = alibaba_console::parse_usage(id, code, &body);
            if answer == Answer::SignedOut {
                self.console.borrow_mut().remove(id);
            }
            if answer == Answer::SignedOut && was_cached {
                continue;
            }
            return limits::console_report(id, answer, wall);
        }
        limits::console_report(id, Answer::SignedOut, wall)
    }

    /// The cached console token of `id`, or a new one, with whether it was cached.
    async fn console_token(
        &self,
        id: &str,
        site: Site,
        key: &AccessKey,
        wall: i64,
        timeout: u64,
    ) -> Result<(String, bool), Value> {
        let cached = self
            .console
            .borrow()
            .get(id)
            .filter(|(minted_by, token)| *minted_by == key.id && wall < token.expires_at_ms)
            .map(|(_, token)| token.token.clone());
        if let Some(token) = cached {
            return Ok((token, true));
        }
        let nonce = random_tag().map_err(|_| empty_report(id, "error", wall))?;
        let request = alibaba_console::token_request(site, key, wall, &nonce);
        let (code, body) = self
            .exchange(request, timeout)
            .await
            .map_err(|_| empty_report(id, "error", wall))?;
        let token = alibaba_console::parse_token(code, &body, wall)
            .ok_or_else(|| limits::console_report(id, Answer::Rejected(code), wall))?;
        self.console
            .borrow_mut()
            .insert(id.into(), (key.id.clone(), token.clone()));
        Ok((token.token, false))
    }

    /// The STS key of the Alibaba Cloud sign-in of `site`. A stale access token
    /// is refreshed first; a refused exchange refreshes once more.
    async fn sts_key(
        &self,
        id: &str,
        site: Site,
        wall: i64,
        timeout: u64,
    ) -> Result<AccessKey, Value> {
        let _gate = self.console_gate.lock().await;
        let cached = self
            .sts
            .borrow()
            .get(&site.international)
            .filter(|(_, ends)| wall < ends.saturating_sub(STS_EARLY_MS))
            .map(|(key, _)| key.clone());
        if let Some(key) = cached {
            return Ok(key);
        }
        let report = |answer| limits::console_report(id, answer, wall);
        let mut session = self
            .credentials
            .console_session(site)
            .ok_or_else(|| report(Answer::Unlinked))?;
        for attempt in 0..2 {
            if attempt > 0 || session.is_stale(wall) {
                session = self
                    .refresh_console(site, &session, wall, timeout)
                    .await
                    .map_err(report)?;
            }
            let request = oauth::exchange_request(site, &session.access_token);
            let (code, body) = self
                .exchange(request, timeout)
                .await
                .map_err(|_| empty_report(id, "error", wall))?;
            match oauth::parse_sts(code, &body, wall) {
                Ok((key, ends)) => {
                    self.sts
                        .borrow_mut()
                        .insert(site.international, (key.clone(), ends));
                    return Ok(key);
                }
                Err(401) if attempt == 0 => {}
                Err(status) => return Err(report(Answer::Failed(status, None))),
            }
        }
        Err(report(Answer::Unlinked))
    }

    /// Refresh the sign-in of `site` and save it. A refused refresh token ends
    /// the sign-in.
    async fn refresh_console(
        &self,
        site: Site,
        session: &Session,
        wall: i64,
        timeout: u64,
    ) -> Result<Session, Answer> {
        let request = oauth::refresh_request(site, &session.refresh_token);
        let (code, body) = self
            .exchange(request, timeout)
            .await
            .map_err(|_| Answer::Failed(502, None))?;
        match oauth::parse_session(code, &body, Some(&session.refresh_token), wall) {
            Grant::Session(fresh) => {
                self.credentials
                    .save_console(site, Some(&fresh))
                    .await
                    .map_err(|_| Answer::Failed(500, None))?;
                Ok(fresh)
            }
            Grant::Rejected => {
                // Best effort: the sign-in is gone either way.
                let _ = self.credentials.save_console(site, None).await;
                self.forget_console(site);
                Err(Answer::Unlinked)
            }
            Grant::Failed(status) => Err(Answer::Failed(status, None)),
        }
    }

    /// Drop the cached keys, status and quota of `site`, after a sign-in or sign-out.
    pub(super) fn forget_console(&self, site: Site) {
        self.sts.borrow_mut().remove(&site.international);
        for id in PROVIDERS {
            self.flush(id);
        }
    }

    /// Add the console sign-in state to the status of an Alibaba plan:
    /// `linked` with a saved Alibaba Cloud sign-in, else `available`.
    pub(super) fn with_console(&self, def: &Definition, mut status: Value) -> Value {
        let preset = def.preset_or_custom();
        if let Some(site) = console_site(def, preset.base_url)
            && let Some(map) = status.as_object_mut()
        {
            let linked = self.credentials.console_session(site).is_some();
            map.insert(
                "console".into(),
                json!(if linked { "linked" } else { "available" }),
            );
        }
        status
    }
}
