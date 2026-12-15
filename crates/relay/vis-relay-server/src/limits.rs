//! In-process rate limits.
//!
//! The windows are the ones `crates/relay/vis-relay-worker/cloudflare/wrangler.jsonc` sets for
//! the Worker, so one address and one phone get the same budget on either relay.
//! Cloudflare keeps its counters per location; this keeps them per process, in a
//! table with a fixed ceiling, so a flood of distinct keys costs a fixed amount
//! of memory and one counter increment.

use std::collections::HashMap;
use std::sync::{Mutex, PoisonError};
use vis_relay_core::{Limit, Unavailable};

/// Minting is public by design, so the address pays for it.
const MINT: (u32, u64) = (5, 60_000);
/// Checked before a grant is opened, so forged grants buy no decryption.
const ADDRESS: (u32, u64) = (60, 60_000);
/// Keyed by the device, so minting a second grant buys no extra pushes.
const DEVICE: (u32, u64) = (20, 60_000);

/// Live counters kept at once. Past this the relay refuses instead of growing
/// and instead of forgetting: an evicted counter would hand a flood its budget
/// back, so a full table is a refusal, not a reset.
const MAX_KEYS: usize = 4096;

/// `(requests allowed, window length)` for one counter.
fn window(limit: Limit) -> (u32, u64) {
    match limit {
        Limit::Mint => MINT,
        Limit::Address => ADDRESS,
        Limit::Device => DEVICE,
    }
}

/// The counter namespace, so a key from one route cannot spend another's budget.
fn namespace(limit: Limit) -> u8 {
    match limit {
        Limit::Mint => 0,
        Limit::Address => 1,
        Limit::Device => 2,
    }
}

#[derive(Debug, Clone, Copy)]
struct Window {
    start: u64,
    hits: u32,
}

/// Fixed-window counters, shared by every request on this process.
#[derive(Debug, Default)]
pub(crate) struct RateLimits {
    windows: Mutex<HashMap<(u8, String), Window>>,
}

impl RateLimits {
    pub(crate) fn new() -> Self {
        Self::default()
    }

    /// Count one request against `key`. `now` is milliseconds of any monotonic
    /// clock. `Ok(false)` is the refusal; `Err` means the table is full and the
    /// relay cannot promise the limit it was asked for.
    pub(crate) fn allow(&self, limit: Limit, key: &str, now: u64) -> Result<bool, Unavailable> {
        let (allowed, period) = window(limit);
        let key = (namespace(limit), key.to_owned());
        let mut windows = self.windows.lock().unwrap_or_else(PoisonError::into_inner);
        if !windows.contains_key(&key) {
            if windows.len() >= MAX_KEYS {
                windows.retain(|_, window| now.saturating_sub(window.start) < period);
            }
            if windows.len() >= MAX_KEYS {
                return Err(Unavailable);
            }
            windows.insert(
                key.clone(),
                Window {
                    start: now,
                    hits: 0,
                },
            );
        }
        let window = windows.get_mut(&key).ok_or(Unavailable)?;
        if now.saturating_sub(window.start) >= period {
            window.start = now;
            window.hits = 0;
        }
        window.hits = window.hits.saturating_add(1);
        Ok(window.hits <= allowed)
    }

    /// Live counters. A test reads it to prove a refusal forgot nothing.
    #[cfg(test)]
    fn len(&self) -> usize {
        self.windows
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .len()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn allowed(limits: &RateLimits, limit: Limit, key: &str, now: u64) -> bool {
        limits.allow(limit, key, now).unwrap()
    }

    fn refused_hits(limits: &RateLimits, limit: Limit, key: &str) -> usize {
        (0..1024)
            .take_while(|at| allowed(limits, limit, key, *at))
            .count()
    }

    #[test]
    fn minting_allows_five_a_minute_from_one_address() {
        let limits = RateLimits::new();
        for at in 0..5 {
            assert!(allowed(&limits, Limit::Mint, "mint:1.2.3.4", at));
        }
        assert!(!allowed(&limits, Limit::Mint, "mint:1.2.3.4", 1_000));
    }

    #[test]
    fn a_window_opens_again_after_a_minute() {
        let limits = RateLimits::new();
        for at in 0..5 {
            assert!(allowed(&limits, Limit::Mint, "mint:1.2.3.4", at));
        }
        assert!(!allowed(&limits, Limit::Mint, "mint:1.2.3.4", 59_999));
        assert!(allowed(&limits, Limit::Mint, "mint:1.2.3.4", 60_000));
    }

    #[test]
    fn addresses_are_counted_apart() {
        let limits = RateLimits::new();
        for at in 0..5 {
            assert!(allowed(&limits, Limit::Mint, "mint:1.2.3.4", at));
        }
        assert!(allowed(&limits, Limit::Mint, "mint:5.6.7.8", 0));
    }

    #[test]
    fn a_route_cannot_spend_another_routes_budget() {
        let limits = RateLimits::new();
        for at in 0..5 {
            assert!(allowed(&limits, Limit::Mint, "1.2.3.4", at));
        }
        assert!(!allowed(&limits, Limit::Mint, "1.2.3.4", 0));
        assert!(allowed(&limits, Limit::Address, "1.2.3.4", 0));
    }

    #[test]
    fn a_device_gets_twenty_a_minute_and_an_address_sixty() {
        let limits = RateLimits::new();
        assert_eq!(refused_hits(&limits, Limit::Device, "device:abc"), 20);
        assert_eq!(refused_hits(&limits, Limit::Address, "push:1.2.3.4"), 60);
    }

    #[test]
    fn a_full_table_refuses_instead_of_forgetting() {
        let limits = RateLimits::new();
        for id in 0..MAX_KEYS {
            assert!(allowed(
                &limits,
                Limit::Mint,
                &format!("mint:10.0.0.{id}"),
                0
            ));
        }
        assert!(matches!(
            limits.allow(Limit::Mint, "mint:10.0.1.1", 0),
            Err(Unavailable)
        ));
        assert_eq!(limits.len(), MAX_KEYS);
        // The windows pass, the table prunes, and the relay serves again.
        assert!(allowed(&limits, Limit::Mint, "mint:10.0.1.1", 60_000));
    }
}
