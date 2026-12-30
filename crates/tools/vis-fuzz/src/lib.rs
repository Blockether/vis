//! Bounded entry points for the vis-codec decoders, the vis-crypto parsers
//! and the vis-gateway-core argument binder and artifact snapshots. The
//! `fuzz_targets` bins call them under libFuzzer, and the `fuzz_replay` test
//! replays all saved inputs through the same code in normal CI.

#![cfg_attr(
    not(test),
    deny(
        clippy::unwrap_used,
        clippy::expect_used,
        clippy::panic,
        clippy::unreachable,
        clippy::string_slice
    )
)]

pub mod budget;
pub mod crypto_targets;
pub mod gateway_targets;
pub mod targets;
