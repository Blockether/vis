//! Bounded entry points for the vis-codec decoders, the vis-crypto parsers
//! and the vis-gateway-core argument binder and artifact snapshots. The
//! `fuzz_targets` bins call them under libFuzzer, and the `fuzz_replay` test
//! of each crate replays its seed corpus through the same code in normal CI.

pub mod budget;
pub mod crypto_targets;
pub mod gateway_targets;
pub mod targets;
