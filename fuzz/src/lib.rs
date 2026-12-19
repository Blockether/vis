//! Bounded entry points for the vis-codec decoders. The `fuzz_targets` bins
//! call them under libFuzzer, and `crates/wire/vis-codec/tests/fuzz_replay.rs`
//! replays the seed corpus through the same code in normal CI.

pub mod budget;
pub mod crypto_targets;
pub mod targets;
