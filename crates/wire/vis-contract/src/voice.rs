//! Live voice. `vis-gen` writes the types from `contract/schema/voice.json`.

#![expect(
    clippy::large_enum_variant,
    reason = "a call has one `session.ready`, and its other events are few"
)]

include!("voice_gen.rs");
