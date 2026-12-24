//! The events of a session stream. `vis-gen` writes the types from `contract/schema/gateway.json`.
#![expect(
    clippy::large_enum_variant,
    reason = "An event is built and written once"
)]

include!("event_gen.rs");

impl Payload {
    /// How a turn ended, in the event that says so.
    #[must_use]
    pub const fn turn_end(&self) -> Option<&TurnEnded> {
        if let Self::TurnCompleted(end)
        | Self::TurnFailed(end)
        | Self::TurnCancelled(end)
        | Self::TurnInterrupted(end) = self
        {
            Some(end)
        } else {
            None
        }
    }
}

/// The status of a turn names the event of its end.
impl From<TurnEnded> for Payload {
    fn from(end: TurnEnded) -> Self {
        use crate::gateway::TurnSettledStatus as Status;
        match end.status {
            Status::Completed | Status::Suspended | Status::Sent => Self::TurnCompleted(end),
            Status::Failed => Self::TurnFailed(end),
            Status::Cancelled => Self::TurnCancelled(end),
            Status::Interrupted => Self::TurnInterrupted(end),
        }
    }
}
