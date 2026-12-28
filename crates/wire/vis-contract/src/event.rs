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

    /// The step that the event changes.
    #[must_use]
    pub const fn step_id(&self) -> Option<&crate::ids::StepId> {
        if let Self::StepUpdated(event) = self {
            Some(&event.step.id)
        } else if let Self::BlockUpdated(event) = self {
            Some(&event.step_id)
        } else if let Self::StepText(event) = self {
            Some(&event.step_id)
        } else {
            None
        }
    }

    /// The view that the event opens, changes or closes.
    #[must_use]
    pub fn view_id(&self) -> Option<&str> {
        if let Self::ViewOpen(opened) = self {
            let (ViewOpened::Input { view_id, .. } | ViewOpened::Live { view_id, .. }) = &**opened;
            Some(view_id)
        } else if let Self::ViewPatch(ViewPatched { view_id, .. }) = self {
            Some(view_id)
        } else if let Self::ViewClose(closed) = self {
            let (ViewClosed::Input { view_id, .. }
            | ViewClosed::Live(ViewClosedLive { view_id, .. })) = &**closed;
            Some(view_id)
        } else {
            None
        }
    }
}

/// The status of a turn names the event of its end.
impl From<TurnEnded> for Payload {
    fn from(end: TurnEnded) -> Self {
        use crate::turns::TurnSettledStatus as Status;
        match end.status {
            Status::Completed | Status::Suspended | Status::Sent => Self::TurnCompleted(end),
            Status::Failed => Self::TurnFailed(end),
            Status::Cancelled => Self::TurnCancelled(end),
            Status::Interrupted => Self::TurnInterrupted(end),
        }
    }
}
