use crate::{Hub, Payload, SequenceError};
use std::collections::{BTreeMap, BTreeSet};
use vis_contract::event::SessionStatus;

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct FleetStatus {
    pub is_live: bool,
    pub awaiting_input_count: u64,
    pub current_turn_id: Option<String>,
}

impl From<&FleetStatus> for SessionStatus {
    fn from(status: &FleetStatus) -> Self {
        Self {
            is_live: status.is_live,
            is_awaiting_input: status.awaiting_input_count > 0,
            awaiting_input_count: status.awaiting_input_count,
            current_turn_id: status.current_turn_id.as_deref().map(Into::into),
        }
    }
}

pub type FleetSnapshot = BTreeMap<String, FleetStatus>;

impl Hub {
    /// A session that leaves the live and waiting indexes gets an idle frame.
    /// Use the native marker observer to supply the two snapshots.
    pub fn publish_fleet_changes(
        &self,
        before: &FleetSnapshot,
        after: &FleetSnapshot,
        ts: u64,
    ) -> Result<(), SequenceError> {
        let idle = FleetStatus::default();
        for sid in before.keys().chain(after.keys()).collect::<BTreeSet<_>>() {
            let old = before.get(sid).unwrap_or(&idle);
            let new = after.get(sid).unwrap_or(&idle);
            if old != new {
                self.publish_fleet(Some(sid), ts, &Payload::SessionStatus(new.into()))?;
            }
        }
        Ok(())
    }
}
