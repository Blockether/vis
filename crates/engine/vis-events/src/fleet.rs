use crate::{Fields, Hub, Kind, SequenceError};
use serde_json::json;
use std::collections::{BTreeMap, BTreeSet};

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct FleetStatus {
    pub is_live: bool,
    pub awaiting_input_count: u64,
    pub current_turn_id: Option<String>,
}

impl FleetStatus {
    pub fn fields(&self) -> Fields {
        [
            ("is_live".into(), json!(self.is_live)),
            (
                "is_awaiting_input".into(),
                json!(self.awaiting_input_count > 0),
            ),
            (
                "awaiting_input_count".into(),
                json!(self.awaiting_input_count),
            ),
            ("current_turn_id".into(), json!(self.current_turn_id)),
        ]
        .into_iter()
        .collect()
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
                self.publish_fleet(Kind::SessionStatus, Some(sid), ts, new.fields())?;
            }
        }
        Ok(())
    }
}
