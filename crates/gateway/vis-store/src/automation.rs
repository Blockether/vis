use vis_contract::automations::RunStatus;

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CallbackTurn {
    pub turn_id: String,
    /// A replay has no attempt ID and cannot call the extension again.
    pub attempt_id: Option<String>,
}

#[derive(Clone, Copy, Debug, Default)]
pub struct AutomationRunFilter<'a> {
    pub automation_id: Option<&'a str>,
    /// Runs of any status when empty.
    pub statuses: &'a [RunStatus],
    pub session_id: Option<&'a str>,
    pub limit: Option<i64>,
}
