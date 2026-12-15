#[derive(Debug)]
pub struct RestoreSnapshot {
    pub root: String,
    pub group_id: Option<String>,
    pub key: Option<String>,
    pub sha256: String,
    pub is_atif: bool,
}
