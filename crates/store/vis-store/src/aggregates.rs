use crate::prelude::*;

#[derive(Clone, Debug, Default, PartialEq, Eq, Deserialize, Serialize)]
pub struct AggregateScope {
    pub session_soul_id: Option<String>,
    pub session_state_id: Option<String>,
    pub session_turn_state_id: Option<String>,
    pub iteration_id: Option<String>,
    pub iteration_form_index: Option<i64>,
    pub iteration_block_id: Option<String>,
}

#[derive(Clone, Debug, PartialEq)]
pub struct NewAggregate {
    pub extension_id: String,
    pub aggregate_key: StoredValue,
    pub kind: StoredValue,
    pub index_data: Option<Value>,
    pub content: Option<StoredValue>,
    pub scope: AggregateScope,
}

#[derive(Clone, Debug, PartialEq)]
pub struct Aggregate {
    pub id: String,
    pub extension_id: String,
    pub aggregate_key: Value,
    pub kind: Value,
    pub index_data: Option<Value>,
    pub content: Option<StoredValue>,
    pub scope: AggregateScope,
    pub created_at: i64,
    pub updated_at: i64,
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct AggregateFilter {
    pub id: Option<String>,
    pub extension_id: Option<String>,
    pub aggregate_key: Option<StoredValue>,
    pub kind: Option<StoredValue>,
    pub scope: AggregateScope,
    pub exact_scope: bool,
    pub index_data: BTreeMap<String, String>,
    pub limit: Option<i64>,
    pub offset: i64,
}
