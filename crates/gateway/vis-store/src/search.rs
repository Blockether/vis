use crate::prelude::*;

#[derive(Clone, Copy, Debug, Deserialize, Eq, Ord, PartialEq, PartialOrd, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum SearchSide {
    Request,
    Reply,
    Thinking,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct SearchHit {
    pub turn_id: String,
    pub turn_position: usize,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub part: Option<String>,
    pub side: SearchSide,
    pub snippet: Option<String>,
    pub at: i64,
    pub request_kind: vis_contract::gateway::RequestKind,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub council: Option<vis_contract::gateway::TurnCouncil>,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
#[expect(clippy::struct_excessive_bools, reason = "each flag is a wire field")]
pub struct SearchSession {
    pub id: String,
    pub rank: u8,
    pub is_in_title: bool,
    pub is_in_request: bool,
    pub is_in_reply: bool,
    pub is_in_thinking: bool,
    pub request_snippet: Option<String>,
    pub reply_snippet: Option<String>,
    pub hits: Vec<SearchHit>,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(untagged)]
pub enum SearchQuery {
    Text(String),
    Expr(SearchExpr),
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum SearchExpr {
    Term(String),
    Phrase(String),
    Prefix(String),
    Near(NearQuery),
    All(Vec<SearchQuery>),
    Any(Vec<SearchQuery>),
    Not(Box<SearchQuery>),
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct NearQuery {
    pub terms: Vec<String>,
    pub within: i64,
}

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct SearchOptions {
    pub owner_table: Option<String>,
    pub field: Option<String>,
    pub limit: Option<u32>,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct FieldHit {
    pub owner_table: String,
    pub owner_id: String,
    pub field: String,
    pub snippet: Option<String>,
    pub rank: f64,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct SearchOffset {
    pub start: usize,
    pub end: usize,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct TranscriptSearchHit {
    pub turn_id: String,
    pub turn_position: usize,
    pub side: SearchSide,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub part: Option<String>,
    /// Which match of its part this hit is, from 0.
    pub occurrence: usize,
    pub snippet: String,
    pub offsets: Vec<SearchOffset>,
}

/// How session find matches its query. The default folds case and reads the query as text.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub struct FindMode {
    pub match_case: bool,
    pub regex: bool,
}

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct TranscriptSearchPage {
    pub hits: Vec<TranscriptSearchHit>,
    pub total: usize,
    pub next_offset: Option<usize>,
}
