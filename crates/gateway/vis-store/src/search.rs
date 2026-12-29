use crate::prelude::*;

pub use vis_contract::search::{
    SearchOffset, SearchSide, SessionMatch, SessionMatchHit, TranscriptSearch, TranscriptSearchHit,
};

/// A session that has the words of a search.
#[derive(Clone, Debug, PartialEq)]
pub struct SearchSession {
    pub id: String,
    pub found: SessionMatch,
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

/// How session find matches its query. The default folds case and reads the query as text.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub struct FindMode {
    pub match_case: bool,
    pub regex: bool,
}
