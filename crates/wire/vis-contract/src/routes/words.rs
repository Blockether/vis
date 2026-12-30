//! The words of `x-vis-routes` in `contract/schema/gateway.json`.
//!
//! `vis-gen` includes this file by its path. So it does not need the crate whose code it writes,
//! and it still runs when a contract change breaks that crate.
use serde::{Deserialize, Serialize};

/// An HTTP method, of a gateway route and of a request to another server. The contract writes it
/// in lower case.
#[derive(Clone, Copy, Debug, Deserialize, Eq, Hash, Ord, PartialEq, PartialOrd)]
#[serde(rename_all = "lowercase")]
pub enum Method {
    Delete,
    Get,
    Patch,
    Post,
    Put,
}

impl Method {
    /// Parses the upper-case method token of an HTTP request line.
    pub fn parse(token: &str) -> Option<Self> {
        Some(match token {
            "GET" => Self::Get,
            "POST" => Self::Post,
            "PUT" => Self::Put,
            "PATCH" => Self::Patch,
            "DELETE" => Self::Delete,
            _ => return None,
        })
    }

    pub fn as_str(self) -> &'static str {
        match self {
            Self::Get => "GET",
            Self::Post => "POST",
            Self::Put => "PUT",
            Self::Patch => "PATCH",
            Self::Delete => "DELETE",
        }
    }
}

/// Who a route is for.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum Audience {
    Sdk,
    Public,
    Administration,
    /// A route served by the host rather than the gateway core.
    Host,
}

/// What a request carries.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq)]
#[serde(rename_all = "snake_case")]
pub enum RequestBody {
    None,
    Json,
    Binary,
}

/// What a response carries.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq)]
#[serde(rename_all = "snake_case")]
pub enum ResponseKind {
    Json,
    Binary,
    Sse,
    Empty,
    Resource,
    Negotiated,
    Html,
    Markdown,
    Websocket,
}

/// How a route checks the caller. `Gateway` is the default bearer check.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq)]
#[serde(rename_all = "snake_case")]
pub enum Security {
    #[default]
    Gateway,
    GatewayOptional,
    ContentTicket,
    GatewayOrContentTicket,
    Identity,
    Public,
}
