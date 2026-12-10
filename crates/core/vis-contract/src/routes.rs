//! The route table of the gateway and its matcher.
//!
//! [`ROUTES`] is generated from `contract/schema/gateway.json` (`x-vis-routes`). The table is
//! sorted so that the first match is the most specific one: at each segment a literal wins
//! over a parameter, and a parameter wins over a rest segment.

pub use crate::routes_gen::ROUTES;

/// HTTP method of a gateway route.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Method {
    Get,
    Post,
    Put,
    Patch,
    Delete,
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
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Audience {
    Sdk,
    Public,
    Administration,
}

/// What a request carries.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum RequestBody {
    None,
    Json,
    Binary,
}

/// What a response carries.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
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
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Security {
    Gateway,
    GatewayOptional,
    ContentTicket,
    GatewayOrContentTicket,
    Public,
}

/// One operation of the contract.
#[derive(Clone, Copy, Debug)]
pub struct Route {
    pub method: Method,
    /// Pattern with `:name` parameters and an optional last `*name` rest segment.
    pub path: &'static str,
    pub section: &'static str,
    pub audience: Audience,
    pub request: RequestBody,
    pub request_schema: Option<&'static str>,
    pub response: ResponseKind,
    pub response_schema: Option<&'static str>,
    /// True for a mutation, false for an observation.
    pub mutation: bool,
    pub security: Security,
    /// True when the route answers without the protocol version check.
    pub protocol_exempt: bool,
}

/// Path parameters of one match, in pattern order. Values are raw (not percent-decoded).
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Params<'p> {
    pairs: Vec<(&'static str, &'p str)>,
}

impl<'p> Params<'p> {
    pub fn get(&self, name: &str) -> Option<&'p str> {
        self.pairs
            .iter()
            .find(|(key, _)| *key == name)
            .map(|(_, value)| *value)
    }

    pub fn iter(&self) -> impl Iterator<Item = (&'static str, &'p str)> + '_ {
        self.pairs.iter().copied()
    }
}

/// The answer of [`find`].
#[derive(Clone, Debug)]
pub enum Found<'p> {
    /// The route and its parameters.
    Route(&'static Route, Params<'p>),
    /// The path is in the contract, but not with this method.
    WrongMethod,
    /// The path is not in the contract.
    Missing,
}

/// Matches `pattern` against `path`. Both start with `/`.
pub fn match_path<'p>(pattern: &'static str, path: &'p str) -> Option<Params<'p>> {
    let mut params = Params::default();
    let mut rest = path.strip_prefix('/')?;
    let mut segments = pattern.strip_prefix('/')?.split('/').peekable();
    while let Some(segment) = segments.next() {
        if let Some(name) = segment.strip_prefix('*') {
            params.pairs.push((name, rest));
            return Some(params);
        }
        let (given, tail, more) = match rest.split_once('/') {
            Some((given, tail)) => (given, tail, true),
            None => (rest, "", false),
        };
        if let Some(name) = segment.strip_prefix(':') {
            if given.is_empty() {
                return None;
            }
            params.pairs.push((name, given));
        } else if segment != given {
            return None;
        }
        match (more, segments.peek().is_some()) {
            (true, true) => rest = tail,
            (false, false) => return Some(params),
            // One side has segments left.
            _ => return None,
        }
    }
    None
}

/// Finds the operation for a method and a path without a query string.
pub fn find(method: Method, path: &str) -> Found<'_> {
    let mut path_known = false;
    for route in ROUTES {
        if let Some(params) = match_path(route.path, path) {
            if route.method == method {
                return Found::Route(route, params);
            }
            path_known = true;
        }
    }
    if path_known {
        Found::WrongMethod
    } else {
        Found::Missing
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn route_path(method: Method, path: &str) -> &'static str {
        match find(method, path) {
            Found::Route(route, _) => route.path,
            other => panic!("no route for {path}: {other:?}"),
        }
    }

    #[test]
    fn operations_are_unique() {
        for (index, route) in ROUTES.iter().enumerate() {
            let twin = ROUTES[..index]
                .iter()
                .any(|other| other.method == route.method && other.path == route.path);
            assert!(!twin, "{} {}", route.method.as_str(), route.path);
        }
    }

    #[test]
    fn retired_operations_are_not_routable() {
        for (method, path) in [
            (Method::Patch, "/v1/sessions/s/vc/branch"),
            (Method::Post, "/v1/events/subscriptions"),
            (Method::Get, "/v1/events/subscriptions/sub"),
            (Method::Delete, "/v1/events/subscriptions/sub"),
        ] {
            assert!(matches!(find(method, path), Found::Missing), "{path}");
        }
    }

    #[test]
    fn every_pattern_matches_itself_first() {
        // A pattern used as a path must find its own operation: no earlier row shadows it.
        for route in ROUTES {
            let path = route.path.replace('*', "");
            assert_eq!(
                route_path(route.method, &path),
                route.path,
                "{}",
                route.path
            );
        }
    }

    #[test]
    fn literal_and_parameter_routes_match() {
        assert_eq!(route_path(Method::Get, "/healthz"), "/healthz");
        for (path, pattern, expected) in [
            (
                "/v1/sessions/abc/turns/t1",
                "/v1/sessions/:sid/turns/:tid",
                &[("sid", "abc"), ("tid", "t1")][..],
            ),
            ("/docs/a/b.md", "/docs/*path", &[("path", "a/b.md")]),
        ] {
            let Found::Route(route, params) = find(Method::Get, path) else {
                panic!("no route for {path}")
            };
            assert_eq!(route.path, pattern, "{path}");
            for &(key, value) in expected {
                assert_eq!(params.get(key), Some(value), "{path}: {key}");
            }
        }
    }

    #[test]
    fn method_and_path_misses_differ() {
        assert!(matches!(
            find(Method::Delete, "/healthz"),
            Found::WrongMethod
        ));
        for path in ["/nope", "/v1/sessions//turns"] {
            assert!(matches!(find(Method::Get, path), Found::Missing), "{path}");
        }
    }
}
