//! The route table of the gateway and its matcher.
//!
//! [`ROUTES`] is generated from `contract/schema/gateway.json` (`x-vis-routes`). The table is
//! sorted so that the first match is the most specific one: at each segment a literal wins
//! over a parameter, and a parameter wins over a rest segment.

mod words;

pub use crate::routes_gen::{Param, QueryKey, ROUTES};
pub use words::{Audience, Method, RequestBody, ResponseKind, Security};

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
/// They stay in the path: each read walks the pattern and the path side by side.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Params<'p> {
    pattern: &'static str,
    path: &'p str,
}

impl<'p> Params<'p> {
    pub fn get(&self, param: Param) -> Option<&'p str> {
        self.iter()
            .find_map(|(name, value)| (name == param.name()).then_some(value))
    }

    pub fn iter(&self) -> impl Iterator<Item = (&'static str, &'p str)> + '_ {
        let mut rest = self.path;
        self.pattern.split('/').filter_map(move |segment| {
            let from_here = rest;
            let (given, tail) = rest.split_once('/').unwrap_or((rest, ""));
            rest = tail;
            let whole = segment.strip_prefix('*').map(|name| (name, from_here));
            whole.or_else(|| segment.strip_prefix(':').map(|name| (name, given)))
        })
    }
}

/// Matches `pattern` against `path`. Both start with `/`.
pub fn match_path<'p>(pattern: &'static str, path: &'p str) -> Option<Params<'p>> {
    let mut given = path.strip_prefix('/')?.split('/');
    for segment in pattern.strip_prefix('/')?.split('/') {
        let value = given.next()?;
        if segment.starts_with('*') {
            return Some(Params { pattern, path });
        }
        if segment != value && (value.is_empty() || !segment.starts_with(':')) {
            return None;
        }
    }
    given.next().is_none().then_some(Params { pattern, path })
}

/// The operations of a path without a query string: the rows of the first pattern in
/// [`ROUTES`] that matches it, one for each method. `None` for a path outside the contract.
pub fn find(path: &str) -> Option<&'static [Route]> {
    descend(ROUTES, 1, path.strip_prefix('/')?)
}

/// `rows` have the same first `at` bytes, so their segments at `at` are sorted: first the
/// row that ends, then the literals by name, then the parameters, then the rest segment.
fn descend(rows: &'static [Route], at: usize, rest: &str) -> Option<&'static [Route]> {
    let segment = |row: &Route| {
        let tail = row.path.get(at..).unwrap_or_default();
        let end = tail.bytes().position(|b| b == b'/');
        end.and_then(|end| tail.get(..end)).unwrap_or(tail)
    };
    let (given, tail) = match rest.split_once('/') {
        Some((given, tail)) => (given, Some(tail)),
        None => (rest, None),
    };
    // `group` holds the rows with one segment at `at`.
    let enter = |group: &'static [Route]| {
        let end = at.saturating_add(segment(group.first()?).len());
        let (here, below) = group.split_at(group.partition_point(|row| row.path.len() == end));
        tail.map_or_else(
            || (!here.is_empty()).then_some(here),
            |tail| descend(below, end.saturating_add(1), tail),
        )
    };
    let (literal, mut open) =
        rows.split_at(rows.partition_point(|row| !segment(row).starts_with([':', '*'])));
    let (_, from_given) = literal.split_at(literal.partition_point(|row| segment(row) < given));
    let (same, _) = from_given.split_at(from_given.partition_point(|row| segment(row) == given));
    let mut found = enter(same);
    while let (None, Some(first)) = (found, open.first()) {
        let name = segment(first);
        let (group, others) = open.split_at(open.partition_point(|row| segment(row) == name));
        open = others;
        found = if name.starts_with('*') {
            Some(group)
        } else if given.is_empty() {
            None
        } else {
            enter(group)
        };
    }
    found
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::collections::BTreeSet;

    fn route_path(path: &str) -> Option<&'static str> {
        find(path)?.first().map(|row| row.path)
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
    fn every_pattern_matches_itself_first() {
        // A pattern used as a path must find its own operation: no earlier row shadows it.
        for route in ROUTES {
            let rows = find(route.path).unwrap();
            let own = |row: &Route| row.path == route.path && row.method == route.method;
            assert!(rows.iter().any(own), "{}", route.path);
        }
    }

    #[test]
    fn find_answers_as_a_search_through_all_rows() {
        let patterns: BTreeSet<_> = ROUTES.iter().map(|r| r.path).collect();
        let mut words = vec![BTreeSet::new(); 16];
        for pattern in &patterns {
            for (index, segment) in pattern.split('/').enumerate() {
                words[index].insert(segment);
            }
        }
        let mut paths = BTreeSet::from(["".to_owned(), "x".into(), "/".into(), "//".into()]);
        for pattern in patterns {
            let segments: Vec<_> = pattern.split('/').collect();
            for (index, segment) in segments.iter().enumerate().skip(1) {
                // Each word that the contract has at this place, and odd values.
                for word in words[index]
                    .iter()
                    .copied()
                    .chain(["", "x", ":", "*", "a/b", "~"])
                {
                    let mut other = segments.clone();
                    other[index] = word;
                    paths.insert(other.join("/"));
                }
                paths.insert(segments[..index].join("/"));
                paths.insert(format!("{}/{segment}/", segments[..index].join("/")));
            }
        }
        assert!(paths.len() > 10_000, "{}", paths.len());
        for path in &paths {
            let first = ROUTES.iter().find(|r| match_path(r.path, path).is_some());
            let pattern = first.map(|r| r.path);
            let rows = find(path).unwrap_or_default();
            assert_eq!(rows.first().map(|r| r.path), pattern, "{path}");
            let same = |r: &&Route| Some(r.path) == pattern;
            let all = ROUTES.iter().filter(same).count();
            assert_eq!(rows.iter().filter(same).count(), all, "{path}");
            assert_eq!(rows.len(), all, "{path}");
        }
    }

    #[test]
    fn literal_and_parameter_routes_match() {
        assert_eq!(route_path("/healthz"), Some("/healthz"));
        for (path, pattern, expected) in [
            (
                "/v1/sessions/abc/turns/t1",
                "/v1/sessions/:sid/turns/:tid",
                &[("sid", "abc"), ("tid", "t1")][..],
            ),
            ("/docs/a/b.md", "/docs/*path", &[("path", "a/b.md")]),
            ("/docs/", "/docs/*path", &[("path", "")]),
        ] {
            assert_eq!(route_path(path), Some(pattern), "{path}");
            let params = match_path(pattern, path).unwrap();
            assert!(params.iter().eq(expected.iter().copied()), "{path}");
            for &(key, value) in expected {
                let param = Param::of(key).unwrap();
                assert_eq!(param.name(), key);
                assert_eq!(params.get(param), Some(value), "{path}: {key}");
            }
            assert_eq!(params.get(Param::Cid), None);
        }
    }

    #[test]
    fn method_and_path_misses_differ() {
        let rows = find("/healthz").unwrap();
        assert!(rows.iter().all(|row| row.method != Method::Delete));
        for path in ["/nope", "/v1/sessions//turns"] {
            assert!(find(path).is_none(), "{path}");
        }
    }
}
