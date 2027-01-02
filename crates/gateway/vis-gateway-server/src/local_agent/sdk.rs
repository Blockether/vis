//! Private, fixed-operation SDK protocol on the already verified CLI socket.
use crate::client_proof::portal::{hex, unhex};
use hyper::Method;

pub(crate) const PREFIX: &str = "/sdk/";
pub(crate) const PROJECTS_READ: &str = "projects-read";
pub(crate) const GRANT: &str = "/sdk/projects-read/grant";
pub(crate) const REVOKE: &str = "/sdk/projects-read/revoke";
pub(crate) const CHECK: &str = "/sdk/projects-read/check";
const PROJECTS_LIST: &str = "/sdk/projects-read/projects-list/";
pub(crate) const PROJECTS_ROUTE: &str = "/v1/projects";

/// A non-secret grant identifier prevents stale SDK clients from using a replacement grant.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) struct GrantId([u8; 16]);

impl GrantId {
    pub(crate) fn new() -> Option<Self> {
        let mut id = [0; 16];
        getrandom::fill(&mut id).ok()?;
        Some(Self(id))
    }

    pub(crate) fn parse(text: &str) -> Option<Self> {
        if !text
            .bytes()
            .all(|byte| matches!(byte, b'0'..=b'9' | b'a'..=b'f'))
        {
            return None;
        }
        unhex(text).map(Self)
    }

    pub(crate) fn encode(self) -> String {
        hex(&self.0)
    }

    pub(crate) fn projects_path(self) -> String {
        format!("{PROJECTS_LIST}{}", self.encode())
    }
}

#[derive(Clone, Copy)]
pub(crate) enum Action {
    Grant,
    Revoke,
    Check,
    ProjectsList(GrantId),
}

impl Action {
    pub(crate) fn parse(method: &Method, route: &str) -> Option<Self> {
        match (method, route) {
            (&Method::POST, GRANT) => Some(Self::Grant),
            (&Method::POST, REVOKE) => Some(Self::Revoke),
            (&Method::GET, CHECK) => Some(Self::Check),
            (&Method::GET, route) => {
                GrantId::parse(route.strip_prefix(PROJECTS_LIST)?).map(Self::ProjectsList)
            }
            _ => None,
        }
    }
}

#[test]
fn sdk_routes_are_exact_and_only_list_projects() {
    let id = GrantId([0xab; 16]);
    let data = id.projects_path();
    assert!(
        matches!(Action::parse(&Method::GET, &data), Some(Action::ProjectsList(got)) if got == id)
    );
    for (method, path) in [
        (Method::POST, data.clone()),
        (Method::GET, format!("{data}?archived=include")),
        (Method::GET, format!("{data}/../admin/stop")),
        (Method::GET, data.to_uppercase()),
        (Method::GET, format!("{PREFIX}admin/stop")),
        (Method::GET, GRANT.to_owned()),
        (Method::GET, REVOKE.to_owned()),
        (Method::POST, CHECK.to_owned()),
    ] {
        assert!(Action::parse(&method, &path).is_none());
    }
}
