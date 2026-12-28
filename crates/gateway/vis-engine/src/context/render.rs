//! Last mile only. Never recover state from a rendered line.
use super::Snapshot;
use vis_contract::{context::VersionControlKind, sessions::SessionRole};

pub const SHELL_UPDATE_HEADER: &str = "Shell · ";

// A command or a fact must not add another prompt line.
pub fn inline(text: &str) -> String {
    let mut out = String::with_capacity(text.len());
    for c in text.chars() {
        if c.is_control() || matches!(c, '\u{2028}' | '\u{2029}') {
            out.extend(c.escape_default());
        } else {
            out.push(c);
        }
    }
    out
}

/// The first line of the prompt about the session: only what stays the same in each step.
pub fn session_snapshot(session: &Snapshot, intro: Option<&str>) -> Option<String> {
    let project = session
        .session_env
        .as_ref()
        .and_then(|env| env.project.as_ref());
    let host = session.session_env.as_ref().map(|env| &env.host);
    let agent = &session.session_agent;
    let vc = session.session_vc.as_ref().map(|vc| vc.kind);
    let access = session.session_access.as_ref();
    let parts = [
        session
            .session_root
            .as_deref()
            .filter(|root| !root.is_empty()),
        host.map(|host| host.os.as_str()).map(shown),
        host.and_then(|host| host.shell.as_deref()).map(shown),
        project
            .and_then(|project| project.primary_language.as_deref())
            .map(shown),
        project.map(|project| project.kind.wire()),
        vc.filter(|kind| *kind != VersionControlKind::None)
            .map(VersionControlKind::wire),
        (agent.role != SessionRole::Leader).then(|| agent.role.wire()),
        (!agent.interactive).then_some("non-interactive"),
        access.filter(|access| access.is_jailed).map(|_| "jailed"),
    ];
    let parts: Vec<_> = parts.into_iter().flatten().map(inline).collect();
    (!parts.is_empty()).then(|| {
        let intro = intro.unwrap_or("Context:");
        format!("{intro} {}", parts.join(" · "))
    })
}

/// The name of a system or a language as people write it.
fn shown(name: &str) -> &str {
    match name {
        "macos" => "macOS",
        "rust" => "Rust",
        _ => name,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_contract::context::{
        Access, AccessChangesRequire, Environment, Host, Position, Project, ProjectKind,
        VersionControl,
    };
    use vis_contract::sessions::SessionAgent;

    fn session(role: SessionRole, interactive: bool) -> Snapshot {
        let scope = Position {
            turn: 1,
            iter: 1,
            next_form: 1,
        };
        let agent = SessionAgent::new(role, "s".into(), "l".into(), interactive);
        Snapshot::new(
            "s".into(),
            1,
            scope,
            agent,
            None,
            Vec::new(),
            Default::default(),
        )
    }

    #[test]
    fn a_leader_with_a_person_and_no_project_needs_no_line() {
        assert_eq!(
            session_snapshot(&session(SessionRole::Leader, true), None),
            None
        );
    }

    #[test]
    fn the_line_has_each_stable_fact_once_and_in_order() {
        let mut session = session(SessionRole::Subagent, false);
        session.session_root = Some("~/a\nb".into());
        session.session_vc = Some(VersionControl {
            kind: VersionControlKind::Git,
        });
        session.session_env = Some(Environment {
            project: Some(Project {
                primary_language: Some("rust".into()),
                ..Project::new(ProjectKind::Monorepo)
            }),
            ..Environment::new(Host {
                os: "macos".into(),
                shell: Some("zsh".into()),
            })
        });
        session.session_access = Some(Access {
            is_jailed: true,
            changes_require: AccessChangesRequire::Reload,
        });
        assert_eq!(
            session_snapshot(&session, Some("Here:")).as_deref(),
            Some(
                "Here: ~/a\\nb · macOS · zsh · Rust · monorepo · git · subagent · non-interactive · jailed"
            )
        );
        session.session_vc = Some(VersionControl {
            kind: VersionControlKind::None,
        });
        let line = session_snapshot(&session, None).unwrap();
        assert!(line.starts_with("Context: ~/a"), "{line}");
        assert!(!line.contains("none"), "{line}");
    }
}
