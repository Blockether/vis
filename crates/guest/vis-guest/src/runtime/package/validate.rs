//! Field and combination checks shared by package hosts.

use super::{
    Browser, CliGrants, Commands, Descriptor, Manual, PackageOperation, Platform, Role, State,
    browser_path, unique,
};

pub(super) fn descriptor(d: &Descriptor) -> bool {
    let session = d.roles.contains(&Role::Session);
    let extension = d.roles.contains(&Role::Extension);
    let browser_session = d
        .browser
        .as_ref()
        .is_some_and(|b| b.launch.session.is_some());
    let browser_extension = d
        .browser
        .as_ref()
        .is_some_and(|b| b.launch.extension.is_some());
    let native_session = d.commands.as_ref().is_some_and(|c| c.session.is_some());
    let native_extension = d.commands.as_ref().is_some_and(|c| c.extension.is_some());
    let native_tool = d.commands.as_ref().is_some_and(|c| c.package.is_some());
    if !protocols(d, extension)
        || !valid_id(&d.id)
        || !non_blank(&d.version, 80)
        || !non_blank(&d.language, 80)
        || !non_blank(&d.display_name, 128)
        || d.roles.is_empty()
        || d.roles.len() != usize::from(session) + usize::from(extension)
        || d.session.is_some() != session
        || session != (native_session || browser_session)
        || extension != (browser_extension || native_extension && native_tool)
        || native_extension && !extension
        || native_tool && !(extension || d.cli.is_some())
        || d.cli.is_some() && !native_tool
        || d.browser.as_ref().is_some_and(|b| !browser(b))
        || d.discovery
            .as_ref()
            .is_some_and(|discovery| !extension || !discovery.valid())
        || d.docs.as_ref().is_some_and(|docs| !manual(docs))
        || d.commands
            .as_ref()
            .is_some_and(|c| !commands(c, session, extension, d.cli.is_some()))
        || d.platforms.as_ref().is_some_and(|platforms| {
            platforms.iter().any(|(tag, p)| {
                !platform_tag(tag) || !platform(p, session, extension, d.cli.is_some())
            })
        })
    {
        return false;
    }
    if let Some(cli) = &d.cli
        && (cli.operation.len() > 64
            || !cli
                .operation
                .as_bytes()
                .first()
                .is_some_and(u8::is_ascii_lowercase)
            || !cli
                .operation
                .bytes()
                .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit() || matches!(b, b'_' | b'-'))
            || cli.help.trim().is_empty()
            || cli.help.chars().count() > 1024
            || (cli.network.is_some() && cli.grants.is_some())
            || cli
                .grants
                .as_ref()
                .is_some_and(|grants| !cli_grants(grants)))
    {
        return false;
    }
    let relative = |value: &str| {
        !value.is_empty()
            && value.chars().count() <= 1024
            && !value.starts_with('/')
            && !value.contains(['\\', ':'])
            && !value.chars().any(char::is_control)
            && !value.split('/').any(|p| p == "..")
    };
    let text_bytes = |v: &str, max| !v.trim().is_empty() && v.len() <= max;
    if let Some(session) = &d.session {
        let name = &session.tool.name;
        let state = match &session.state {
            State::Stored {
                format_id,
                format_version,
                migrates_from,
            } => {
                non_blank(format_id, 128)
                    && (1..=9_007_199_254_740_991).contains(format_version)
                    && migrates_from
                        .as_ref()
                        .is_none_or(|digests| unique(digests, 64))
            }
            State::Ephemeral { ephemeral } => non_blank(ephemeral, 1024),
        };
        if !state
            || !non_blank(&session.tool.source_parameter, 128)
            || !text_bytes(&session.tool.description, 4096)
            || !text_bytes(&session.prompts.core, 32_768)
            || !text_bytes(&session.prompts.capabilities, 32_768)
            || session.presentation.as_ref().is_some_and(|p| {
                let lines = [
                    '\r', '\n', '\u{b}', '\u{c}', '\u{85}', '\u{2028}', '\u{2029}',
                ];
                p.context_intro
                    .as_ref()
                    .is_some_and(|intro| !non_blank(intro, 512) || intro.contains(lines))
                    || p.fold_call.as_ref().is_some_and(|call| {
                        call.chars().count() > 1024
                            || call.contains(lines)
                            || call.matches("{scope}").count() != 1
                    })
                    || p.guides.as_ref().is_some_and(|g| {
                        [
                            &g.council_lead,
                            &g.council_child,
                            &g.parent_history_hint,
                            &g.shell,
                            &g.council_messages,
                            &g.council_reply,
                            &g.history,
                            &g.mcp,
                        ]
                        .into_iter()
                        .flatten()
                        .any(|text| !non_blank(text, 4096))
                    })
            })
            || name.len() > 32
            || !name.as_bytes().first().is_some_and(u8::is_ascii_lowercase)
            || !name
                .bytes()
                .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit() || b == b'_')
        {
            return false;
        }
    }
    if let Some(sandbox) = &d.sandbox {
        if sandbox.environment.as_ref().is_some_and(|requests| {
            requests.len() > 16 || requests.iter().any(|r| !environment_name(&r.name))
        }) {
            return false;
        }
        if sandbox
            .boot_read
            .as_ref()
            .is_some_and(|paths| !unique(paths, 256) || paths.iter().any(|p| !relative(p)))
        {
            return false;
        }
        if sandbox
            .allocations
            .as_ref()
            .is_some_and(|names| !unique(names, 3))
        {
            return false;
        }
    }
    true
}

fn protocols(d: &Descriptor, extension: bool) -> bool {
    use super::super::PROTOCOL_VERSION;
    if d.descriptor_version != 3 {
        return d.protocol_version == Some(PROTOCOL_VERSION)
            && d.protocols.is_none()
            && d.session
                .as_ref()
                .is_none_or(|s| s.required_features.is_none());
    }
    d.protocol_version.is_none()
        && d.protocols
            .is_some_and(|p| p.session == 2 && p.extension == extension.then_some(PROTOCOL_VERSION))
        && d.session.as_ref().is_some_and(|s| {
            matches!(s.state, State::Stored { .. })
                && s.required_features.as_ref().is_none_or(|features| {
                    unique(features, 32) && features.iter().all(|feature| valid_id(feature))
                })
        })
}

fn browser(b: &Browser) -> bool {
    let entries = [&b.launch.session, &b.launch.extension, &b.launch.package];
    entries.iter().any(|entry| entry.is_some())
        && b.launch.extension.is_some() == b.launch.package.is_some()
        && entries
            .into_iter()
            .flatten()
            .all(|entry| browser_path(&entry.entry) && b.assets.contains_key(&entry.entry))
        && unique(&b.requires, 32)
        && b.requires.iter().all(|feature| valid_id(feature))
        && ["module-worker", "sandbox"]
            .iter()
            .all(|required| b.requires.iter().any(|found| found == required))
}

fn commands(c: &Commands, session: bool, extension: bool, cli: bool) -> bool {
    (session || c.session.is_none())
        && (extension || c.extension.is_none())
        && (extension || cli || c.package.is_none())
        && [&c.session, &c.extension, &c.package]
            .into_iter()
            .flatten()
            .all(|argv| {
                (1..=64).contains(&argv.len()) && argv.iter().all(|arg| arg.chars().count() <= 1024)
            })
}

/// A platform key such as `linux-x64`. A key that this build does not know is
/// valid, so a package that lists a dropped platform still loads.
fn platform_tag(tag: &str) -> bool {
    let word = |part: &str| {
        !part.is_empty()
            && part
                .bytes()
                .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit())
    };
    tag.len() <= 32
        && tag.starts_with(|c: char| c.is_ascii_lowercase())
        && tag
            .split_once('-')
            .is_some_and(|(os, arch)| word(os) && word(arch))
}

fn platform(p: &Platform, session: bool, extension: bool, cli: bool) -> bool {
    use PackageOperation::{Extension, Session, Tool};
    (p.commands.is_some() || p.unavailable.is_some())
        && p.commands
            .as_ref()
            .is_none_or(|c| commands(c, session, extension, cli))
        && p.unavailable.as_ref().is_none_or(|ops| {
            !ops.is_empty()
                && unique(ops, 3)
                && ops.iter().all(|op| match op {
                    Session => session && p.commands.as_ref().is_none_or(|c| c.session.is_none()),
                    Extension => {
                        extension && p.commands.as_ref().is_none_or(|c| c.extension.is_none())
                    }
                    Tool => extension && p.commands.as_ref().is_none_or(|c| c.package.is_none()),
                })
        })
}

fn manual(docs: &Manual) -> bool {
    let slug = |s: &str| s.len() <= 63 && token(s);
    let handle = |s: &str| {
        !s.is_empty()
            && s.bytes()
                .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'_' | b'-'))
    };
    (1..=64).contains(&docs.pages.len())
        && docs.pages.iter().all(|page| {
            slug(&page.slug)
                && non_blank(&page.title, 128)
                && non_blank(&page.blurb, 256)
                && page.label.as_ref().is_none_or(|s| non_blank(s, 80))
                && page
                    .aliases
                    .as_ref()
                    .is_none_or(|ss| unique(ss, 8) && ss.iter().all(|s| slug(s)))
                && page.path.len() <= 256
                && page
                    .path
                    .strip_suffix(".md")
                    .is_some_and(|s| s.split('/').all(handle))
        })
}

fn cli_grants(grants: &CliGrants) -> bool {
    grants
        .env
        .as_ref()
        .is_none_or(|names| unique(names, 32) && names.iter().all(|name| cli_env_name(name)))
        && grants
            .shared_dirs
            .as_ref()
            .is_none_or(|names| unique(names, 16) && names.iter().all(|name| valid_id(name)))
}

fn non_blank(text: &str, max: usize) -> bool {
    !text.trim().is_empty() && text.chars().count() <= max
}

/// An environment variable name a package can request: upper case ASCII, digits and `_`, at most 64
/// bytes, with a letter first.
pub fn environment_name(name: &str) -> bool {
    name.len() <= 64
        && name.as_bytes().first().is_some_and(u8::is_ascii_uppercase)
        && name
            .bytes()
            .all(|b| b.is_ascii_uppercase() || b.is_ascii_digit() || b == b'_')
}

fn token(value: &str) -> bool {
    value.as_bytes().first().is_some_and(u8::is_ascii_lowercase)
        && value
            .bytes()
            .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit() || b == b'-')
}

pub fn valid_id(id: &str) -> bool {
    id.len() <= 40 && token(id)
}

fn cli_env_name(name: &str) -> bool {
    name.len() <= 64
        && name
            .as_bytes()
            .first()
            .is_some_and(|b| b.is_ascii_alphabetic() || *b == b'_')
        && name.bytes().all(|b| b.is_ascii_alphanumeric() || b == b'_')
}
