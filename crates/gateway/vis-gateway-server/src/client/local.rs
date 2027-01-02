//! Select the LOCAL agent only from the build-pinned grant.
use super::{
    Arguments, Bytes, Endpoint, Globals, Method, Name, Output, Path, SLOW, Var, argument,
    http_error, io,
};
use crate::identity_files::protection::host;

pub(super) fn root() -> io::Result<Option<&'static Path>> {
    let root = option_env!("VIS_BUILD_IDENTITY_ROOT").map(Path::new);
    #[cfg(test)]
    let root = FIXTURE.with(|slot| slot.get()).or(root);
    let Some(root) = root else {
        return Ok(None);
    };
    host::local_passphrase(root)
        .map(|local| local.then_some(root))
        .map_err(|_| io::Error::other("Cannot verify the protected host grant."))
}

#[cfg(test)]
thread_local! {
    pub(super) static FIXTURE: std::cell::Cell<Option<&'static Path>> = const {std::cell::Cell::new(None)};
}

fn has_env(var: Var) -> bool {
    // Reject even empty and non-Unicode explicit settings. Do not silently
    // reinterpret a legacy invocation as an authenticated LOCAL request.
    vis_contract::env::read(var.name()).is_some()
}

pub(super) fn reject_gateway_overrides(globals: &Globals) -> io::Result<()> {
    if globals.gateway_token.is_some()
        || [Var::GatewayUrl, Var::GatewayToken]
            .into_iter()
            .any(has_env)
    {
        return Err(argument(
            "LOCAL CLI does not accept legacy gateway URL or token overrides.",
        ));
    }
    Ok(())
}

pub(super) fn validate(globals: &Globals, args: &Arguments) -> io::Result<()> {
    reject_gateway_overrides(globals)?;
    if globals
        .gateway
        .as_deref()
        .is_some_and(|alias| !crate::local_agent::valid_alias(alias))
    {
        return Err(argument(
            "Invalid REMOTE alias. Use 1 to 31 lowercase letters, digits or hyphens, starting with a letter; 'local' is reserved.",
        ));
    }
    if globals.user_home.is_some()
        || [
            Name::Db,
            Name::Host,
            Name::Port,
            Name::TokenFile,
            Name::RequireToken,
            Name::Advertise,
            Name::Pair,
            Name::Identity,
            Name::KeyStore,
            Name::Native,
            Name::Exchange,
        ]
        .into_iter()
        .any(|name| args.flag(name))
        || [
            Var::DbPath,
            Var::VisHome,
            Var::GatewayManaged,
            Var::GatewayOwnerPid,
        ]
        .into_iter()
        .any(has_env)
    {
        return Err(argument(
            "LOCAL CLI uses the pinned installation, not legacy gateway or database settings.",
        ));
    }
    Ok(())
}

/// Send the invitation from the hidden foreground TTY straight to the pinned agent.
pub(super) fn pair(endpoint: &Endpoint, alias: &str) -> io::Result<Output> {
    use crate::identity_files::protection::host::password::terminal::hidden_input;

    let line = hidden_input(b"Paste REMOTE invitation (input hidden): ", false).map_err(|_| {
        argument("REMOTE pairing requires a foreground terminal and one invitation line.")
    })?;
    if line.is_empty() {
        return Err(argument("Paste one REMOTE invitation line."));
    }
    let reply = endpoint.exchange(
        Method::POST,
        "/pair",
        Some(("text/plain", Bytes::from_owner(line))),
        SLOW,
        4096,
        "text/plain",
    )?;
    if !reply.status.is_success() {
        // Never print a pairing error body; it could contain the invitation.
        return Err(http_error(reply.status, Some("REMOTE pairing refused.")));
    }
    let code = comparison_code(&reply.body)?;
    Ok(Output::stdout(format!(
        "Comparison code: {code}\nAsk the owner to compare the code and approve in Companion. Then run: vis --gateway {alias} gateway status\n"
    )))
}

fn approve_sdk(target: &str) -> io::Result<()> {
    use crate::identity_files::protection::host::password::terminal::hidden_input;

    let prompt = format!(
        "Allow trusted host SDKs to list projects on {target} until revoked or LOCAL stops.\r\nType GRANT to confirm: "
    );
    let consent = hidden_input(prompt.as_bytes(), false)
        .map_err(|_| argument("SDK grant requires a foreground terminal."))?;
    if consent.as_slice() != b"GRANT" {
        return Err(argument("SDK grant not confirmed."));
    }
    Ok(())
}

pub(super) fn sdk(
    endpoint: &Endpoint,
    globals: &Globals,
    command: vis_cli::SdkCommand,
    args: &Arguments,
) -> io::Result<Output> {
    use crate::local_agent::sdk::{CHECK, GRANT, GrantId, PROJECTS_READ, REVOKE};
    use vis_cli::SdkCommand;

    if command != SdkCommand::ProjectsList && args.value(Name::Scope) != Some(PROJECTS_READ) {
        return Err(argument("SDK scope must be projects-read."));
    }
    let data;
    let (method, path) = match command {
        SdkCommand::Grant => {
            approve_sdk(globals.gateway.as_deref().unwrap_or("LOCAL"))?;
            (Method::POST, GRANT)
        }
        SdkCommand::Revoke => (Method::POST, REVOKE),
        SdkCommand::Check => (Method::GET, CHECK),
        SdkCommand::ProjectsList => {
            data = args
                .value(Name::Id)
                .and_then(GrantId::parse)
                .ok_or_else(|| argument("Invalid SDK grant ID."))?
                .projects_path();
            (Method::GET, data.as_str())
        }
    };
    let reply = endpoint.exchange(
        method,
        path,
        None,
        SLOW,
        super::ANSWER_LIMIT,
        "application/json",
    )?;
    if matches!(
        reply.status,
        hyper::StatusCode::UNAUTHORIZED | hyper::StatusCode::FORBIDDEN
    ) {
        return Ok(Output {
            code: 3,
            ..Output::user_error("SDK authorization denied.")
        });
    }
    if !reply.status.is_success() {
        return Err(http_error(reply.status, Some("SDK request failed.")));
    }
    let stdout =
        std::str::from_utf8(&reply.body).map_err(|_| io::Error::other("Invalid SDK reply."))?;
    Ok(Output::stdout(stdout))
}

fn comparison_code(body: &[u8]) -> io::Result<&str> {
    std::str::from_utf8(body)
        .ok()
        .filter(|text| text.len() == 6 && text.bytes().all(|byte| byte.is_ascii_digit()))
        .ok_or_else(|| io::Error::other("Invalid REMOTE comparison code."))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn pinned_local_accepts_remote_alias_but_not_legacy_overrides() {
        let argv = ["--gateway", "office-2", "projects", "list"];
        let (mut globals, command) = vis_cli::parse(argv.map(str::to_owned));
        let vis_cli::Command::Local(
            vis_cli::LocalCommand::Projects(super::super::Projects::List),
            args,
        ) = command
        else {
            panic!("expected a project list from normal argv");
        };
        validate(&globals, &args).unwrap();
        for alias in ["local", "Office", "a/b", "example.com", "127.0.0.1:3912"] {
            globals.gateway = Some(alias.into());
            assert_eq!(
                validate(&globals, &args).unwrap_err().kind(),
                io::ErrorKind::InvalidInput
            );
        }
        globals.gateway = Some("office-2".into());
        globals.gateway_token = Some("legacy".into());
        assert_eq!(
            validate(&globals, &args).unwrap_err().kind(),
            io::ErrorKind::InvalidInput
        );
    }

    #[test]
    fn remote_comparison_code_must_be_exactly_six_ascii_digits() {
        assert_eq!(comparison_code(b"001234").unwrap(), "001234");
        for body in [b"12345".as_slice(), b"123456\n", b"12345a", b"12345\xff"] {
            assert!(comparison_code(body).is_err());
        }
    }

    #[test]
    fn local_does_not_reinterpret_explicit_legacy_arguments() {
        for globals in [
            Globals {
                gateway: Some("http://localhost".into()),
                ..Globals::default()
            },
            Globals {
                gateway_token: Some(String::new()),
                ..Globals::default()
            },
        ] {
            assert_eq!(
                validate(&globals, &Arguments::default())
                    .unwrap_err()
                    .kind(),
                io::ErrorKind::InvalidInput
            );
        }
        for name in [Name::Db, Name::Port, Name::RequireToken, Name::TokenFile] {
            let mut args = Arguments::default();
            args.give(name, Some("legacy".into()));
            assert_eq!(
                validate(&Globals::default(), &args).unwrap_err().kind(),
                io::ErrorKind::InvalidInput
            );
        }
    }
}
