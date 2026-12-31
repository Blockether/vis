//! Select the LOCAL agent only from the build-pinned grant.
use super::{Arguments, Globals, Name, Path, Var, argument, io};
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

pub(super) fn reject_remote(globals: &Globals) -> io::Result<()> {
    if globals.gateway.is_some()
        || globals.gateway_token.is_some()
        || [Var::GatewayUrl, Var::GatewayToken]
            .into_iter()
            .any(has_env)
    {
        return Err(argument(
            "LOCAL CLI does not accept a gateway address or token.",
        ));
    }
    Ok(())
}

pub(super) fn validate(globals: &Globals, args: &Arguments) -> io::Result<()> {
    reject_remote(globals)?;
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn local_does_not_reinterpret_explicit_legacy_arguments() {
        for globals in [
            Globals {
                gateway: Some("localhost".into()),
                ..Globals::default()
            },
            Globals {
                gateway_token: Some(String::new()),
                ..Globals::default()
            },
        ] {
            assert_eq!(
                reject_remote(&globals).unwrap_err().kind(),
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
