//! LOCAL operator commands. No discovery, bearer or platform fallback.
use crate::{
    IdentityMode, KeyStore, Options,
    identity_files::protection::{
        LocalPassphrase, RecoveryError,
        host::{self, password::terminal},
    },
};
use std::path::Path;
use vis_cli::{Arguments, Globals, Name, Output};

#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum Action {
    Activate,
    Recover,
    Pair,
    Start,
}

/// The slot is a build input. Public command arguments never select a grant.
pub(crate) fn dispatch(action: Action, globals: &Globals, args: &Arguments) -> Option<Output> {
    run(
        option_env!("VIS_BUILD_IDENTITY_ROOT").map(Path::new),
        action,
        globals,
        args,
    )
}

/// None means this is an ordinary start or legacy pairing request. Once a local
/// grant is selected, all errors are terminal, including missing activation pins.
pub(crate) fn run(
    root: Option<&Path>,
    action: Action,
    globals: &Globals,
    args: &Arguments,
) -> Option<Output> {
    let offline = matches!(action, Action::Activate | Action::Recover) || args.flag(Name::Exchange);
    if action == Action::Pair && !offline && globals.gateway.is_some() {
        return None;
    }
    let unavailable = || {
        offline.then(|| {
            Output::user_error("LOCAL requires a protected launcher and a local passphrase grant.")
        })
    };
    let Some(root) = root else {
        return unavailable();
    };
    match host::local_passphrase(root) {
        Ok(false) => return unavailable(),
        Err(_) => {
            return Some(Output::user_error(
                "Cannot verify the protected host grant.",
            ));
        }
        Ok(true) => (),
    }
    Some(execute(root, action, globals, args).unwrap_or_else(Output::user_error))
}

fn execute(
    root: &Path,
    action: Action,
    globals: &Globals,
    args: &Arguments,
) -> Result<Output, &'static str> {
    if globals.gateway.is_some()
        || globals.gateway_token.is_some()
        || [
            Name::Advertise,
            Name::Pair,
            Name::TokenFile,
            Name::RequireToken,
        ]
        .iter()
        .any(|name| args.flag(*name))
        || !matches!(
            IdentityMode::parse(args)?,
            IdentityMode::Auto | IdentityMode::Local
        )
        || !matches!(
            KeyStore::parse(args)?,
            KeyStore::Auto | KeyStore::Passphrase
        )
    {
        return Err("LOCAL requires direct passphrase access, not remote or legacy flags.");
    }
    if args.repeated(Name::Db).count() > 1 || (action != Action::Start && !args.flag(Name::Db)) {
        return Err("Specify one explicit --db PATH for LOCAL.");
    }
    let options = Options::new(globals, args).map_err(|_| "Invalid LOCAL host options.")?;
    if options.managed || options.detached || options.owner.is_some() || !terminal::available() {
        return Err("LOCAL requires a direct foreground terminal.");
    }
    let home = options.home.clone();
    let launcher = LocalPassphrase::new(root, &home);
    let db = Path::new(&options.db);
    match action {
        Action::Activate => {
            launcher.initialize_store(db, terminal::consent)
                .map_err(|_| "LOCAL activation not confirmed. Check the selected store with gateway start before retrying. Never replace existing keys.")?;
            Ok(Output::stdout(
                "LOCAL activated. Keep the Recovery Key offline. No listener started.\n",
            ))
        }
        Action::Recover => {
            launcher.recover_store(db).map_err(|error| match error {
                RecoveryError::Unchanged(_) => "LOCAL recovery refused. Passphrase unchanged.",
                RecoveryError::PublicationUnconfirmed => "Passphrase update not confirmed. Verify the new passphrase with gateway start. Do not restore old files.",
            })?;
            Ok(Output::stdout(
                "LOCAL passphrase replaced. Both identities are unchanged.\n",
            ))
        }
        Action::Pair if args.flag(Name::Exchange) => {
            let exchange = args
                .value(Name::Exchange)
                .ok_or("Missing LOCAL exchange directory.")?;
            let surface = if args.flag(Name::Native) {
                crate::client_proof::enrollment::Surface::Native
            } else {
                crate::client_proof::enrollment::Surface::Browser
            };
            launcher.pair_offline(db, Path::new(exchange), surface).map_err(
                |_| "LOCAL device enrollment not confirmed. Check device state before retrying.",
            )?;
            Ok(Output::stdout("LOCAL owner device paired.\n"))
        }
        Action::Start | Action::Pair => {
            let serve = crate::DEVELOPMENT_IDENTITY
                && (action == Action::Pair || IdentityMode::parse(args)? == IdentityMode::Local);
            let result = if serve {
                crate::server::identity::local::check_development(&options)?;
                #[cfg(target_os = "linux")]
                let _ = vis_tools::jail::userns::proxy_available();
                launcher.start_local(options, action == Action::Pair)
            } else {
                launcher.with_site(db, |_| Ok(Err("LOCAL unlocked. No listener started. Use an explicit development LOCAL launch for serving.")))
            };
            result.map_err(
                |_| "LOCAL unlock failed. Check the installation, database and device records.",
            )??;
            Ok(Output::stdout(""))
        }
    }
}
