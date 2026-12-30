mod rebuild;
mod selected;

use super::*;
use crate::identity_files::bootstrap::{Activation, ActivationHost, StoragePlan};

#[derive(Default)]
struct Approval {
    consent: bool,
    staged: Option<Installation>,
    interrupt: bool,
}

impl ActivationHost for Approval {
    fn authorize(&mut self, plan: &StoragePlan<'_>) -> Result<(), StoreError> {
        assert_eq!(plan.store, KeyStore::Passphrase);
        assert!(plan.notice().contains("Argon2id"));
        assert_ne!(Some(plan.slots.gateway), plan.slots.owner);
        self.consent.then_some(()).ok_or(Conflict)
    }

    fn stage(&mut self, pair: Installation) -> Result<[u8; 32], StoreError> {
        assert!(pair.owner.is_some());
        assert_eq!(*self.staged.get_or_insert(pair), pair);
        (!self.interrupt).then_some([7; 32]).ok_or(Conflict)
    }

    fn verify(&self, activation: &Activation) -> Result<(), StoreError> {
        (self.staged == Some(activation.installation) && activation.migration == [7; 32])
            .then_some(())
            .ok_or(Conflict)
    }
}

#[test]
fn local_activation_requires_consent_before_setup() {
    let host = fixture("activate-consent", true);
    let mut approval = Approval::default();
    let activate = |approval: &mut Approval, expected| {
        attempt(&host, expected, Some(PASSWORD), |launcher| {
            launcher.activate(approval)
        })
    };
    assert!(activate(&mut approval, None).is_err());
    assert!(!host.root.join("installation.intent").exists());
    approval.consent = true;
    let active = activate(&mut approval, Some(Input::Setup)).unwrap();
    assert_eq!(approval.staged, Some(active.installation));
}

/// Real native dispatch with the fixture grant instead of a build-time path.
pub(in crate::identity_files::protection::host) fn terminal_operator() {
    use vis_cli::{Command, Local};
    let host = fixture("operator", true);
    let db = host.home.join("owner.mdb");
    let invoke = |verb: &str, extra: &[&str]| {
        let (mut globals, command) = vis_cli::parse(
            ["gateway", verb, "--db", db.to_str().unwrap()]
                .into_iter()
                .chain(extra.iter().copied())
                .map(str::to_owned),
        );
        globals.user_home = Some(host.dir.to_str().unwrap().to_owned());
        let Command::Local(command, args) = command else {
            panic!("expected a local command")
        };
        let hook = |_: &Path, _: IdentityMode, _: KeyStore| -> std::io::Result<()> {
            panic!("legacy service hook must not run")
        };
        crate::NativeLocal(hook, Some(&host.root)).execute(&globals, command, args)
    };
    assert_ne!(invoke("activate", &[]).code, 0);
    assert!(!db.exists());
    assert!(!host.root.join("installation.intent").exists());
    assert_eq!(invoke("activate", &[]).code, 0);
    assert_ne!(invoke("activate", &[]).code, 0);
    for flag in [
        "--identity=disabled",
        "--identity=remote",
        "--key-store=platform",
        "--pair",
        "--require-token",
    ] {
        assert_ne!(invoke("start", &[flag]).code, 0);
    }
    let (globals, pair) = vis_cli::parse(["gateway", "pair"].map(str::to_owned));
    let Command::Gateway(vis_cli::GatewayCommand::Pair, args) = pair else {
        panic!("expected pair")
    };
    let refused = crate::local_operator::run(
        Some(&host.root),
        crate::local_operator::Action::Pair,
        &globals,
        &args,
    )
    .unwrap();
    assert!(refused.stderr.contains("--exchange"));
    assert_eq!(invoke("recover", &[]).code, 0);
    assert!(invoke("start", &[]).stderr.contains("unlock failed"));
    let verified = invoke("start", &[]);
    assert_ne!(verified.code, 0);
    assert!(verified.stderr.contains("LOCAL unlocked"));
    let ledger = std::fs::read_dir(&host.root)
        .unwrap()
        .flatten()
        .map(|entry| entry.path().join("login/client-credentials.sqlite"))
        .find(|file| file.is_file())
        .unwrap();
    std::fs::remove_file(&ledger).unwrap();
    assert!(invoke("start", &[]).stderr.contains("unlock failed"));
    assert!(!ledger.exists());
    assert!(!host.home.join("gateway.token").exists());
}

/// Exercise native CLI dispatch, stopping before a runtime or listener exists.
pub(in crate::identity_files::protection::host) fn terminal_activation() {
    use vis_cli::Local;
    let host = fixture("activate-terminal", true);
    let mut approval = approved();
    let active = LocalPassphrase::new(&host.root, &host.home)
        .activate(&mut approval)
        .unwrap();
    let launcher = LocalPassphrase::new(&host.root, &host.home);
    let verified = Cell::new(None);
    let hook = launcher.launcher(&approval, |pair| {
        assert_eq!(verified.replace(Some(pair)), None);
        Err(std::io::Error::other("fixture stops before serving"))
    });
    let (mut globals, command) = vis_cli::parse(["gateway", "start"].map(str::to_owned));
    globals.user_home = Some(host.dir.to_str().unwrap().to_owned());
    let vis_cli::Command::Local(vis_cli::LocalCommand::Start, args) = command else {
        panic!("expected a gateway start");
    };
    let output =
        crate::NativeLocal(hook, None).execute(&globals, vis_cli::LocalCommand::Start, args);
    assert_eq!(verified.get(), Some(active));
    assert_ne!(output.code, 0);
    assert!(output.stderr.contains("fixture stops before serving"));
}

#[test]
fn local_activation_refuses_physical_overlap_before_input() {
    let host = fixture("activate-overlap", true);
    fs::remove_dir(&host.home).unwrap();
    symlink(&host.owner, &host.home).unwrap();
    let mut approval = approved();
    let read = |_: Input| Err(Conflict);
    let launcher = LocalPassphrase::new(&host.root, &host.home).reading(&read);
    assert!(matches!(
        launcher.activate(&mut approval),
        Err(StoreError::Conflict)
    ));
    assert!(with_reader(&host.root, &host.home, &read, |_, _| Ok(())).is_err());
}

pub(in crate::identity_files::protection::host) fn redirected_activation() {
    let host = fixture("activate-fifo", true);
    let mut approval = approved();
    attempt(&host, Some(Input::Setup), Some(PASSWORD), |launcher| {
        launcher.activate(&mut approval)
    })
    .unwrap();
    let launcher = LocalPassphrase::new(&host.root, &host.home);
    let mut start = launcher.launcher(&approval, |_| panic!("no terminal"));
    let error = start(&host.home, IdentityMode::Auto, KeyStore::Auto).unwrap_err();
    assert!(error.to_string().contains("foreground terminal"));
}

pub(in crate::identity_files::protection::host) fn terminal_recovery() {
    let host = fixture("recover-terminal", true);
    let db = host.home.join("new.mdb");
    let launcher = LocalPassphrase::new(&host.root, &host.home);
    let active = launcher.initialize_store(&db, |_, _| Ok(())).unwrap();
    assert_eq!(launcher.recover_store(&db), Ok(active));
    assert!(launcher.reopen_store(&db).is_err());
    assert_eq!(launcher.reopen_store(&db), Ok(active));
}

fn approved() -> Approval {
    Approval {
        consent: true,
        ..Approval::default()
    }
}

fn attempt<T>(
    host: &Host,
    expected: Option<Input>,
    password: Option<&[u8]>,
    action: impl FnOnce(LocalPassphrase<'_>) -> Result<T, StoreError>,
) -> Result<T, StoreError> {
    let input = Cell::new(expected);
    let reader = |mode: Input| {
        let expected = input.take().expect("unexpected passphrase prompt");
        assert_eq!(
            std::mem::discriminant(&mode),
            std::mem::discriminant(&expected)
        );
        password.map(|p| Zeroizing::new(p.to_vec())).ok_or(Conflict)
    };
    let result = action(LocalPassphrase::new(&host.root, &host.home).reading(&reader));
    assert!(input.get().is_none());
    result
}

fn restart(
    host: &Host,
    approval: &Approval,
    input: Option<Input>,
) -> Result<Activation, StoreError> {
    attempt(host, input, Some(PASSWORD), |launcher| {
        launcher.start(&host.home, IdentityMode::Auto, KeyStore::Auto, approval)
    })
}

#[test]
fn local_activation_reconciles_pending_and_unacknowledged_publication() {
    let host = fixture("activate-retry", true);
    let mut approval = approved();
    let activate = |approval: &mut Approval, input| {
        attempt(&host, Some(input), Some(PASSWORD), |launcher| {
            launcher.activate(approval)
        })
    };
    assert!(restart(&host, &approval, None).is_err());
    approval.interrupt = true;
    assert!(activate(&mut approval, Input::Setup).is_err());
    let staged = approval.staged.unwrap();
    assert!(restart(&host, &approval, None).is_err());
    approval.interrupt = false;
    let active = activate(&mut approval, Input::Unlock).unwrap();
    assert_eq!(active.installation, staged);
    // Lost acknowledgement: verify the published snapshot, never stage again.
    approval.interrupt = true;
    assert_eq!(activate(&mut approval, Input::Unlock), Ok(active));
    assert_eq!(restart(&host, &approval, Some(Input::Unlock)), Ok(active));
    assert!(restart(&host, &approved(), Some(Input::Unlock)).is_err());
}

#[test]
fn local_activation_rejects_bad_input_and_untrusted_state() {
    let host = fixture("activate-deny", true);
    let mut approval = approved();
    let mut setup = |secret| {
        attempt(&host, Some(Input::Setup), secret, |launcher| {
            launcher.activate(&mut approval)
        })
    };
    assert!(setup(None).is_err());
    assert!(!host.root.join("installation.intent").exists());
    let active = setup(Some(PASSWORD)).unwrap();
    for input in [None, Some(b"wrong".as_slice())] {
        assert!(
            attempt(&host, Some(Input::Unlock), input, |launcher| {
                launcher.start(
                    &host.home,
                    IdentityMode::Local,
                    KeyStore::Passphrase,
                    &approval,
                )
            })
            .is_err()
        );
    }
    let launcher =
        LocalPassphrase::new(&host.root, &host.home).reading(&|_| panic!("unexpected prompt"));
    for (mode, store) in [
        (IdentityMode::Disabled, KeyStore::Auto),
        (IdentityMode::Remote, KeyStore::Passphrase),
        (IdentityMode::Local, KeyStore::External),
        (IdentityMode::Auto, KeyStore::Platform),
    ] {
        assert!(launcher.start(&host.home, mode, store, &approval).is_err());
    }
    let intent = host.owner.join("installation.intent");
    let owner_pin = fs::read(&intent).unwrap();
    fs::copy(host.root.join("installation.intent"), &intent).unwrap();
    assert!(restart(&host, &approval, None).is_err());
    fs::write(&intent, owner_pin).unwrap();
    let pins = host.root.join("installation.pins");
    let published = fs::read(&pins).unwrap();
    let mut broken = published.clone();
    *broken.last_mut().unwrap() ^= 1;
    fs::write(&pins, &broken).unwrap();
    assert!(restart(&host, &approval, Some(Input::Unlock)).is_err());
    assert_eq!(fs::read(&pins).unwrap(), broken);
    fs::write(pins, published).unwrap();
    for path in [
        intent,
        host.root.join("activation.pending"),
        host.root.join("installation.pins"),
    ] {
        let original = fs::read(&path).unwrap();
        fs::remove_file(&path).unwrap();
        assert!(restart(&host, &approval, None).is_err());
        assert!(!path.exists());
        let mut file = File::options()
            .write(true)
            .create_new(true)
            .mode(0o600)
            .open(path)
            .unwrap();
        file.write_all(&original).unwrap();
    }
    assert_eq!(restart(&host, &approval, Some(Input::Unlock)), Ok(active));
}
