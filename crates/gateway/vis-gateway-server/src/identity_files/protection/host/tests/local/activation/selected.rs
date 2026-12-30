use super::*;
use crate::identity_files::bootstrap::Migration;
use crate::store::backend::Backend;
use vis_store::{NavigationStore, NewProject};
use vis_store_sqlite::SqliteStore;

struct Trial<'a>(Migration<'a>);

impl ActivationHost for Trial<'_> {
    fn authorize(&mut self, plan: &StoragePlan<'_>) -> Result<(), StoreError> {
        assert_eq!(plan.home, self.0.home);
        assert_eq!(plan.store, KeyStore::Passphrase);
        Ok(())
    }

    fn stage(&mut self, pair: Installation) -> Result<[u8; 32], StoreError> {
        self.0.stage(pair)
    }

    fn verify(&self, activation: &Activation) -> Result<(), StoreError> {
        self.0.verify(activation)
    }
}

fn seed(dir: &Path, name: &str) -> Vec<u8> {
    let store = SqliteStore::open(dir).unwrap();
    store
        .project_create(&NewProject {
            name: name.into(),
            ..Default::default()
        })
        .unwrap();
    drop(store);
    fs::read(dir.join("store.db")).unwrap()
}

#[test]
fn local_activation_uses_selected_store_on_restart() {
    let host = fixture("activate-selected", true);
    let default = host.home.join("vis.mdb");
    let selected = host.home.join("vis-rust.mdb");
    let original = seed(&default, "Default");
    let expected = seed(&selected, "Selected");
    let (globals, command) =
        vis_cli::parse(["gateway", "start", "--db", selected.to_str().unwrap()].map(str::to_owned));
    let vis_cli::Command::Local(vis_cli::LocalCommand::Start, args) = command else {
        panic!("expected a gateway start");
    };
    let options = crate::Options::for_start(&globals, &args).unwrap();
    let backend = Backend::configured(None, &options.db, options.db_default).unwrap();
    assert_eq!(Path::new(backend.path()), selected);
    let source = |dir: &str| Migration::new(&host.home, &host.owner, &[], dir).map(Trial);
    let mut trial = source(backend.path()).unwrap();
    let active = attempt(&host, Some(Input::Setup), Some(PASSWORD), |launcher| {
        launcher.activate(&mut trial)
    })
    .unwrap();
    let reopen = |password: &[u8]| {
        let fresh = source(backend.path())?;
        attempt(&host, Some(Input::Unlock), Some(password), |launcher| {
            launcher.start(&host.home, IdentityMode::Auto, KeyStore::Auto, &fresh)
        })
    };
    assert!(reopen(b"wrong").is_err());
    assert_eq!(fs::read(default.join("store.db")).unwrap(), original);
    assert_eq!(fs::read(selected.join("store.db")).unwrap(), expected);
    let moved = host.home.join("unselected");
    fs::rename(&default, &moved).unwrap();
    assert_eq!(reopen(PASSWORD), Ok(active));
    assert!(!default.exists());
    fs::rename(&selected, &default).unwrap();
    assert!(reopen(PASSWORD).is_err());
    assert!(!selected.exists());
    fs::rename(&moved, &selected).unwrap();
    assert!(reopen(PASSWORD).is_err());
    assert_eq!(trial.stage(active.installation), Err(Conflict));
    assert_eq!(fs::read(selected.join("store.db")).unwrap(), original);
}
