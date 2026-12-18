use super::{Gateway, Home, Human, LocalFiles, fs, key};
use vis_gateway_core::ports::identity::StoreError;
use vis_gateway_server::identity_files::{
    bootstrap::{Enrollment, Installation, Slot, initialize},
    protection::{Policy, Protection, Secrets},
};

#[derive(Default)]
struct Pins {
    current: Option<Installation>,
    fail: bool,
}
impl Enrollment for Pins {
    fn current(&self) -> Result<Option<Installation>, StoreError> {
        Ok(self.current)
    }
    fn publish(&mut self, installation: Installation) -> Result<(), StoreError> {
        if self.fail || self.current.is_some() {
            return Err(StoreError::Conflict);
        }
        self.current = Some(installation);
        Ok(())
    }
}
fn launch(pins: &mut Pins, g: &Home, h: Option<&Home>) -> Result<Installation, StoreError> {
    let (a, b) = (key(1), key(2));
    let policy = Policy {
        ml_dsa65: Protection::Software,
        ed25519: Protection::Software,
    };
    let gateway = LocalFiles::open(&g.0, Gateway)?;
    let gs = Secrets::headless(Gateway, [1; 32], policy, &a)?;
    let gateway = Slot {
        files: &gateway,
        secrets: &gs,
    };
    if let Some(h) = h {
        let human = LocalFiles::open(&h.0, Human)?;
        let hs = Secrets::headless(Human, [2; 32], policy, &b)?;
        initialize(
            pins,
            &gateway,
            Some(Slot {
                files: &human,
                secrets: &hs,
            }),
        )
    } else {
        initialize(pins, &gateway, None)
    }
}
#[test]
fn retry_publication_then_reopen_without_replacing_either_identity() {
    let g = Home::new("boot-g");
    let h = Home::new("boot-h");
    let mut pins = Pins {
        fail: true,
        ..Pins::default()
    };
    let file = |home: &Home| home.0.join("identity.sealed");
    assert!(launch(&mut pins, &g, Some(&h)).is_err());
    assert!(pins.current.is_none());
    let original = || [fs::read(file(&g)).unwrap(), fs::read(file(&h)).unwrap()];
    let before = original();
    pins.fail = false;
    let first = launch(&mut pins, &g, Some(&h)).unwrap();
    assert_ne!(first.gateway, first.owner.unwrap());
    assert_eq!(pins.current, Some(first));
    assert_eq!(launch(&mut pins, &g, Some(&h)).unwrap(), first);
    assert!(launch(&mut pins, &g, None).is_err());
    assert_eq!(original(), before);
    fs::remove_file(file(&h)).unwrap();
    assert!(launch(&mut pins, &g, Some(&h)).is_err());
    assert!(!file(&h).exists());
    assert_eq!(pins.current, Some(first));
}
#[test]
fn remote_installation_never_acquires_local_owner() {
    let g = Home::new("remote-g");
    let h = Home::new("remote-h");
    let mut pins = Pins::default();
    let remote = launch(&mut pins, &g, None).unwrap();
    assert!(remote.owner.is_none());
    assert!(launch(&mut pins, &g, Some(&h)).is_err());
    assert_eq!(fs::read_dir(&h.0).unwrap().count(), 0);
    assert_eq!(launch(&mut pins, &g, None).unwrap(), remote);
}
