use StoreError::{Conflict, Corrupt, EntropyUnavailable, Locked, Unreadable};
use vis_codec::lock::Lock;
use vis_gateway_core::{
    ports::{
        Random,
        identity::{IdentityFiles, IdentitySecrets, IdentityStorage, StoreError},
    },
    testing::{CountedIds, ManualClock},
};

type Slot = Result<Option<u8>, StoreError>;
struct Files(Lock<Slot>);
impl IdentityFiles for Files {
    type Envelope = u8;
    type Prepared = u8;
    fn load(&self) -> Slot {
        self.0.get()
    }
    fn create(&self, envelope: &u8) -> Result<(), StoreError> {
        if self.load()?.is_some() {
            return Err(Conflict);
        }
        self.0.set(Ok(Some(*envelope)));
        Ok(())
    }
}
struct Secrets(Slot);
impl IdentitySecrets<u8> for Secrets {
    type Handle = u8;
    fn lookup(&self) -> Slot {
        self.0
    }
    fn validate(&self, record: &u8, handle: &u8) -> Result<(), StoreError> {
        if record == handle {
            Ok(())
        } else {
            Err(Corrupt)
        }
    }
}
fn inspect(file: Slot, key: Slot) -> Slot {
    let files = Files(Lock::new(file));
    let result = IdentityStorage {
        files: &files,
        secrets: &Secrets(key),
        clock: &ManualClock::new(0),
        entropy: &CountedIds::default(),
    }
    .inspect();
    assert_eq!(files.load(), file);
    result
}
#[test]
fn only_two_confirmed_absences_mean_an_empty_slot() {
    let present = Ok(Some(7));
    assert_eq!(inspect(Ok(None), Ok(None)), Ok(None));
    assert_eq!(inspect(present, present), present);
    assert_eq!(inspect(present, Ok(None)), Err(Corrupt));
    assert_eq!(inspect(Ok(None), present), Err(Corrupt));
    assert_eq!(inspect(present, Ok(Some(8))), Err(Corrupt));
    for error in [Locked, Corrupt, Unreadable] {
        for other in [present, Ok(None)] {
            assert_eq!(inspect(Err(error), other), Err(error));
            assert_eq!(inspect(other, Err(error)), Err(error));
        }
    }
}
#[test]
fn creation_cannot_replace_the_first_writer_or_repair_a_failed_read() {
    let files = Files(Lock::new(Ok(None)));
    files.create(&7).unwrap();
    assert_eq!(files.create(&8), Err(Conflict));
    assert_eq!(files.load(), Ok(Some(7)));
    for error in [Locked, Corrupt, Unreadable] {
        files.0.set(Err(error));
        assert_eq!(files.create(&8), Err(error));
        assert_eq!(files.load(), Err(error));
    }
}
struct Partial;
impl Random for Partial {
    fn fill(&self, bytes: &mut [u8]) -> bool {
        bytes[0] = 42;
        false
    }
}
#[test]
fn metadata_uses_host_time_and_rejects_partial_entropy() {
    let storage = IdentityStorage {
        files: &Files(Lock::new(Ok(None))),
        secrets: &Secrets(Ok(None)),
        clock: &ManualClock::new(1234),
        entropy: &CountedIds::default(),
    };
    let first = storage.stamp().unwrap();
    assert_eq!(first.created_at, 1234);
    assert_ne!(first.nonce, storage.stamp().unwrap().nonce);
    assert_eq!(
        IdentityStorage {
            entropy: &Partial,
            ..storage
        }
        .stamp(),
        Err(EntropyUnavailable)
    );
}
