use std::cell::RefCell;
use vis_core::store::{SettingChanges, SettingOwner, Settings, Store, StoreError, StoreFuture};

/// Holds global settings in worker memory. Other store operations stay unavailable.
#[derive(Default)]
pub(crate) struct MemoryStore(RefCell<Settings>);

impl Store for MemoryStore {
    fn settings_read(&self, owner: SettingOwner) -> StoreFuture<'_, Settings> {
        Box::pin(async move {
            if owner != SettingOwner::Global {
                return Err(StoreError::Unavailable);
            }
            Ok(self.0.borrow().clone())
        })
    }

    fn settings_write(
        &self,
        owner: SettingOwner,
        expected: Settings,
        changes: SettingChanges,
    ) -> StoreFuture<'_, Settings> {
        Box::pin(async move {
            if owner != SettingOwner::Global {
                return Err(StoreError::Unavailable);
            }
            let mut rows = self.0.borrow_mut();
            if *rows != expected {
                return Err(StoreError::Conflict);
            }
            for (key, value) in changes {
                if let Some(value) = value {
                    rows.insert(key, value);
                } else {
                    rows.remove(&key);
                }
            }
            Ok(rows.clone())
        })
    }
}
