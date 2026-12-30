//! Authority for one message on the normal queue. Persistence preserves its
//! provenance, never its ability to start work or publish after a restart.
use serde::{Deserialize, Serialize};
use std::sync::Arc;

/// The registry was busy before checking access. No work has run.
#[derive(Debug)]
pub struct HandoffBusy;

pub trait Handoff: Send + Sync {
    /// Call once under current identity, sharing, audience and project guards.
    fn guarded(&self, work: &mut dyn FnMut());
    /// A stream can wait asynchronously instead of blocking its executor.
    fn try_guarded(&self, work: &mut dyn FnMut()) -> Result<(), HandoffBusy> {
        self.guarded(work);
        Ok(())
    }
    /// Only the selected result of this operation, never a transcript.
    fn publish(&self, text: String, files: Vec<CopyFile>) -> crate::ports::BoxFuture<'_, ()>;
}

#[derive(Debug)]
pub struct CopyFile {
    pub name: String,
    pub bytes: Vec<u8>,
}

/// Binds Direct history to the sender and the original Space membership.
#[derive(Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(transparent)]
pub struct DirectHistoryScope(pub [u8; 32]);

impl std::fmt::Debug for DirectHistoryScope {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("DirectHistoryScope").finish_non_exhaustive()
    }
}

#[derive(Clone, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct Sharing {
    pub space: String,
    pub message: Option<i64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    request_fingerprint: Option<[u8; 32]>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    direct_history: Option<DirectHistoryScope>,
    #[serde(skip)]
    approval: Option<Arc<dyn Handoff>>,
}

impl std::fmt::Debug for Sharing {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Sharing")
            .field("message", &self.message)
            .finish_non_exhaustive()
    }
}
impl PartialEq for Sharing {
    fn eq(&self, other: &Self) -> bool {
        self.space == other.space
            && self.message == other.message
            && self.request_fingerprint == other.request_fingerprint
            && self.direct_history == other.direct_history
    }
}
impl Sharing {
    #[must_use]
    pub fn new(space: String, message: i64, approval: Arc<dyn Handoff>) -> Self {
        Self {
            space,
            message: Some(message),
            request_fingerprint: None,
            direct_history: None,
            approval: Some(approval),
        }
    }
    pub fn direct(space: String, approval: Arc<dyn Handoff>) -> Self {
        Self {
            space,
            message: None,
            request_fingerprint: None,
            direct_history: None,
            approval: Some(approval),
        }
    }
    /// Remember the exact direct request before masking or presentation changes.
    pub fn set_request_fingerprint(&mut self, original_text: &str) {
        self.request_fingerprint = Some(vis_codec::etag::sha256(original_text.as_bytes()));
    }

    #[must_use]
    pub fn request_fingerprint(&self) -> Option<[u8; 32]> {
        self.request_fingerprint
    }

    pub fn bind_direct_history(&mut self, scope: DirectHistoryScope) {
        self.direct_history = Some(scope);
    }

    #[must_use]
    pub fn direct_history_scope(&self) -> Option<DirectHistoryScope> {
        self.direct_history
    }

    pub fn hand_over<T>(&self, work: impl FnOnce() -> T) -> Option<T> {
        let mut work = Some(work);
        let mut result = None;
        self.approval.as_ref()?.guarded(&mut || {
            if let Some(take) = work.take() {
                result = Some(take());
            }
        });
        result
    }
    pub fn try_hand_over<T>(&self, work: impl FnOnce() -> T) -> Result<Option<T>, HandoffBusy> {
        let Some(approval) = &self.approval else {
            return Ok(None);
        };
        let mut work = Some(work);
        let mut result = None;
        let checked = approval.try_guarded(&mut || {
            if let Some(take) = work.take() {
                result = Some(take());
            }
        });
        // Never repeat work, even if a handoff reports contention after calling it.
        if result.is_none() {
            checked?;
        }
        Ok(result)
    }
    #[must_use]
    pub fn current(&self) -> bool {
        self.hand_over(|| ()).is_some()
    }
    pub fn publish(&self, text: String, files: Vec<CopyFile>) -> crate::ports::BoxFuture<'_, ()> {
        if let Some(approval) = &self.approval {
            return approval.publish(text, files);
        }
        Box::pin(std::future::ready(()))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    struct Current;
    impl Handoff for Current {
        fn guarded(&self, work: &mut dyn FnMut()) {
            work();
        }
        fn publish(&self, _: String, _: Vec<CopyFile>) -> crate::ports::BoxFuture<'_, ()> {
            panic!("restored authority")
        }
    }
    #[test]
    fn restoring_a_queued_question_does_not_restore_consent() {
        let original = Sharing::new("space".into(), 12, Arc::new(Current));
        assert!(original.current());
        let stored = vis_codec::json::to_vec(&original).unwrap();
        let restored: Sharing = serde_json::from_slice(&stored).unwrap();
        assert_eq!(restored, original);
        assert!(!restored.current());
        drop(restored.publish("private".into(), Vec::new()));
    }
}
