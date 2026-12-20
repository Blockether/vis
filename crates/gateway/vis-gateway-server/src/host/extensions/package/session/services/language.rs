//! Workers with the same gateway, root and grants share a change journal.
use super::{CallbackCancel, HostFailure, Services, Value};
use crate::review::history::Journal;
use std::{
    cell::RefCell,
    path::{Path, PathBuf},
    rc,
    sync::{Arc, Weak},
};
use vis_gateway_core::Gateway;
use vis_policy::Policy;

type Registry = Vec<(rc::Weak<Gateway>, Weak<Changes>)>;
thread_local! { static JOURNALS: RefCell<Registry> = const { RefCell::new(Vec::new()) }; }

pub(super) struct Changes {
    root: PathBuf,
    policy: Policy,
    journal: Journal,
}

impl Services {
    pub(in super::super) fn with_language(
        mut self,
        host: &super::super::HostContext,
        root: Option<&Path>,
        policy: &Policy,
        discovered: bool,
    ) -> Self {
        if !discovered
            && !host.session.is_empty()
            && host.gateway.strong_count() > 0
            && let Some(root) = root
        {
            self.language = Changes::bind(&host.gateway, root, policy);
        }
        self
    }
}

impl Changes {
    fn bind(gateway: &rc::Weak<Gateway>, root: &Path, policy: &Policy) -> Option<Arc<Self>> {
        if !policy.enabled
            || !policy
                .read_only
                .iter()
                .chain(&policy.read_write)
                .any(|p| p == root)
        {
            return None;
        }
        Some(JOURNALS.with_borrow_mut(|entries| {
            entries.retain(|(_, weak)| weak.strong_count() > 0);
            if let Some(changes) = entries
                .iter()
                .filter(|(owner, _)| owner.ptr_eq(gateway))
                .filter_map(|(_, weak)| weak.upgrade())
                .find(|changes| changes.root == root && changes.policy == *policy)
            {
                return changes;
            }
            let changes = Arc::new(Self {
                root: root.to_owned(),
                policy: policy.clone(),
                journal: Journal::default(),
            });
            entries.push((gateway.clone(), Arc::downgrade(&changes)));
            changes
        }))
    }

    pub(super) fn affected(
        &self,
        payload: &Value,
        cancel: &CallbackCancel,
    ) -> Result<Value, HostFailure> {
        match payload {
            Value::Null => Ok(self.journal.changes(&self.root, None)),
            Value::String(token) if token.len() <= 64 => {
                Ok(self.journal.changes(&self.root, Some(token)))
            }
            Value::Object(args) if args.len() == 2 => {
                let since = args
                    .get("since")
                    .and_then(Value::as_str)
                    .filter(|s| s.len() <= 64)
                    .ok_or(HostFailure)?;
                let ms = args
                    .get("wait_ms")
                    .and_then(Value::as_u64)
                    .filter(|n| *n <= 30_000)
                    .ok_or(HostFailure)?;
                self.journal
                    .wait(&self.root, since, ms, cancel)
                    .ok_or(HostFailure)
            }
            Value::String(_)
            | Value::Object(_)
            | Value::Bool(_)
            | Value::Number(_)
            | Value::Array(_) => Err(HostFailure),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn language_history_shares_only_the_same_root_and_policy() {
        let root = Path::new("/project");
        let child = root.join("child");
        let gateway = rc::Weak::new();
        let mut policy = Policy {
            enabled: true,
            read_only: vec![root.into(), child.clone()],
            ..Policy::default()
        };
        let first = Changes::bind(&gateway, root, &policy).unwrap();
        let peer = Changes::bind(&gateway, root, &policy).unwrap();
        let other = Changes::bind(&gateway, &child, &policy).unwrap();
        assert!(Arc::ptr_eq(&first, &peer));
        assert!(!Arc::ptr_eq(&first, &other));

        policy.read_only.truncate(1);
        let narrow = Changes::bind(&gateway, root, &policy).unwrap();
        assert!(!Arc::ptr_eq(&first, &narrow));
        let weak = Arc::downgrade(&first);
        drop(first);
        drop(peer);
        assert!(weak.upgrade().is_none());
    }

    #[test]
    fn language_history_requires_an_explicit_root_grant() {
        let root = Path::new("/project");
        let gateway = rc::Weak::new();
        let mut policy = Policy {
            read_write: vec![root.into()],
            ..Policy::default()
        };
        assert!(Changes::bind(&gateway, root, &policy).is_none());
        policy.enabled = true;
        assert!(Changes::bind(&gateway, &root.join("child"), &policy).is_none());
        assert!(Changes::bind(&gateway, root, &policy).is_some());
    }
}
