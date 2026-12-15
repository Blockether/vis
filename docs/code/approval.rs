//! Offline design example. No network, credentials or Vis runtime required.
//! rustc --edition 2024 --test approval.rs -o approval-test && ./approval-test
use std::sync::Mutex;

// The gateway derives these fields, never the model. The digests below stand
// for canonical arguments and immutable secret bindings, not the UI preview.
#[derive(Clone, PartialEq, Eq)]
struct Operation {
    user: u64,
    session: u64,
    activation: u64,
    server_revision: u64,
    tool: &'static str,
    arguments: [u8; 32],
    secret_bindings: [u8; 32],
}

// One gateway-owned slot per authenticated approval. Never refill a slot.
struct Once(Mutex<Option<(Operation, u64)>>);

impl Once {
    // Any attempt burns this approval. A failure requires a fresh decision.
    fn consume(&self, actual: &Operation, now: u64, policy_allows: bool) -> bool {
        let Ok(mut slot) = self.0.lock() else {
            return false;
        };
        let Some((approved, expires)) = slot.take() else {
            return false;
        };
        policy_allows && now < expires && approved == *actual
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn write() -> Operation {
        Operation {
            user: 1,
            session: 2,
            activation: 3,
            server_revision: 4,
            tool: "issues.create",
            arguments: [5; 32],
            secret_bindings: [6; 32],
        }
    }
    fn approved() -> Once {
        Once(Mutex::new(Some((write(), 100))))
    }

    #[test]
    fn no_approval_no_call() {
        assert!(!Once(Mutex::new(None)).consume(&write(), 1, true));
    }

    #[test]
    fn each_field_is_binding() {
        for changed in [
            Operation { user: 0, ..write() },
            Operation {
                session: 0,
                ..write()
            },
            Operation {
                activation: 0,
                ..write()
            },
            Operation {
                server_revision: 0,
                ..write()
            },
            Operation {
                tool: "issues.close",
                ..write()
            },
            Operation {
                arguments: [0; 32],
                ..write()
            },
            Operation {
                secret_bindings: [0; 32],
                ..write()
            },
        ] {
            let grant = approved();
            assert!(!grant.consume(&changed, 10, true));
            assert!(!grant.consume(&write(), 10, true));
        }
    }

    #[test]
    fn policy_and_expiry_win() {
        assert!(!approved().consume(&write(), 100, true));
        assert!(!approved().consume(&write(), 1, false));
    }

    #[test]
    fn concurrent_attempts_pass_at_most_once() {
        let grant = approved();
        let sent = std::thread::scope(|s| {
            let jobs: Vec<_> = (0..8)
                .map(|_| s.spawn(|| grant.consume(&write(), 10, true)))
                .collect();
            jobs.into_iter()
                .map(|j| j.join().unwrap())
                .filter(|ok| *ok)
                .count()
        });
        assert_eq!(sent, 1);
        assert!(!grant.consume(&write(), 10, true));
    }
}
