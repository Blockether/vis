//! Decide if a request fits before it goes to the model.

use core::future::Future;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct InputCount {
    pub tokens: u64,
    pub exact: bool,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct ContextOverflow {
    pub input: InputCount,
    pub limit: u64,
}

impl ContextOverflow {
    pub fn excess(self) -> u64 {
        self.input.tokens.saturating_sub(self.limit)
    }
}

/// Refine at or above 85% of the input limit. Prefer the exact count, then the
/// tokenizer estimate, then the byte estimate. Futures keep both counters lazy.
pub async fn check(
    estimate: u64,
    limit: u64,
    exact: Option<impl Future<Output = Option<u64>>>,
    local: impl Future<Output = Option<u64>>,
) -> Result<InputCount, ContextOverflow> {
    let input = if u128::from(estimate) * 100 >= u128::from(limit.max(1)) * 85 {
        let refined = match exact {
            Some(count) => count.await,
            None => None,
        };
        match refined {
            Some(tokens) => InputCount {
                tokens,
                exact: true,
            },
            None => InputCount {
                tokens: local.await.unwrap_or(estimate),
                exact: false,
            },
        }
    } else {
        InputCount {
            tokens: estimate,
            exact: false,
        }
    };
    if input.tokens > limit {
        Err(ContextOverflow { input, limit })
    } else {
        Ok(input)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use core::{
        future::ready,
        pin::pin,
        task::{Context, Poll, Waker},
    };

    fn complete<F: Future>(work: F) -> F::Output {
        match pin!(work).poll(&mut Context::from_waker(Waker::noop())) {
            Poll::Ready(value) => value,
            Poll::Pending => panic!("expected a result"),
        }
    }

    #[test]
    fn small_request_does_not_poll_counter() {
        assert_eq!(
            complete(check(
                84,
                100,
                Some(async { panic!("exact counter polled") }),
                async { panic!("local counter polled") }
            )),
            Ok(InputCount {
                tokens: 84,
                exact: false
            })
        );
    }

    #[test]
    fn exact_count_can_change_the_verdict_in_both_directions() {
        assert_eq!(
            complete(check(110, 100, Some(ready(Some(100))), async {
                panic!("local counter polled")
            })),
            Ok(InputCount {
                tokens: 100,
                exact: true
            })
        );
        let error = complete(check(85, 100, Some(ready(Some(101))), ready(None))).unwrap_err();
        assert_eq!(
            error.input,
            InputCount {
                tokens: 101,
                exact: true
            }
        );
        assert_eq!(error.limit, 100);
        assert_eq!(error.excess(), 1);
    }

    #[test]
    fn local_count_refines_when_exact_is_absent_or_fails() {
        for exact in [None, Some(ready(None))] {
            assert_eq!(
                complete(check(130, 100, exact, ready(Some(96)))),
                Ok(InputCount {
                    tokens: 96,
                    exact: false
                })
            );
        }
    }

    #[test]
    fn unavailable_or_failed_count_keeps_the_estimate() {
        for count in [None, Some(ready(None))] {
            let error = complete(check(130, 100, count, ready(None))).unwrap_err();
            assert_eq!(
                error.input,
                InputCount {
                    tokens: 130,
                    exact: false
                }
            );
            assert_eq!(error.excess(), 30);
        }
    }
}
