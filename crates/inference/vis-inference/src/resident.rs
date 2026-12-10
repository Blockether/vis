//! Keep loaded speech models between requests.
//!
//! A model load costs much more than one short request (0.7 s for Parakeet v3).
//! Each key keeps one loaded model. Requests for the same key take turns on it.
//! `sweep` drops a model that no request used for the idle time. Under memory
//! pressure it also drops each model that no request used for `PRESSURE_GRACE`.

use std::{
    sync::{Arc, Mutex},
    time::{Duration, Instant},
};

/// Under memory pressure, keep a model that a request used this recently:
/// the next request of a session would load it again.
const PRESSURE_GRACE: Duration = Duration::from_secs(60);

/// The limits from the voice settings.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct Limits {
    /// Unload a model after this idle time. `None` keeps it.
    pub idle: Option<Duration>,
    /// Unload the least recently used models above this many bytes. `None` has no limit.
    pub memory: Option<u64>,
}

impl Default for Limits {
    fn default() -> Self {
        Self {
            idle: Some(Duration::from_secs(3600)),
            memory: Some(4 << 30),
        }
    }
}

impl Limits {
    /// Read the `speech_model_idle_unload` and `speech_model_memory` choices.
    pub fn from_settings(idle: Option<&str>, memory: Option<&str>) -> Self {
        let default = Self::default();
        let idle = match idle {
            Some("1 minute") => Some(Duration::from_secs(60)),
            Some("5 minutes") => Some(Duration::from_secs(300)),
            Some("15 minutes") => Some(Duration::from_secs(900)),
            Some("1 hour") => Some(Duration::from_secs(3600)),
            Some("never") => None,
            _ => default.idle,
        };
        let memory = match memory {
            Some("no limit") => None,
            Some(text) => text
                .strip_suffix(" GB")
                .and_then(|gb| gb.parse::<u64>().ok())
                .map(|gb| gb << 30)
                .or(default.memory),
            None => default.memory,
        };
        Self { idle, memory }
    }
}

#[derive(Debug)]
struct Slot<T> {
    key: String,
    model: Arc<Mutex<T>>,
    bytes: u64,
    used: Instant,
}

#[derive(Debug)]
pub(crate) struct Resident<T> {
    slots: Mutex<Vec<Slot<T>>>,
}

impl<T> Default for Resident<T> {
    fn default() -> Self {
        Self {
            slots: Mutex::default(),
        }
    }
}

impl<T> Resident<T> {
    /// Run `work` on the model for `key`. Load it first if it is not loaded.
    /// `load` gives the model and its size in bytes.
    pub(crate) fn with<R>(
        &self,
        key: &str,
        limits: Limits,
        load: impl FnOnce() -> Result<(T, u64), String>,
        work: impl FnOnce(&mut T) -> Result<R, String>,
    ) -> Result<R, String> {
        let model = {
            let mut slots = self.slots.lock().map_err(|_| "The speech worker failed")?;
            let now = Instant::now();
            if let Some(slot) = slots.iter_mut().find(|slot| slot.key == key) {
                slot.used = now;
                Arc::clone(&slot.model)
            } else {
                // Load under the lock, so that two requests do not load one model twice.
                let (model, bytes) = load()?;
                insert(&mut slots, key, model, bytes, limits)
            }
        };
        let mut model = model.lock().map_err(|_| "The speech worker failed")?;
        work(&mut model)
    }

    /// True if the model for `key` is loaded.
    pub(crate) fn loaded(&self, key: &str) -> bool {
        self.slots
            .lock()
            .is_ok_and(|slots| slots.iter().any(|slot| slot.key == key))
    }

    /// Drop each model that is not in use and that is idle for the limit.
    /// Under memory pressure, also drop each model idle for `PRESSURE_GRACE`.
    pub(crate) fn sweep(&self, now: Instant, limits: Limits, pressure: bool) {
        if let Ok(mut slots) = self.slots.lock() {
            slots.retain(|slot| {
                let idle = now.saturating_duration_since(slot.used);
                let pressed = pressure && idle >= PRESSURE_GRACE;
                in_use(slot) || !pressed && limits.idle.is_none_or(|limit| idle < limit)
            });
        }
    }

    /// The loaded keys and their total size.
    pub(crate) fn report(&self) -> (Vec<String>, u64) {
        self.slots.lock().map_or((Vec::new(), 0), |slots| {
            (
                slots.iter().map(|slot| slot.key.clone()).collect(),
                slots.iter().map(|slot| slot.bytes).sum(),
            )
        })
    }
}

fn insert<T>(
    slots: &mut Vec<Slot<T>>,
    key: &str,
    model: T,
    bytes: u64,
    limits: Limits,
) -> Arc<Mutex<T>> {
    let model = Arc::new(Mutex::new(model));
    slots.push(Slot {
        key: key.to_owned(),
        model: Arc::clone(&model),
        bytes,
        used: Instant::now(),
    });
    if let Some(limit) = limits.memory {
        evict_over(slots, limit);
    }
    model
}

fn in_use<T>(slot: &Slot<T>) -> bool {
    Arc::strong_count(&slot.model) > 1
}

/// Drop the least recently used models that are not in use until the total
/// is in the limit. The newest model stays, also when it alone is larger.
fn evict_over<T>(slots: &mut Vec<Slot<T>>, limit: u64) {
    loop {
        let total: u64 = slots.iter().map(|slot| slot.bytes).sum();
        let newest = slots.iter().map(|slot| slot.used).max();
        let oldest = slots
            .iter()
            .enumerate()
            .filter(|(_, slot)| !in_use(slot) && Some(slot.used) != newest)
            .min_by_key(|(_, slot)| slot.used)
            .map(|(index, _)| index);
        match oldest {
            Some(index) if total > limit => {
                slots.remove(index);
            }
            _ => return,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::atomic::{AtomicUsize, Ordering};

    const HOUR: Limits = Limits {
        idle: Some(Duration::from_secs(3600)),
        memory: None,
    };

    fn count(resident: &Resident<u64>, key: &str, loads: &AtomicUsize) -> u64 {
        resident
            .with(
                key,
                HOUR,
                || {
                    loads.fetch_add(1, Ordering::SeqCst);
                    Ok((0, 1))
                },
                |uses| {
                    *uses += 1;
                    Ok(*uses)
                },
            )
            .unwrap()
    }

    #[test]
    fn a_second_request_in_the_idle_window_does_not_load_again() {
        let resident = Resident::default();
        let loads = AtomicUsize::new(0);
        assert_eq!(count(&resident, "asr", &loads), 1);
        resident.sweep(Instant::now() + Duration::from_secs(3599), HOUR, false);
        assert_eq!(count(&resident, "asr", &loads), 2);
        assert_eq!(loads.load(Ordering::SeqCst), 1);
    }

    #[test]
    fn unloads_an_idle_model_but_not_one_in_use() {
        let resident = Resident::default();
        let loads = AtomicUsize::new(0);
        count(&resident, "tts", &loads);
        let later = Instant::now() + Duration::from_secs(7200);
        resident
            .with(
                "asr",
                HOUR,
                || Ok((0, 1)),
                |_| {
                    // A sweep during the request keeps the model of the request.
                    resident.sweep(later, HOUR, true);
                    Ok(())
                },
            )
            .unwrap();
        assert_eq!(resident.report().0, ["asr"]);
        resident.sweep(Instant::now(), HOUR, false);
        assert_eq!(resident.report().0, ["asr"], "a recent model stays");
        resident.sweep(later, HOUR, false);
        assert!(resident.report().0.is_empty());
        count(&resident, "asr", &loads);
        assert_eq!(
            loads.load(Ordering::SeqCst),
            2,
            "the next request loads again"
        );
    }

    #[test]
    fn never_keeps_an_idle_model_and_pressure_unloads_it() {
        let resident = Resident::default();
        let loads = AtomicUsize::new(0);
        count(&resident, "asr", &loads);
        let never = Limits {
            idle: None,
            memory: None,
        };
        let far = Instant::now() + Duration::from_secs(86_400 * 30);
        resident.sweep(far, never, false);
        assert_eq!(resident.report().0, ["asr"]);
        resident.sweep(Instant::now() + PRESSURE_GRACE, never, true);
        assert!(
            resident.report().0.is_empty(),
            "memory pressure unloads a model idle for the grace"
        );
    }

    #[test]
    fn pressure_keeps_a_model_that_a_request_just_used() {
        let resident = Resident::default();
        let loads = AtomicUsize::new(0);
        count(&resident, "asr", &loads);
        resident.sweep(Instant::now() + Duration::from_secs(5), HOUR, true);
        count(&resident, "asr", &loads);
        assert_eq!(
            loads.load(Ordering::SeqCst),
            1,
            "back-to-back requests under pressure load once"
        );
    }

    #[test]
    fn the_memory_limit_unloads_the_least_recently_used_model() {
        let resident: Resident<()> = Resident::default();
        let limits = Limits {
            idle: None,
            memory: Some(3),
        };
        for key in ["a", "b", "c"] {
            resident
                .with(key, limits, || Ok(((), 2)), |()| Ok(()))
                .unwrap();
            std::thread::sleep(Duration::from_millis(2));
        }
        assert_eq!(resident.report(), (vec!["c".to_owned()], 2));
    }

    #[test]
    fn concurrent_requests_share_one_load_and_take_turns() {
        let resident = Arc::new(Resident::default());
        let loads = Arc::new(AtomicUsize::new(0));
        let threads: Vec<_> = (0..8)
            .map(|_| {
                let (resident, loads) = (Arc::clone(&resident), Arc::clone(&loads));
                std::thread::spawn(move || {
                    for _ in 0..50 {
                        resident
                            .with(
                                "asr",
                                HOUR,
                                || {
                                    loads.fetch_add(1, Ordering::SeqCst);
                                    std::thread::sleep(Duration::from_millis(5));
                                    Ok((0_u64, 1))
                                },
                                |count| {
                                    *count += 1;
                                    Ok(())
                                },
                            )
                            .unwrap();
                    }
                })
            })
            .collect();
        for thread in threads {
            thread.join().unwrap();
        }
        assert_eq!(loads.load(Ordering::SeqCst), 1);
        let total = resident
            .with("asr", HOUR, || Ok((0, 1)), |count| Ok(*count))
            .unwrap();
        assert_eq!(total, 400);
    }

    #[test]
    fn a_failed_load_keeps_no_slot() {
        let resident: Resident<()> = Resident::default();
        let error = resident
            .with("asr", HOUR, || Err("missing".into()), |()| Ok(()))
            .unwrap_err();
        assert_eq!(error, "missing");
        assert!(resident.report().0.is_empty());
    }

    #[test]
    fn reads_the_setting_choices() {
        let limits = Limits::from_settings(Some("never"), Some("2 GB"));
        assert_eq!(limits.idle, None);
        assert_eq!(limits.memory, Some(2 << 30));
        assert_eq!(Limits::from_settings(None, Some("no limit")).memory, None);
        assert_eq!(Limits::from_settings(None, None), Limits::default());
        assert_eq!(
            Limits::default().idle,
            Some(Duration::from_secs(3600)),
            "the default keeps a model for one hour"
        );
    }
}
