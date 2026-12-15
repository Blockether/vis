//! Bound retained values by session count, encoded bytes and idle time.

use super::{BTreeMap, Duration, Instant, Value};

use vis_store::CONTEXT_CACHE_SESSIONS;
const TTL: Duration = Duration::from_secs(600);

struct ByteCount(usize);

impl std::io::Write for ByteCount {
    fn write(&mut self, buf: &[u8]) -> std::io::Result<usize> {
        self.0 = self.0.saturating_add(buf.len());
        Ok(buf.len())
    }

    fn flush(&mut self) -> std::io::Result<()> {
        Ok(())
    }
}

struct Entry<R, V> {
    revision: R,
    value: V,
    bytes: usize,
    touched: Instant,
    order: u64,
}

pub(in crate::store) struct Cache<R, V = Value> {
    entries: BTreeMap<String, Entry<R, V>>,
    oldest: BTreeMap<u64, String>,
    sequence: u64,
    bytes: usize,
    max_count: usize,
    max_bytes: usize,
    #[cfg(test)]
    pub(in crate::store) builds: usize,
    #[cfg(test)]
    pub(super) encodes: usize,
}

impl<R: Copy + Eq, V: Clone> Default for Cache<R, V> {
    fn default() -> Self {
        Self::new(CONTEXT_CACHE_SESSIONS, 4 * 1024 * 1024)
    }
}

impl<R: Copy + Eq, V: Clone> Cache<R, V> {
    fn new(max_count: usize, max_bytes: usize) -> Self {
        Self {
            entries: BTreeMap::new(),
            oldest: BTreeMap::new(),
            sequence: 0,
            bytes: 0,
            max_count,
            max_bytes,
            #[cfg(test)]
            builds: 0,
            #[cfg(test)]
            encodes: 0,
        }
    }

    fn renumber(&mut self) {
        self.sequence = 0;
        for sid in std::mem::take(&mut self.oldest).into_values() {
            if let Some(entry) = self.entries.get_mut(&sid) {
                self.sequence = self.sequence.saturating_add(1);
                entry.order = self.sequence;
                self.oldest.insert(entry.order, sid);
            }
        }
    }

    fn next_order(&mut self) -> u64 {
        if self.sequence == u64::MAX {
            self.renumber();
        }
        self.sequence = self.sequence.saturating_add(1);
        self.sequence
    }

    pub(super) fn contains(&self, sid: &str) -> bool {
        self.entries.contains_key(sid)
    }

    pub(in crate::store) fn remove(&mut self, sid: &str) {
        if let Some(entry) = self.entries.remove(sid) {
            self.oldest.remove(&entry.order);
            self.bytes = self.bytes.saturating_sub(entry.bytes);
        }
    }

    pub(in crate::store) fn expire(&mut self, now: Instant) {
        while let Some(oldest) = self.oldest.first_entry() {
            if self.entries.len() <= self.max_count
                && self.bytes <= self.max_bytes
                && let Some(entry) = self.entries.get(oldest.get())
                && now.duration_since(entry.touched) < TTL
            {
                break;
            }
            let sid = oldest.remove();
            if let Some(entry) = self.entries.remove(&sid) {
                self.bytes = self.bytes.saturating_sub(entry.bytes);
            }
        }
    }

    pub(in crate::store) fn get(&mut self, sid: &str, revision: R, now: Instant) -> Option<V> {
        self.touch(sid, revision, now).cloned()
    }

    pub(super) fn touch(&mut self, sid: &str, revision: R, now: Instant) -> Option<&V> {
        self.expire(now);
        if self.entries.get(sid)?.revision != revision {
            self.remove(sid);
            return None;
        }
        let order = self.next_order();
        let entry = self.entries.get_mut(sid)?;
        if let Some(key) = self.oldest.remove(&entry.order) {
            self.oldest.insert(order, key);
        }
        entry.order = order;
        entry.touched = now;
        Some(&entry.value)
    }

    /// The caller supplies the value size. Charge the session key here.
    pub(in crate::store) fn put_sized(
        &mut self,
        sid: &str,
        revision: R,
        value: V,
        bytes: usize,
        now: Instant,
    ) {
        self.remove(sid);
        let bytes = bytes.saturating_add(sid.len());
        if bytes > self.max_bytes {
            return;
        }
        let order = self.next_order();
        self.bytes = self.bytes.saturating_add(bytes);
        self.oldest.insert(order, sid.into());
        self.entries.insert(
            sid.into(),
            Entry {
                revision,
                value,
                bytes,
                touched: now,
                order,
            },
        );
        self.expire(now);
    }
}

impl<R: Copy + Eq> Cache<R> {
    pub(super) fn put(&mut self, sid: &str, revision: R, value: Value, now: Instant) {
        if self.touch(sid, revision, now) != Some(&value) {
            self.replace(sid, revision, value, now);
        }
    }

    pub(super) fn replace(&mut self, sid: &str, revision: R, value: Value, now: Instant) {
        #[cfg(test)]
        {
            self.encodes += 1;
        }
        let mut size = ByteCount(0);
        if serde_json::to_writer(&mut size, &value).is_err() {
            self.remove(sid);
            return;
        }
        self.put_sized(sid, revision, value, size.0, now);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn fold_hits_require_both_revision_and_event_id() {
        let mut cache = Cache::<(u64, u64), vis_engine::fold::FoldSnapshot>::new(2, 8);
        let now = Instant::now();
        for changed in [(0, 8), (1, 7)] {
            cache.put_sized("a", (0, 7), Default::default(), 7, now);
            assert!(cache.get("a", (0, 7), now).is_some());
            assert!(cache.get("a", changed, now).is_none());
            assert_eq!(cache.bytes, 0);
        }
    }

    #[test]
    fn sized_entries_share_lru_idle_and_byte_limits() {
        let mut cache = Cache::new(2, 6);
        let now = Instant::now();
        cache.put_sized("a", (), 1, 2, now);
        cache.put_sized("b", (), 2, 2, now);
        assert_eq!(cache.get("a", (), now), Some(1));
        cache.put_sized("c", (), 3, 2, now);
        assert!(!cache.contains("b"));
        cache.put_sized("a", (), 4, usize::MAX, now);
        assert!(!cache.contains("a"));
        assert_eq!(cache.bytes, 3);
        cache.expire(now + TTL);
        assert_eq!(cache.bytes, 0);
    }

    #[test]
    fn only_warm_unchanged_samples_skip_encoding() {
        let mut cache = Cache::new(2, 8);
        let now = Instant::now();
        cache.put("a", 1, json!(true), now);
        cache.put("a", 1, json!(true), now + TTL / 2);
        assert_eq!(cache.encodes, 1);
        assert_eq!(cache.get("a", 1, now + TTL), Some(json!(true)));
        cache.put("a", 1, json!(false), now + TTL);
        assert_eq!(cache.encodes, 2);
        cache.put("a", 1, json!(false), now + TTL * 2);
        assert_eq!(cache.encodes, 3);
        cache.put("a", 1, json!("too big"), now + TTL * 2);
        assert_eq!(cache.encodes, 4);
        assert!(!cache.contains("a"));
    }

    #[test]
    fn sequence_overflow_preserves_read_order_and_eviction_bytes() {
        let mut cache = Cache::new(2, 1024);
        let now = Instant::now();
        cache.put("a", (), json!({}), now);
        cache.put("b", (), json!(false), now);
        cache.sequence = u64::MAX;
        assert!(cache.get("a", (), now).is_some());
        cache.put("c", (), json!(0), now);
        assert!(!cache.entries.contains_key("b"));
        assert_eq!(cache.bytes, 5);
        cache.expire(now + TTL);
        assert_eq!(cache.bytes, 0);
    }

    #[test]
    fn byte_limit_counts_escaped_json_and_utf8_session_ids() {
        let mut cache = Cache::new(2, 6);
        let now = Instant::now();
        cache.put("é", (), json!("\n"), now);
        assert_eq!(cache.bytes, 6);
        cache.put("é", (), json!("\nx"), now);
        assert_eq!(cache.bytes, 0);
        assert!(cache.entries.is_empty());
    }

    #[test]
    fn idle_expiry_and_lru_use_last_read_even_when_times_tie() {
        let mut cache = Cache::new(2, 1024);
        let now = Instant::now();
        for id in ["a", "b"] {
            cache.put(id, (), json!({}), now);
        }
        assert!(cache.get("a", (), now).is_some());
        cache.put("c", (), json!({}), now);
        assert!(cache.get("b", (), now).is_none());
        assert!(cache.get("a", (), now + TTL / 2).is_some());
        cache.expire(now + TTL);
        assert_eq!(cache.entries.len(), 1);
        assert!(cache.get("a", (), now + TTL * 2).is_none());
        assert_eq!(cache.bytes, 0);
    }

    #[test]
    fn bytes_replacement_and_revision_are_independent_limits() {
        let mut cache = Cache::new(10, 7);
        let now = Instant::now();
        cache.put("a", (0, 0), json!({}), now);
        cache.put("b", (0, 0), json!({}), now);
        cache.put("b", (0, 0), json!("xy"), now);
        assert!(cache.get("a", (0, 0), now).is_none());
        assert_eq!(cache.bytes, 5);
        assert!(cache.get("b", (0, 1), now).is_none());
        cache.put("b", (1, 1), json!({}), now);
        assert!(cache.get("b", (2, 1), now).is_none());
        cache.put("b", (2, 1), json!({}), now);
        cache.put("b", (2, 1), json!("too big"), now);
        assert!(cache.entries.is_empty());
        assert_eq!(cache.bytes, 0);
    }
}
