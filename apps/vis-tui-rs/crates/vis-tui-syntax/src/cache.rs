//! A small access-order cache for render results.

use std::collections::HashMap;
use std::hash::Hash;

struct Entry<K, V> {
    key: K,
    value: V,
    older: Option<usize>,
    newer: Option<usize>,
}

/// A bounded least recently used cache. Use a mutex to share a cache between
/// threads, or hold the lock over a read and a write as one operation.
pub struct BoundedCache<K, V> {
    capacity: usize,
    by_key: HashMap<K, usize>,
    entries: Vec<Entry<K, V>>,
    oldest: Option<usize>,
    newest: Option<usize>,
}

impl<K: Clone + Eq + Hash, V> BoundedCache<K, V> {
    /// A zero capacity is invalid.
    pub fn new(capacity: usize) -> Self {
        assert!(capacity > 0, "capacity must be positive");
        Self {
            capacity,
            by_key: HashMap::new(),
            entries: Vec::new(),
            oldest: None,
            newest: None,
        }
    }

    pub fn get(&mut self, key: &K) -> Option<&V> {
        let i = *self.by_key.get(key)?;
        self.touch(i);
        Some(&self.entries[i].value)
    }

    pub fn put(&mut self, key: K, value: V) -> &V {
        if let Some(&i) = self.by_key.get(&key) {
            self.entries[i].value = value;
            self.touch(i);
            return &self.entries[i].value;
        }
        let entry = Entry {
            key: key.clone(),
            value,
            older: None,
            newer: None,
        };
        let i = if self.len() == self.capacity {
            let i = self.oldest.expect("full cache");
            self.detach(i);
            self.by_key.remove(&self.entries[i].key);
            self.entries[i] = entry;
            i
        } else {
            let i = self.entries.len();
            self.entries.push(entry);
            i
        };
        self.by_key.insert(key, i);
        self.attach(i);
        &self.entries[i].value
    }

    pub fn len(&self) -> usize {
        self.entries.len()
    }

    pub fn is_empty(&self) -> bool {
        self.entries.is_empty()
    }

    pub fn clear(&mut self) {
        self.entries.clear();
        self.by_key.clear();
        self.oldest = None;
        self.newest = None;
    }

    fn touch(&mut self, i: usize) {
        if self.newest != Some(i) {
            self.detach(i);
            self.attach(i);
        }
    }

    fn detach(&mut self, i: usize) {
        let (older, newer) = (self.entries[i].older, self.entries[i].newer);
        if let Some(older) = older {
            self.entries[older].newer = newer
        } else {
            self.oldest = newer
        }
        if let Some(newer) = newer {
            self.entries[newer].older = older
        } else {
            self.newest = older
        }
    }

    fn attach(&mut self, i: usize) {
        self.entries[i].older = self.newest;
        self.entries[i].newer = None;
        if let Some(newest) = self.newest {
            self.entries[newest].newer = Some(i)
        } else {
            self.oldest = Some(i)
        }
        self.newest = Some(i);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn reads_and_updates_set_eviction_order() {
        let mut cache = BoundedCache::new(2);
        assert_eq!(cache.put(1, "a"), &"a");
        cache.put(2, "b");
        assert_eq!(cache.get(&1), Some(&"a"));
        cache.put(3, "c");
        assert_eq!(cache.get(&2), None);
        assert_eq!(cache.len(), 2);
        assert_eq!(cache.put(1, "d"), &"d");
        cache.put(4, "e");
        assert_eq!(cache.get(&3), None);
        assert_eq!(cache.get(&1), Some(&"d"));
        cache.clear();
        assert!(cache.is_empty());
        assert_eq!(cache.get(&1), None);
        assert_eq!(cache.put(1, "f"), &"f");
    }

    #[test]
    fn a_single_slot_can_be_replaced() {
        let mut cache = BoundedCache::new(1);
        cache.put(1, 'a');
        cache.put(2, 'b');
        assert_eq!(cache.get(&1), None);
        assert_eq!(cache.get(&2), Some(&'b'));
    }
}
