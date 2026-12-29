//! Pictures ready to send. A request can hold many of them and each step sends them all, so
//! each one is read, scaled and encoded once, not at each step.
use super::*;
use vis_codec::lock::Lock;

/// Room for the pictures of a few busy sessions.
const CAPACITY: usize = 64 * 1024 * 1024;
/// A large picture takes one core for about 0.2 seconds.
const THREADS: usize = 4;

pub(super) struct Picture {
    pub url: std::sync::Arc<str>,
    /// The bytes before scaling.
    pub size: usize,
    pub scaling: Option<String>,
}

/// A picture, or why the model cannot get it.
pub(super) type Ready = Result<std::sync::Arc<Picture>, &'static str>;

/// A stored picture that is not ready yet.
pub(super) struct Raw {
    id: String,
    media_type: String,
    bytes: Vec<u8>,
}

impl Raw {
    fn prepare(&self) -> Ready {
        let Self {
            media_type, bytes, ..
        } = self;
        if vis_tools::native::file_image(bytes) != Some(media_type.as_str()) {
            return Err("invalid image bytes");
        }
        let scaled = crate::image_fit::fit(bytes).map_err(|()| "image too large to scale")?;
        let (sent, media_type) = scaled
            .as_ref()
            .map_or((bytes, media_type.as_str()), |s| (&s.bytes, s.media_type));
        let data = vis_contract::base64::base64_encode(sent);
        Ok(std::sync::Arc::new(Picture {
            url: format!("data:{media_type};base64,{data}").into(),
            size: bytes.len(),
            scaling: scaled.as_ref().map(crate::image_fit::Scaled::note),
        }))
    }
}

struct Entry {
    used_at: u64,
    ready: Ready,
}

impl Entry {
    fn weight(&self) -> usize {
        self.ready.as_ref().map_or(0, |picture| picture.url.len())
    }
}

#[derive(Default)]
struct Kept {
    entries: BTreeMap<String, Entry>,
    bytes: usize,
    clock: u64,
}

/// The bytes of an attachment never change, so its id names the picture.
#[derive(Clone, Default)]
pub(super) struct Pictures(std::sync::Arc<Lock<Kept>>);

impl Pictures {
    fn get(&self, id: &str) -> Option<Ready> {
        let mut kept = self.0.lock();
        kept.clock = kept.clock.saturating_add(1);
        let now = kept.clock;
        let entry = kept.entries.get_mut(id)?;
        entry.used_at = now;
        Some(entry.ready.clone())
    }

    fn prepare(&self, raw: &Raw) -> Ready {
        let ready = raw.prepare();
        let mut kept = self.0.lock();
        kept.clock = kept.clock.saturating_add(1);
        let entry = Entry {
            used_at: kept.clock,
            ready: ready.clone(),
        };
        kept.bytes = kept.bytes.saturating_add(entry.weight());
        if let Some(old) = kept.entries.insert(raw.id.clone(), entry) {
            kept.bytes = kept.bytes.saturating_sub(old.weight());
        }
        while kept.bytes > CAPACITY {
            let oldest = kept.entries.iter().min_by_key(|(_, entry)| entry.used_at);
            let Some(id) = oldest.map(|(id, _)| id.clone()) else {
                break;
            };
            if let Some(old) = kept.entries.remove(&id) {
                kept.bytes = kept.bytes.saturating_sub(old.weight());
            }
        }
        ready
    }

    pub(super) fn prepare_all(&self, raw: Vec<Raw>) {
        let threads = raw.len().min(THREADS);
        let queue = Lock::new(raw);
        thread::scope(|scope| {
            for _ in 0..threads {
                scope.spawn(|| self.prepare_queued(&queue));
            }
        });
    }

    fn prepare_queued(&self, queue: &Lock<Vec<Raw>>) {
        loop {
            // The guard ends here, so the other threads take their pictures meanwhile.
            let next = queue.lock().pop();
            let Some(raw) = next else { return };
            drop(self.prepare(&raw));
        }
    }
}

/// Reads the pictures of one request.
pub(super) struct Loader<'a> {
    pub db: &'a dyn db::Store,
    pub pictures: &'a Pictures,
    /// Take the pictures that are not ready here, and do not prepare them.
    pub missing: Option<Lock<Vec<Raw>>>,
}

impl Loader<'_> {
    /// `None`: the store has no bytes.
    pub(super) fn load(&self, info: &db::AttachmentInfo) -> db::Result<Option<Ready>> {
        if let Some(ready) = self.pictures.get(&info.id) {
            return Ok(Some(ready));
        }
        let Some(bytes) = self.db.attachment_bytes(&info.id)? else {
            return Ok(None);
        };
        let raw = Raw {
            id: info.id.clone(),
            media_type: info.media_type.clone(),
            bytes,
        };
        let Some(missing) = &self.missing else {
            return Ok(Some(self.pictures.prepare(&raw)));
        };
        missing.lock().push(raw);
        Ok(Some(Err("not ready")))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn raw(id: &str, bytes: Vec<u8>) -> Raw {
        Raw {
            id: id.into(),
            media_type: "image/png".into(),
            bytes,
        }
    }

    #[test]
    fn a_picture_is_prepared_once_for_all_steps() {
        let pictures = Pictures::default();
        let large = crate::image_fit::tests::png(20, 4000);
        pictures.prepare_all(vec![raw("large", large), raw("bad", vec![1, 2, 3])]);
        let first = pictures.get("large").unwrap().ok().unwrap();
        assert!(first.scaling.as_ref().unwrap().contains("20x4000"));
        let second = pictures.get("large").unwrap().ok().unwrap();
        assert!(std::sync::Arc::ptr_eq(&first, &second));
        assert_eq!(
            pictures.get("bad").unwrap().err(),
            Some("invalid image bytes")
        );
        assert!(pictures.get("other").is_none());
    }

    #[test]
    fn the_picture_that_nobody_used_leaves_first() {
        let pictures = Pictures::default();
        let small = crate::image_fit::tests::png(4, 4);
        for id in ["a", "b", "c"] {
            assert!(pictures.prepare(&raw(id, small.clone())).is_ok());
        }
        assert!(pictures.get("a").is_some());
        // The next one goes over the capacity.
        pictures.0.lock().bytes = CAPACITY;
        assert!(pictures.prepare(&raw("d", small)).is_ok());
        assert!(pictures.get("b").is_none());
        for id in ["a", "c", "d"] {
            assert!(pictures.get(id).is_some(), "{id}");
        }
    }
}
