//! Keep opaque, sealed revisions for the last eight transcript turns.

use super::{Temp, has_unimported_state, reject_unimported_state, sealed, target, temp};
#[cfg(windows)]
use crate::compat::{
    fs::{DirBuilderExt, OpenOptionsExt},
    libc,
};
use serde_json::Value;
#[cfg(unix)]
use std::os::unix::fs::{DirBuilderExt, OpenOptionsExt};
use std::{
    collections::{BTreeMap, BTreeSet},
    fs::{self, OpenOptions},
    io::{self, BufReader, Read, Seek, Write},
    path::{Path, PathBuf},
};
use vis_codec::id::is_uuid;
use vis_guest::runtime::FRAME_BYTES;

const KEEP_TURNS: usize = 8;
const CATALOG_BYTES: u64 = 4 * 1024 * 1024;
const PRUNE_BATCH: usize = 64;
const UUID_BYTES: usize = 36;

// Keep the catalog bounded. Only the catalog decides how much of the prune
// log is committed. A failed publication can leave bytes after that point.
enum Pruned {
    Journal {
        count: u64,
        pending: BTreeSet<String>,
    },
    Inline(BTreeSet<String>),
}

impl Default for Pruned {
    fn default() -> Self {
        Self::Inline(BTreeSet::new())
    }
}

impl Pruned {
    fn decode(value: Value) -> Result<Self, serde_json::Error> {
        if value.get(0).is_some_and(Value::is_number) {
            let (count, pending) = serde_json::from_value(value)?;
            Ok(Self::Journal { count, pending })
        } else {
            serde_json::from_value(value).map(Self::Inline)
        }
    }

    fn count(&self) -> u64 {
        match self {
            Self::Inline(_) => 0,
            Self::Journal { count, .. } => *count,
        }
    }

    fn pending_mut(&mut self) -> &mut BTreeSet<String> {
        match self {
            Self::Inline(ids) | Self::Journal { pending: ids, .. } => ids,
        }
    }

    fn pending(&self) -> &BTreeSet<String> {
        match self {
            Self::Inline(ids) | Self::Journal { pending: ids, .. } => ids,
        }
    }

    fn is_empty(&self) -> bool {
        self.count() == 0 && self.pending().is_empty()
    }

    fn offset(&self) -> io::Result<u64> {
        self.count()
            .checked_mul(u64::try_from(UUID_BYTES).unwrap_or(u64::MAX))
            .ok_or_else(|| io::Error::other("Invalid checkpoint prune log length."))
    }

    fn flush(&mut self, dir: &Path) -> io::Result<()> {
        if self.pending().len() < PRUNE_BATCH {
            return Ok(());
        }
        let offset = self.offset()?;
        let count = u64::try_from(self.pending().len())
            .ok()
            .and_then(|pending| self.count().checked_add(pending))
            .ok_or_else(|| io::Error::other("Invalid checkpoint prune log length."))?;
        let mut file = OpenOptions::new()
            .create(offset == 0)
            .write(true)
            .custom_flags(libc::O_NOFOLLOW | libc::O_NONBLOCK)
            .mode(0o600)
            .open(dir.join("pruned"))?;
        let info = file.metadata()?;
        if !info.is_file() || info.len() < offset {
            return Err(io::Error::other("Invalid checkpoint prune log."));
        }
        let bytes: Vec<_> = self.pending().iter().flat_map(|id| id.bytes()).collect();
        file.seek(io::SeekFrom::Start(offset))?;
        file.write_all(&bytes)?;
        file.sync_all()?;
        *self = Self::Journal {
            count,
            pending: BTreeSet::new(),
        };
        Ok(())
    }

    fn contains_any(&self, dir: &Path, turns: &[(String, String)]) -> io::Result<bool> {
        if turns.iter().any(|(turn, _)| self.pending().contains(turn)) {
            return Ok(true);
        }
        if turns.is_empty() || self.count() == 0 {
            return Ok(false);
        }
        let turns: BTreeSet<_> = turns.iter().map(|(turn, _)| turn.as_bytes()).collect();
        let file = OpenOptions::new()
            .read(true)
            .custom_flags(libc::O_NOFOLLOW | libc::O_NONBLOCK)
            .open(dir.join("pruned"))?;
        let info = file.metadata()?;
        let offset = self.offset()?;
        if !info.is_file() || info.len() < offset {
            return Err(io::Error::other("Invalid checkpoint prune log."));
        }
        let mut id = [0; UUID_BYTES];
        let mut reader = BufReader::new(file);
        for _ in 0..self.count() {
            reader.read_exact(&mut id)?;
            if !std::str::from_utf8(&id).is_ok_and(is_uuid) {
                return Err(io::Error::other("Invalid checkpoint prune log."));
            }
            if turns.contains(id.as_slice()) {
                return Ok(true);
            }
        }
        Ok(false)
    }
}

#[derive(Default)]
struct Catalog {
    live: Option<String>,
    turns: BTreeMap<String, String>,
    pruned: Pruned,
    unknown_prefix: bool,
}

fn missing(error: &io::Error) -> bool {
    error.kind() == io::ErrorKind::NotFound
}

fn directory(path: &Path) -> io::Result<bool> {
    match fs::symlink_metadata(path) {
        Ok(info) if info.is_dir() => Ok(true),
        Err(error) if missing(&error) => Ok(false),
        Err(error) => Err(error),
        _ => Err(io::Error::other(
            "Use a regular checkpoint history directory.",
        )),
    }
}

impl Catalog {
    fn revisions(&self) -> impl Iterator<Item = &String> {
        self.live.iter().chain(self.turns.values())
    }

    fn read(path: &Path) -> io::Result<Option<Self>> {
        if !directory(path)? {
            return Ok(None);
        }
        let file = match OpenOptions::new()
            .read(true)
            .custom_flags(libc::O_NOFOLLOW | libc::O_NONBLOCK)
            .open(path.join("catalog.json"))
        {
            Ok(file) => file,
            Err(error) if missing(&error) => return Ok(None),
            Err(error) => return Err(error),
        };
        let info = file.metadata()?;
        if !info.is_file() || info.len() > CATALOG_BYTES {
            return Err(io::Error::other("Invalid checkpoint catalog."));
        }
        let mut bytes = Vec::with_capacity(usize::try_from(info.len()).unwrap_or_default());
        file.take(CATALOG_BYTES + 1).read_to_end(&mut bytes)?;
        if u64::try_from(bytes.len()).unwrap_or(u64::MAX) > CATALOG_BYTES {
            return Err(io::Error::other("Invalid checkpoint catalog."));
        }
        let (live, turns, pruned, unknown_prefix) = serde_json::from_slice(&bytes)?;
        let catalog = Self {
            live,
            turns,
            pruned: Pruned::decode(pruned)?,
            unknown_prefix,
        };
        if catalog.turns.len() > KEEP_TURNS
            || !catalog.revisions().all(|id| is_uuid(id))
            || !catalog
                .turns
                .keys()
                .chain(catalog.pruned.pending())
                .all(|id| is_uuid(id))
        {
            return Err(io::Error::other("Invalid checkpoint catalog references."));
        }
        Ok(Some(catalog))
    }

    fn write(&self, path: &Path) -> io::Result<()> {
        let target = path.join("catalog.json");
        let data = match &self.pruned {
            Pruned::Inline(pruned) => {
                serde_json::to_vec(&(&self.live, &self.turns, pruned, self.unknown_prefix))
            }
            Pruned::Journal { count, pending } => serde_json::to_vec(&(
                &self.live,
                &self.turns,
                (count, pending),
                self.unknown_prefix,
            )),
        }?;
        if u64::try_from(data.len()).unwrap_or(u64::MAX) > CATALOG_BYTES {
            return Err(io::Error::other(
                "The checkpoint catalog exceeds its limit.",
            ));
        }
        let (stage, mut file) = temp(&target)?;
        file.write_all(&data)?;
        super::flush(&file)?;
        drop(file);
        fs::rename(&stage.0, target)
    }

    fn collect(&self, dir: &Path) {
        if let Ok(files) = fs::read_dir(dir) {
            for file in files.flatten() {
                if let Some(id) = file.file_name().to_str()
                    && is_uuid(id)
                    && !self.revisions().any(|keep| keep == id)
                {
                    let _ = fs::remove_file(file.path());
                }
            }
        }
    }
}

pub(super) fn publish(
    target: &Path,
    old_store: &Path,
    stage: Temp,
    turn: Option<String>,
    recent: &[String],
) -> io::Result<()> {
    let dir = target.with_extension("history");
    if !directory(&dir)? {
        fs::DirBuilder::new().mode(0o700).create(&dir)?;
    }
    let mut catalog = match Catalog::read(&dir)? {
        Some(catalog) => catalog,
        None => Catalog {
            // An old single revision has no turn ID. Do not treat earlier
            // prefixes as empty after this session gets turn references.
            unknown_prefix: target.try_exists()? || has_unimported_state(old_store)?,
            ..Catalog::default()
        },
    };
    let id = stage
        .0
        .file_name()
        .and_then(|name| name.to_str())
        .and_then(|name| name.strip_prefix(".state-"))
        .filter(|id| is_uuid(id))
        .ok_or_else(|| io::Error::other("Invalid checkpoint revision ID."))?;
    if let Some(turn) = turn {
        if !is_uuid(&turn) {
            return Err(io::Error::other("Invalid checkpoint turn ID."));
        }
        catalog.pruned.pending_mut().remove(&turn);
        if catalog.turns.insert(turn.clone(), id.into()).is_none() {
            let keep = recent
                .iter()
                .rev()
                .filter(|id| *id != &turn)
                .take(KEEP_TURNS - 1);
            let keep = keep.chain(std::iter::once(&turn)).collect::<BTreeSet<_>>();
            catalog.turns.retain(|turn, _| {
                let retain = keep.contains(turn);
                if !retain {
                    catalog.pruned.pending_mut().insert(turn.clone());
                }
                retain
            });
        }
    }
    catalog.pruned.flush(&dir)?;
    catalog.live = Some(id.into());
    let revision = dir.join(id);
    fs::rename(&stage.0, &revision)?;
    if let Err(error) = catalog.write(&dir) {
        let _ = fs::remove_file(revision);
        return Err(error);
    }
    catalog.collect(&dir);
    Ok(())
}

pub(super) fn open_live(target: &Path) -> io::Result<Option<super::Sealed>> {
    let dir = target.with_extension("history");
    // Publication can replace a catalog and collect its old revision between reads.
    for _ in 0..3 {
        if let Some(catalog) = Catalog::read(&dir)? {
            let Some(revision) = catalog.live else {
                return Ok(None);
            };
            match sealed(&dir.join(revision)) {
                Err(error) if missing(&error) => continue,
                result => return result.map(Some),
            }
        }
        return match sealed(target) {
            Err(error) if missing(&error) => Ok(None),
            result => result.map(Some),
        };
    }
    Err(io::Error::other(
        "Cannot open the committed checkpoint revision.",
    ))
}

/// Removes the destination state unless the store commits its transaction.
pub(crate) struct ForkState(pub(super) Option<PathBuf>);

impl ForkState {
    pub(crate) fn committed(mut self) {
        self.0.take();
    }
}

impl Drop for ForkState {
    fn drop(&mut self) {
        if let Some(path) = self.0.take() {
            let _ = fs::remove_dir_all(path);
        }
    }
}

fn copy_sealed(path: &Path, to: &Path, runtime_id: &str) -> io::Result<()> {
    let (mut file, saved, chunked, offset) = sealed(path)?;
    if saved.runtime_id != runtime_id
        || (!chunked && file.metadata()?.len().saturating_sub(offset) > FRAME_BYTES as u64)
    {
        return Err(io::Error::other("The checkpoint format is not supported."));
    }
    if fs::hard_link(path, to).is_err() {
        use std::io::Seek;
        file.rewind()?;
        let mut output = OpenOptions::new()
            .create_new(true)
            .write(true)
            .mode(0o600)
            .open(to)?;
        let bytes = file.metadata()?.len();
        if bytes > offset + super::STATE_BYTES as u64
            || io::copy(&mut file.take(bytes), &mut output)? != bytes
        {
            return Err(io::Error::other("Cannot copy the complete checkpoint."));
        }
        super::flush(&output)?;
    }
    Ok(())
}

/// Run only on the native store writer, with publication and GC excluded.
pub(crate) fn fork_state(
    home: &Path,
    from: &str,
    to: &str,
    runtime_id: &str,
    turns: &[(String, String)],
    whole: bool,
) -> io::Result<ForkState> {
    if !directory(&home.join("runtime-state"))? {
        reject_unimported_state(&home.join("sandbox").join(from))?;
        return Ok(ForkState(None));
    }
    let src = target(home, from)?;
    let dir = src.with_extension("history");
    let dst = target(home, to)?.with_extension("history");
    let mut catalog = Catalog::default();
    let legacy;
    if let Some(source) = Catalog::read(&dir)? {
        let mut after = turns;
        for (i, (old, new)) in turns.iter().enumerate() {
            if let Some(rev) = source.turns.get(old) {
                catalog.turns.insert(new.clone(), rev.clone());
                catalog.live = Some(rev.clone());
                after = turns.get(i + 1..).unwrap_or_default();
            }
        }
        if source.pruned.contains_any(&dir, after)? {
            return Err(io::Error::other("The checkpoint revision was pruned."));
        }
        if whole && source.turns.is_empty() && source.pruned.is_empty() {
            catalog.live = source.live;
        }
        if catalog.live.is_none() && source.unknown_prefix {
            return Err(io::Error::other(
                "No checkpoint is known for the selected turn.",
            ));
        }
        catalog.unknown_prefix = source.unknown_prefix;
        legacy = false;
    } else {
        match fs::symlink_metadata(&src) {
            Err(error) if missing(&error) => {
                reject_unimported_state(&home.join("sandbox").join(from))?;
                return Ok(ForkState(None));
            }
            Err(error) => return Err(error),
            Ok(info) if !info.is_file() || !whole => {
                return Err(io::Error::other(
                    "No checkpoint is known for the selected turn.",
                ));
            }
            Ok(_) => (),
        }
        catalog.live = Some(to.to_owned());
        catalog.unknown_prefix = true;
        legacy = true;
    }
    if catalog.live.is_none() {
        return Ok(ForkState(None));
    }
    fs::DirBuilder::new().mode(0o700).create(&dst)?;
    let staged = ForkState(Some(dst.clone()));
    for rev in catalog.revisions().collect::<BTreeSet<_>>() {
        let path = if legacy { src.clone() } else { dir.join(rev) };
        copy_sealed(&path, &dst.join(rev), runtime_id)?;
    }
    catalog.write(&dst)?;
    Ok(staged)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::server::NativeRandom;
    use vis_core::ports::Random;
    use vis_guest::runtime::StateFormat;

    fn id() -> String {
        NativeRandom.uuid().unwrap()
    }

    #[test]
    fn old_live_checkpoint_does_not_make_an_unknown_prefix_empty() {
        let home = std::env::temp_dir().join(id());
        fs::DirBuilder::new().mode(0o700).create(&home).unwrap();
        let _cleanup = ForkState(Some(home.clone()));
        let parent = id();
        let from = target(&home, &parent).unwrap();
        let format = StateFormat {
            runtime_id: "test".into(),
            format_id: "test-seal".into(),
            format_version: std::num::NonZeroU64::MIN,
        };
        let (old, next) = (id(), id());
        let stage = write_revision(&from, &format, 1);
        fs::rename(&stage.0, &from).unwrap();
        let remap = [(old.clone(), id()), (next.clone(), id())];
        let child = id();
        assert!(fork_state(&home, &parent, &child, "test", &remap[..1], false).is_err());
        assert!(fork_state(&home, &parent, &child, "test", &remap, true).is_ok());
        let newer = write_revision(&from, &format, 2);
        publish(
            &from,
            &home.join("legacy"),
            newer,
            Some(next.clone()),
            &[old, next],
        )
        .unwrap();
        assert!(fork_state(&home, &parent, &child, "test", &remap[..1], false).is_err());
        assert!(fork_state(&home, &parent, &child, "test", &remap, true).is_ok());
    }

    fn write_revision(from: &Path, format: &StateFormat, number: u8) -> Temp {
        let (stage, mut file) = temp(from).unwrap();
        super::super::header(&mut file, format, true).unwrap();
        writeln!(file, "{}", vis_codec::etag::sha256_hex(&[number])).unwrap();
        file.write_all(&[number]).unwrap();
        stage
    }

    #[test]
    fn compact_prune_log_keeps_old_prefixes_and_ignores_uncommitted_bytes() {
        let home = std::env::temp_dir().join(id());
        fs::DirBuilder::new().mode(0o700).create(&home).unwrap();
        let _cleanup = ForkState(Some(home.clone()));
        let parent = id();
        let from = target(&home, &parent).unwrap();
        let dir = from.with_extension("history");
        fs::create_dir(&dir).unwrap();
        let format = StateFormat {
            runtime_id: "test".into(),
            format_id: "test-seal".into(),
            format_version: std::num::NonZeroU64::MIN,
        };
        let old: BTreeSet<_> = (0..PRUNE_BATCH).map(|_| id()).collect();
        // A catalog from before the compact log has its pruned IDs in an array.
        let legacy = serde_json::json!([null, {}, old, false]);
        fs::write(dir.join("catalog.json"), legacy.to_string()).unwrap();
        let current = id();
        publish(
            &from,
            &home.join("legacy"),
            write_revision(&from, &format, 42),
            Some(current.clone()),
            std::slice::from_ref(&current),
        )
        .unwrap();
        let catalog = Catalog::read(&dir).unwrap().unwrap();
        assert_eq!(catalog.pruned.count(), PRUNE_BATCH as u64);
        assert!(catalog.pruned.pending().is_empty());
        assert!(fs::metadata(dir.join("catalog.json")).unwrap().len() < 384);

        let before = id();
        OpenOptions::new()
            .append(true)
            .open(dir.join("pruned"))
            .unwrap()
            .write_all(before.as_bytes())
            .unwrap();
        let mut remap = vec![(before, id()), (old.first().unwrap().clone(), id())];
        assert!(fork_state(&home, &parent, &id(), "test", &remap[..1], false).is_ok());
        assert!(fork_state(&home, &parent, &id(), "test", &remap, false).is_err());
        remap.push((current, id()));
        assert!(fork_state(&home, &parent, &id(), "test", &remap, true).is_ok());
    }

    #[test]
    fn prefix_revisions_are_remapped_and_staged_until_commit() {
        let home = std::env::temp_dir().join(id());
        fs::DirBuilder::new().mode(0o700).create(&home).unwrap();
        let _cleanup = ForkState(Some(home.clone()));
        let parent = id();
        let from = target(&home, &parent).unwrap();
        let runtime_id = "test";
        let format = StateFormat {
            runtime_id: runtime_id.into(),
            format_id: "test-seal".into(),
            format_version: std::num::NonZeroU64::MIN,
        };
        let mut turns = Vec::new();
        for number in 0..10_u8 {
            turns.push(id());
            let stage = write_revision(&from, &format, number);
            publish(
                &from,
                &home.join("legacy"),
                stage,
                turns.last().cloned(),
                &turns,
            )
            .unwrap();
        }
        let remap: Vec<_> = turns.iter().map(|turn| (turn.clone(), id())).collect();
        let rejected = id();
        assert!(fork_state(&home, &parent, &rejected, runtime_id, &remap[..2], false).is_err());
        assert!(
            !from
                .with_file_name(rejected)
                .with_extension("history")
                .exists()
        );

        let child = id();
        let dst = from.with_file_name(&child);
        let staged = fork_state(&home, &parent, &child, runtime_id, &remap[..4], false).unwrap();
        let catalog = Catalog::read(&dst.with_extension("history"))
            .unwrap()
            .unwrap();
        assert_eq!(
            catalog.turns.keys().collect::<BTreeSet<_>>(),
            [&remap[2].1, &remap[3].1].into()
        );
        let (mut child_file, _, _, _) = open_live(&dst).unwrap().unwrap();
        let mut value = [0];
        child_file.read_exact(&mut value).unwrap();
        assert_eq!(value, [3]);
        drop(child_file);
        drop(staged);
        assert!(!dst.with_extension("history").exists());

        let staged = fork_state(&home, &parent, &child, runtime_id, &remap[..4], false).unwrap();
        staged.committed();
        assert!(dst.with_extension("history").is_dir());
        let (mut parent_file, _, _, _) = open_live(&from).unwrap().unwrap();
        parent_file.read_exact(&mut value).unwrap();
        assert_eq!(value, [9]);
    }
}
