//! Native file adapter for the Vis event journal.

mod markers;

pub use markers::{LiveMarker, WaitingMarker};

use crate::journal::{
    JournalError, JournalFuture, JournalReceipt, JournalRecord, JournalSnapshot, MAX_JOURNAL_BYTES,
    RESERVATION_COUNT, WRITE_TIMEOUT_MS, WRITER_CAPACITY,
};
use crate::{AttachRead, AttachReadPermit, AttachReader, Event, Kind, session_id};
use std::{
    collections::HashMap,
    fs::{self, File, OpenOptions},
    io::{self, BufRead, BufReader, Read, Seek, SeekFrom, Write},
    path::{Path, PathBuf},
    sync::{
        Arc, Mutex,
        atomic::{AtomicBool, AtomicU64, Ordering},
    },
    time::Duration,
};
use tokio::{
    sync::{mpsc, oneshot},
    task, time,
};

const WRITE_TIMEOUT: Duration = Duration::from_millis(WRITE_TIMEOUT_MS);
// Drain ready work only. Do not wait to fill the batch before writing a row.
const WRITER_BATCH: usize = 16;
/// How much of a journal `high_water` reads when the session has a floor.
const TAIL_BYTES: u64 = 256 * 1024;
static FLOOR_LOCK: Mutex<()> = Mutex::new(());
static REPLACEMENT_ID: AtomicU64 = AtomicU64::new(0);

#[derive(Debug)]
struct WriteRow {
    event: Arc<Event>,
    stored: bool,
    done: Option<oneshot::Sender<bool>>,
}

#[derive(Debug)]
enum WriteWork {
    Row(WriteRow),
    Forget(String, oneshot::Sender<io::Result<()>>),
    Flush(oneshot::Sender<()>),
}

#[derive(Clone, Debug, Default)]
pub struct FileStamp(Option<FileGeneration>);

#[derive(Clone, Debug, Eq, PartialEq)]
struct FileGeneration {
    identity: Option<(u64, u64)>,
    size: u64,
    modified: Option<std::time::SystemTime>,
}

/// The host supplies VIS_HOME, a process UUID, and a PID. Open this adapter
/// inside its tokio runtime. Dropping every sender lets the writer drain and end.
#[derive(Debug)]
pub struct FileJournal {
    dir: PathBuf,
    ranges: Arc<Mutex<HashMap<String, (u64, u64)>>>,
    writer: mpsc::Sender<WriteWork>,
}

impl FileJournal {
    pub fn new(home: &Path, producer: String, pid: i64) -> Self {
        Self::with_host(home, producer, pid, |_| true, |_, _| ())
    }

    /// `failed` gets the first row of each run of rows that the writer cannot write.
    pub fn with_host(
        home: &Path,
        producer: String,
        pid: i64,
        pid_alive: fn(i64) -> bool,
        failed: fn(&Event, &io::Error),
    ) -> Self {
        let dir = home.join("gateway/events");
        let (writer, mut queue) = mpsc::channel::<WriteWork>(WRITER_CAPACITY);
        let output = dir.clone();
        tokio::spawn(async move {
            let mut batch = Vec::with_capacity(WRITER_BATCH);
            let mut open = Appenders::default();
            let failing = Arc::new(AtomicBool::new(false));
            while queue.recv_many(&mut batch, WRITER_BATCH).await != 0 {
                let output = output.clone();
                let producer = producer.clone();
                let failing = failing.clone();
                (batch, open) = task::spawn_blocking(move || {
                    for work in batch.drain(..) {
                        match work {
                            WriteWork::Row(row) => {
                                let result = write_event(
                                    &output, &row.event, &producer, pid, row.stored, &mut open,
                                );
                                let written = result.is_ok();
                                if !failing.swap(!written, Ordering::Relaxed)
                                    && let Err(error) = result
                                {
                                    failed(&row.event, &error);
                                }
                                if let Some(gateway) = output.parent() {
                                    markers::update(gateway, &row.event, pid, written, pid_alive);
                                }
                                if let Some(done) = row.done {
                                    let _ = done.send(written);
                                }
                            }
                            WriteWork::Forget(sid, done) => {
                                open.forget(&sid);
                                let _ = done.send(remove_session(&output, &sid));
                            }
                            WriteWork::Flush(done) => drop(done.send(())),
                        }
                    }
                    (batch, open)
                })
                .await
                .unwrap_or_else(|_| (Vec::with_capacity(WRITER_BATCH), Appenders::default()));
            }
        });
        Self {
            dir,
            ranges: Arc::default(),
            writer,
        }
    }

    /// Avoid reading a quiet journal again. Compare metadata from the file
    /// descriptor, so a concurrent rotation cannot label bytes as the new file.
    pub async fn read_changed(
        &self,
        sid: &str,
        previous: FileStamp,
    ) -> Result<Option<(FileStamp, JournalSnapshot)>, JournalError> {
        let dir = self.dir.clone();
        let sid = sid.to_owned();
        blocking(move || {
            let base = session_base(&dir, &sid)?;
            let file = match File::open(base.with_extension("ndjson")) {
                Ok(file) => file,
                Err(err) if err.kind() == io::ErrorKind::NotFound => {
                    return Ok(previous
                        .0
                        .is_some()
                        .then_some((FileStamp::default(), JournalSnapshot::default())));
                }
                Err(err) => return Err(err),
            };
            let metadata = file.metadata()?;
            let identity = file_identity(&metadata);
            let stamp = Some(FileGeneration {
                identity,
                size: metadata.len(),
                modified: metadata.modified().ok(),
            });
            if stamp == previous.0 {
                return Ok(None);
            }
            Ok(Some((
                FileStamp(stamp),
                read_open_snapshot(file, identity, metadata.len())?,
            )))
        })
        .await
    }

    /// Look up a large frame after it leaves the in-memory ring. A blocked
    /// read keeps its slot until the blocking closure returns.
    pub fn attach_reader(&self) -> AttachReader {
        let dir = self.dir.clone();
        Arc::new(move |read, permit| {
            // Snapshots use the complete rows in the in-memory ring.
            let AttachRead::Reference { sid, seq } = read else {
                return None;
            };
            let dir = dir.clone();
            Some(Box::pin(async move {
                task::spawn_blocking(move || read_reference(&dir, &sid, seq, &permit))
                    .await
                    .ok()
                    .flatten()
            }))
        })
    }

    pub async fn sessions(&self) -> Result<Vec<String>, JournalError> {
        let dir = self.dir.clone();
        blocking(move || {
            let files = match fs::read_dir(dir) {
                Ok(files) => files,
                Err(err) if err.kind() == io::ErrorKind::NotFound => return Ok(Vec::new()),
                Err(err) => return Err(err),
            };
            Ok(files
                .filter_map(Result::ok)
                .filter_map(|entry| {
                    let name = entry.file_name();
                    let id = name.to_str()?.strip_suffix(".ndjson")?;
                    session_id(id).filter(|normal| normal == id)
                })
                .collect())
        })
        .await
    }

    /// Release cached sequence reservations without touching the journal or its floor.
    pub fn release_reservation(&self, sid: &str) -> bool {
        let Ok(mut ranges) = self.ranges.try_lock() else {
            return false;
        };
        ranges.remove(sid);
        true
    }

    pub async fn forget(&self, sid: &str) -> Result<(), JournalError> {
        self.ranges
            .lock()
            .map_err(|_| JournalError("Journal ranges unavailable".into()))?
            .remove(sid);
        let (done, removed) = oneshot::channel();
        self.writer
            .send(WriteWork::Forget(sid.to_owned(), done))
            .await
            .map_err(|_| JournalError("Journal writer stopped".into()))?;
        removed
            .await
            .map_err(|e| JournalError(e.to_string()))?
            .map_err(|e| JournalError(e.to_string()))
    }
}

/// Find one journal row of a session. Stop when the permit is cancelled.
fn read_reference(
    dir: &Path,
    sid: &str,
    seq: u64,
    permit: &AttachReadPermit,
) -> Option<Vec<Event>> {
    if permit.cancelled() {
        return None;
    }
    let base = session_base(dir, sid).ok()?;
    let file = File::open(base.with_extension("ndjson")).ok()?;
    let size = file.metadata().ok()?.len();
    if size > MAX_JOURNAL_BYTES || permit.cancelled() {
        return None;
    }
    let mut reader = BufReader::new(file.take(size));
    let mut line = Vec::new();
    while !permit.cancelled() {
        line.clear();
        if reader.read_until(b'\n', &mut line).ok()? == 0 || !line.ends_with(b"\n") {
            break;
        }
        if let Some(record) = JournalRecord::from_line(&line)
            && record.event.seq() == seq
            && record.event.sid() == sid
        {
            return Some(vec![record.event]);
        }
    }
    None
}

/// The host serializes reserve, fan-out and queue admission for a session.
/// Wait for a write receipt after releasing the session lock.
impl FileJournal {
    pub fn high_water<'a>(&'a self, sid: &'a str) -> JournalFuture<'a, u64> {
        let dir = self.dir.clone();
        let sid = sid.to_owned();
        blocking(move || {
            let base = session_base(&dir, &sid)?;
            let floor = read_floor(&base).unwrap_or_default();
            // `reserve` saves the floor before it gives out a sequence, so a floor covers
            // each row. A power cut can bring an old floor back: the last rows show that.
            let saved = if floor == 0 {
                read_snapshot(&base)
            } else {
                read_tail(&base)
            }
            .map_or(0, |snapshot| snapshot.high_water());
            Ok(floor.max(saved))
        })
    }

    pub fn reserve<'a>(&'a self, sid: &'a str, previous: u64) -> JournalFuture<'a, u64> {
        // A hit needs no file I/O. If a refill owns the lock, wait on a blocking thread.
        if let Ok(next) = next_after(previous)
            && let Ok(ranges) = self.ranges.try_lock()
            && ranges
                .get(sid)
                .is_some_and(|(first, last)| (*first..=*last).contains(&next))
        {
            return Box::pin(async move { Ok(next) });
        }
        let dir = self.dir.clone();
        let ranges = self.ranges.clone();
        let sid = sid.to_owned();
        blocking(move || {
            let base = session_base(&dir, &sid)?;
            let next = next_after(previous)?;
            let mut ranges = ranges
                .lock()
                .map_err(|_| io::Error::other("Journal ranges unavailable"))?;
            if ranges
                .get(&sid)
                .is_some_and(|(first, last)| (*first..=*last).contains(&next))
            {
                return Ok(next);
            }
            let _guard = FLOOR_LOCK
                .lock()
                .map_err(|_| io::Error::other("Journal lock unavailable"))?;
            fs::create_dir_all(&dir)?;
            let lock = OpenOptions::new()
                .create(true)
                .truncate(false)
                .write(true)
                .open(dir.join(".seq.lock"))?;
            record_lock(&lock)?;
            let first = next.max(next_after(read_floor(&base)?)?);
            let last = first
                .checked_add(RESERVATION_COUNT - 1)
                .filter(|n| *n <= i64::MAX as u64)
                .ok_or_else(|| io::Error::other("Journal sequence exhausted"))?;
            write_floor(&base, last)?;
            ranges.insert(sid, (first, last));
            Ok(first)
        })
    }

    /// Wait until the writer is done with the rows that it got before this call. False if it
    /// takes too long.
    pub async fn flush(&self) -> bool {
        let (done, flushed) = oneshot::channel();
        let drained = async {
            self.writer.send(WriteWork::Flush(done)).await.is_ok() && flushed.await.is_ok()
        };
        time::timeout(WRITE_TIMEOUT, drained).await == Ok(true)
    }

    /// A transient write can drop on a full queue. The receipt confirms the write, not fsync.
    /// The writer takes rows in the order of these calls. After a receipt it is also done with
    /// the earlier rows. `None` for a stored row: the queue stayed full, and the row is lost.
    pub fn submit(
        &self,
        event: impl Into<Arc<Event>>,
        stored: bool,
    ) -> JournalFuture<'_, Option<JournalReceipt>> {
        let event = event.into();
        if !stored {
            let _ = self.writer.try_send(WriteWork::Row(WriteRow {
                event,
                stored,
                done: None,
            }));
            return Box::pin(async { Ok(None) });
        }
        let (done, receipt) = oneshot::channel();
        let pending = self.writer.try_send(WriteWork::Row(WriteRow {
            event,
            stored,
            done: Some(done),
        }));
        let writer = self.writer.clone();
        Box::pin(async move {
            match pending {
                Err(mpsc::error::TrySendError::Closed(_)) => return Ok(None),
                Err(mpsc::error::TrySendError::Full(row)) => {
                    if !matches!(
                        time::timeout(WRITE_TIMEOUT, writer.send(row)).await,
                        Ok(Ok(()))
                    ) {
                        return Ok(None);
                    }
                }
                Ok(()) => (),
            }
            let receipt: JournalReceipt = Box::pin(async move {
                Ok(matches!(
                    time::timeout(WRITE_TIMEOUT, receipt).await,
                    Ok(Ok(true))
                ))
            });
            Ok(Some(receipt))
        })
    }

    pub fn append(&self, event: impl Into<Arc<Event>>, stored: bool) -> JournalFuture<'_, bool> {
        let admitted = self.submit(event, stored);
        Box::pin(async move {
            match admitted.await? {
                Some(receipt) => receipt.await,
                None => Ok(false),
            }
        })
    }

    /// Read complete rows as one generation. See `JournalSnapshot::after`.
    pub fn read<'a>(&'a self, sid: &'a str) -> JournalFuture<'a, JournalSnapshot> {
        let dir = self.dir.clone();
        let sid = sid.to_owned();
        blocking(move || read_snapshot(&session_base(&dir, &sid)?))
    }
}

fn remove_session(dir: &Path, sid: &str) -> io::Result<()> {
    let base = session_base(dir, sid)?;
    for ext in ["ndjson", "seq"] {
        match fs::remove_file(base.with_extension(ext)) {
            Err(err) if err.kind() != io::ErrorKind::NotFound => return Err(err),
            _ => (),
        }
    }
    if let Some(gateway) = dir.parent() {
        markers::forget(gateway, sid);
    }
    Ok(())
}

fn blocking<'a, T, F>(f: F) -> JournalFuture<'a, T>
where
    T: Send + 'static,
    F: FnOnce() -> io::Result<T> + Send + 'static,
{
    // Copy request coordinates before this call; a worker does not hold a
    // reference into the local gateway.
    Box::pin(async move {
        let result = task::spawn_blocking(f)
            .await
            .map_err(|e| JournalError(e.to_string()))?;
        result.map_err(|e| JournalError(e.to_string()))
    })
}

fn next_after(previous: u64) -> io::Result<u64> {
    previous
        .checked_add(1)
        .filter(|n| *n <= i64::MAX as u64)
        .ok_or_else(|| io::Error::other("Journal sequence exhausted"))
}

fn session_base(dir: &Path, sid: &str) -> io::Result<PathBuf> {
    let normal = session_id(sid)
        .filter(|normal| normal == sid)
        .ok_or_else(|| io::Error::new(io::ErrorKind::InvalidInput, "Invalid journal session ID"))?;
    Ok(dir.join(normal))
}

#[cfg(unix)]
fn record_lock(file: &File) -> io::Result<()> {
    use rustix::{
        fs::{FlockOperation, fcntl_lock},
        io::Errno,
    };
    loop {
        match fcntl_lock(file, FlockOperation::LockExclusive) {
            Err(Errno::INTR) => (),
            result => return result.map_err(Into::into),
        }
    }
}

#[cfg(windows)]
fn record_lock(file: &File) -> io::Result<()> {
    file.lock()
}

#[cfg(not(any(unix, windows)))]
fn record_lock(_: &File) -> io::Result<()> {
    Err(io::Error::new(
        io::ErrorKind::Unsupported,
        "Journal file lock unavailable",
    ))
}

fn read_floor(base: &Path) -> io::Result<u64> {
    match fs::read_to_string(base.with_extension("seq")) {
        Err(e) if e.kind() == io::ErrorKind::NotFound => Ok(0),
        data => data?
            .trim()
            .parse::<i64>()
            .map(|n| n.max(0) as u64)
            .map_err(|_| {
                io::Error::new(io::ErrorKind::InvalidData, "Invalid journal sequence floor")
            }),
    }
}

fn write_floor(base: &Path, floor: u64) -> io::Result<()> {
    let tmp = base.with_extension("seq.tmp");
    fs::write(&tmp, floor.to_string())?;
    fs::rename(tmp, base.with_extension("seq"))
}

/// The last complete rows of a journal, at most `TAIL_BYTES`.
fn read_tail(base: &Path) -> io::Result<JournalSnapshot> {
    let mut file = File::open(base.with_extension("ndjson"))?;
    let start = file.metadata()?.len().saturating_sub(TAIL_BYTES);
    file.seek(SeekFrom::Start(start))?;
    let mut bytes = Vec::new();
    file.take(TAIL_BYTES).read_to_end(&mut bytes)?;
    if start > 0 {
        // The first row is cut.
        let cut = bytes.iter().position(|b| *b == b'\n');
        bytes.drain(..cut.map_or(bytes.len(), |at| at + 1));
    }
    Ok(JournalSnapshot::new(None, bytes))
}

fn read_snapshot(base: &Path) -> io::Result<JournalSnapshot> {
    let file = match File::open(base.with_extension("ndjson")) {
        Ok(file) => file,
        Err(e) if e.kind() == io::ErrorKind::NotFound => return Ok(JournalSnapshot::default()),
        Err(e) => return Err(e),
    };
    let metadata = file.metadata()?;
    read_open_snapshot(file, file_identity(&metadata), metadata.len())
}

fn file_identity(metadata: &fs::Metadata) -> Option<(u64, u64)> {
    #[cfg(unix)]
    {
        use std::os::unix::fs::MetadataExt;
        Some((metadata.dev(), metadata.ino()))
    }
    #[cfg(not(unix))]
    {
        let _ = metadata;
        None
    }
}

fn read_open_snapshot(
    file: File,
    identity: Option<(u64, u64)>,
    size: u64,
) -> io::Result<JournalSnapshot> {
    let mut bytes = Vec::new();
    file.take(size).read_to_end(&mut bytes)?;
    Ok(JournalSnapshot::new(identity, bytes))
}

/// Journal files that the writer task keeps open between rows. Only that task
/// appends to a journal, so a file with the expected length and a name can
/// take the next row without a new open and a tail check.
#[derive(Debug, Default)]
struct Appenders {
    files: HashMap<String, Appender>,
    /// Counts the rows, to find the file that waits the longest.
    clock: u64,
}

#[derive(Debug)]
#[cfg_attr(
    not(unix),
    expect(dead_code, reason = "only Unix reports a removed open file")
)]
struct Appender {
    file: File,
    len: u64,
    used: u64,
}

/// Open journals kept by the writer task. The session that was quiet the longest gives its
/// place away. With more running turns than places, each row would open its file again.
const APPENDERS: usize = 64;

impl Appenders {
    fn forget(&mut self, sid: &str) {
        self.files.remove(sid);
    }

    /// Append to a kept file. Return `None` if the file must be opened again.
    #[cfg(unix)]
    fn append(&mut self, sid: &str, row: &[u8]) -> Option<io::Result<()>> {
        use std::os::unix::fs::{FileExt, MetadataExt};
        self.clock = self.clock.saturating_add(1);
        let kept = self.files.get_mut(sid)?;
        kept.used = self.clock;
        let current = kept.file.metadata().ok().filter(|meta| {
            // A removed or replaced journal has no name. Another writer changes the length.
            meta.nlink() != 0 && meta.len() == kept.len && kept.len <= MAX_JOURNAL_BYTES
        });
        let Some(end) = current
            .and_then(|_| u64::try_from(row.len()).ok())
            .and_then(|row| kept.len.checked_add(row))
        else {
            self.files.remove(sid);
            return None;
        };
        let result = kept.file.write_all_at(row, kept.len);
        if result.is_ok() {
            kept.len = end;
        } else {
            self.files.remove(sid);
        }
        Some(result)
    }

    /// Only Unix keeps files. Drop any entry and open the file again.
    #[cfg(not(unix))]
    fn append(&mut self, sid: &str, _: &[u8]) -> Option<io::Result<()>> {
        self.files.remove(sid);
        None
    }

    fn keep(&mut self, sid: &str, file: File, len: u64) {
        if !cfg!(unix) {
            return;
        }
        if self.files.len() >= APPENDERS
            && !self.files.contains_key(sid)
            && let Some(quiet) = self
                .files
                .iter()
                .min_by_key(|(_, kept)| kept.used)
                .map(|(sid, _)| sid.clone())
        {
            self.files.remove(&quiet);
        }
        let used = self.clock;
        self.files
            .insert(sid.to_owned(), Appender { file, len, used });
    }
}

fn write_event(
    dir: &Path,
    event: &Event,
    producer: &str,
    pid: i64,
    stored: bool,
    open: &mut Appenders,
) -> io::Result<()> {
    let base = session_base(dir, event.sid())?;
    let row = JournalRecord::encode(event, producer, pid, stored);
    if event.kind() == Some(Kind::TurnStarted) {
        open.forget(event.sid());
        fs::create_dir_all(dir)?;
        let (file, len) = rotate(&base.with_extension("ndjson"), &[], &row)?;
        open.keep(event.sid(), file, len);
        return Ok(());
    }
    if let Some(result) = open.append(event.sid(), &row) {
        return result;
    }
    fs::create_dir_all(dir)?;
    let file = base.with_extension("ndjson");
    let mut handle = OpenOptions::new()
        .create(true)
        .truncate(false)
        .read(true)
        .write(true)
        .open(&file)?;
    let len = handle.metadata()?.len();
    if len > MAX_JOURNAL_BYTES {
        let mut head = Vec::new();
        BufReader::new(handle.take(len)).read_until(b'\n', &mut head)?;
        if head.last() != Some(&b'\n') {
            head.clear();
        }
        let (file, len) = rotate(&file, &head, &row)?;
        open.keep(event.sid(), file, len);
        return Ok(());
    }
    let complete = complete_length(&mut handle, len)?;
    if complete < len {
        handle.set_len(complete)?;
    }
    handle.seek(SeekFrom::Start(complete))?;
    handle.write_all(&row)?;
    if let Some(end) = u64::try_from(row.len())
        .ok()
        .and_then(|row| complete.checked_add(row))
    {
        open.keep(event.sid(), handle, end);
    }
    Ok(())
}

fn complete_length(file: &mut File, len: u64) -> io::Result<u64> {
    if len == 0 {
        return Ok(0);
    }
    file.seek(SeekFrom::Start(len - 1))?;
    let mut last = [0u8; 1];
    file.read_exact(&mut last)?;
    if last[0] == b'\n' {
        return Ok(len);
    }
    let mut end = len - 1;
    let mut chunk = [0; 8192];
    while end != 0 {
        let start = end.saturating_sub(chunk.len() as u64);
        let bytes = &mut chunk[..(end - start) as usize];
        file.seek(SeekFrom::Start(start))?;
        file.read_exact(bytes)?;
        if let Some(pos) = bytes.iter().rposition(|b| *b == b'\n') {
            return Ok(start + pos as u64 + 1);
        }
        end = start;
    }
    Ok(0)
}

/// Replace a journal with two rows. Return the open new file and its length.
fn rotate(file: &Path, head: &[u8], row: &[u8]) -> io::Result<(File, u64)> {
    let dir = file
        .parent()
        .ok_or_else(|| io::Error::other("The journal path has no directory"))?;
    loop {
        let n = REPLACEMENT_ID.fetch_add(1, Ordering::Relaxed);
        let tmp = dir.join(format!("journal-{}-{n}.rotate", std::process::id()));
        let mut replacement = match OpenOptions::new().write(true).create_new(true).open(&tmp) {
            Ok(file) => file,
            Err(e) if e.kind() == io::ErrorKind::AlreadyExists => continue,
            Err(e) => return Err(e),
        };
        let result = replacement
            .write_all(head)
            .and_then(|_| replacement.write_all(row))
            .and_then(|_| Ok(replacement.metadata()?.len()));
        // Windows cannot rename an open file, and only Unix keeps files.
        #[cfg(not(unix))]
        drop(replacement);
        let result = result.and_then(|len| fs::rename(&tmp, file).map(|()| len));
        if result.is_err() {
            let _ = fs::remove_file(&tmp);
        }
        #[cfg(not(unix))]
        let replacement = File::open(file)?;
        return result.map(|len| (replacement, len));
    }
}
