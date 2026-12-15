//! One offline decision trainer. Save path-free receipts in the shared store.

use crate::{
    assets::Scratch,
    decision::{self, Store},
    decision_registry::{self as registry, read_json, write_json},
    nonce,
};
use serde_json::{Value, json};
use std::{
    fs,
    io::{self, Read},
    path::{Path, PathBuf},
    process::{Command, Stdio},
    rc::Rc,
    sync::{
        Arc, Mutex,
        atomic::{AtomicBool, Ordering},
        mpsc,
    },
    thread,
    time::{Duration, Instant},
};
use vis_gateway_core::{
    ApiError,
    ports::{DecisionRefusal as Error, DecisionUpload, ImportedDecision, Inference, Precision},
    services::{ApiFuture, DecisionRegistry},
};

const INPUTS: [(&str, &str, u64); 4] = [
    ("train_data", "train.jsonl", 16 * 1024 * 1024),
    ("eval_data", "eval.jsonl", 16 * 1024 * 1024),
    ("training_config", "config.json", 16 * 1024),
    ("validation_policy", "policy.json", 16 * 1024),
];
const STAGES: [&str; 7] = [
    "loading",
    "training",
    "checkpoint_saved",
    "exporting",
    "validated",
    "publishing",
    "completed",
];

#[derive(Debug)]
pub(crate) struct Registry(Arc<Manager>);

#[derive(Debug)]
struct Manager {
    models: Arc<Store>,
    home: PathBuf,
    active: Mutex<Option<Active>>,
    alias_lock: Mutex<()>,
    worker: Mutex<Option<thread::JoinHandle<()>>>,
}

#[derive(Debug)]
struct Active {
    id: String,
    cancel: Arc<AtomicBool>,
}

struct Settings {
    interpreter: PathBuf,
    data: PathBuf,
    user: PathBuf,
    path: std::ffi::OsString,
    timeout: Duration,
    threads: Option<u64>,
}

impl Settings {
    fn current(fallback_home: &Path) -> Result<Self, Error> {
        let abs = |name| {
            std::env::var_os(name)
                .map(PathBuf::from)
                .filter(|p| p.is_absolute())
        };
        let interpreter = abs("VIS_DECISION_TRAINING_PYTHON")
            .filter(|p| p.is_file())
            .ok_or(Error::TrainingUnavailable)?;
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            if !fs::metadata(&interpreter).is_ok_and(|m| m.permissions().mode() & 0o111 != 0) {
                return Err(Error::TrainingUnavailable);
            }
        }
        let data = abs("VIS_DECISION_TRAINING_DATA_ROOT")
            .and_then(|d| d.canonicalize().ok())
            .filter(|p| p.is_dir())
            .ok_or(Error::TrainingUnavailable)?;
        let user = abs("HOME")
            .or_else(|| abs("USERPROFILE"))
            .unwrap_or_else(|| fallback_home.into());
        let limit = |name, min, max| {
            std::env::var(name)
                .ok()?
                .parse::<u64>()
                .ok()
                .filter(|n| (min..=max).contains(n))
        };
        Ok(Self {
            interpreter,
            data,
            user,
            path: std::env::var_os("PATH").unwrap_or_else(|| "/usr/bin:/bin".into()),
            timeout: Duration::from_secs(
                limit("VIS_DECISION_TRAINING_TIMEOUT_S", 60, 21600).unwrap_or(7200),
            ),
            threads: limit("VIS_DECISION_TRAINING_THREADS", 1, 1024),
        })
    }
}

impl Registry {
    pub(crate) fn new(home: &Path, models: Arc<Store>) -> Self {
        Self(Arc::new(Manager {
            models,
            home: home.into(),
            active: Mutex::default(),
            alias_lock: Mutex::default(),
            worker: Mutex::default(),
        }))
    }
}

impl Drop for Registry {
    fn drop(&mut self) {
        let Ok(active) = self.0.active.lock() else {
            return;
        };
        if let Some(active) = &*active {
            active.cancel.store(true, Ordering::Release);
        }
        drop(active);
        // Reap the trained child during a normal gateway stop. Do not wait for a model probe.
        let deadline = Instant::now() + Duration::from_secs(2);
        if let Ok(mut worker) = self.0.worker.lock() {
            while worker.as_ref().is_some_and(|job| !job.is_finished()) && Instant::now() < deadline
            {
                thread::sleep(Duration::from_millis(20));
            }
            if worker.as_ref().is_some_and(thread::JoinHandle::is_finished)
                && let Some(worker) = worker.take()
            {
                let _ = worker.join();
            }
        }
    }
}

async fn blocking<T: Send + 'static>(
    f: impl FnOnce() -> Result<T, Error> + Send + 'static,
) -> Result<T, ApiError> {
    tokio::task::spawn_blocking(f)
        .await
        .map_err(|_| Error::CapacityExceeded)?
        .map_err(Into::into)
}

impl DecisionRegistry for Registry {
    fn precision(&self) -> ApiFuture<'_, Precision> {
        Box::pin(async {
            Ok(
                if std::env::var("VIS_DECISION_PRECISION").as_deref() == Ok("int8") {
                    Precision::Int8
                } else {
                    Precision::Fp32
                },
            )
        })
    }

    fn versions(&self) -> ApiFuture<'_, Vec<ImportedDecision>> {
        let root = self.0.models.root.clone();
        Box::pin(blocking(move || Ok(registry::versions(&root))))
    }

    fn resolve(&self, name: String) -> ApiFuture<'_, Option<ImportedDecision>> {
        let root = self.0.models.root.clone();
        Box::pin(blocking(move || {
            let names;
            let reference = if registry::ref_valid(&name) {
                &name
            } else {
                names = registry::aliases(&root)?;
                let Some(reference) = names[&name].as_str() else {
                    return Ok(None);
                };
                reference
            };
            Ok(registry::record(&root, reference))
        }))
    }

    fn alias(&self, name: String) -> ApiFuture<'_, Option<Value>> {
        let root = self.0.models.root.clone();
        Box::pin(blocking(move || {
            Ok(registry::aliases(&root)?[&name]
                .as_str()
                .map(|reference| json!({"alias":name,"model_ref":reference})))
        }))
    }

    fn activate(
        &self,
        name: String,
        reference: String,
        expected: Option<String>,
    ) -> ApiFuture<'_, Option<Value>> {
        let manager = self.0.clone();
        Box::pin(blocking(move || {
            manager.activate(name, reference, expected).map(Some)
        }))
    }

    fn import(
        &self,
        mut upload: DecisionUpload,
        inference: Option<Rc<dyn Inference>>,
    ) -> ApiFuture<'_, Value> {
        use tokio::{fs as async_fs, io::AsyncWriteExt};
        Box::pin(async move {
            if inference.is_none() {
                while upload.read().await?.is_some() {}
                return Err(
                    Error::Unavailable("Decision model runtime is not available".into()).into(),
                );
            }
            let root = self.0.models.root.clone();
            let parent = root.join("registered");
            let bad_store = |_| Error::InvalidRegistry;
            async_fs::create_dir_all(&parent).await.map_err(bad_store)?;
            let path = parent.join(format!(".upload-{}", nonce().map_err(bad_store)?));
            async_fs::create_dir(&path).await.map_err(bad_store)?;
            let scratch = Scratch(path);
            let archive = scratch.0.join("upload.zip");
            let mut file = async_fs::File::create(&archive).await.map_err(bad_store)?;
            while let Some(chunk) = upload.read().await? {
                file.write_all(&chunk).await.map_err(bad_store)?;
            }
            file.flush().await.map_err(bad_store)?;
            drop(file);
            let sha = upload.sha256().to_owned();
            blocking(move || {
                let result = registry::register_upload(&root, &archive, &sha);
                drop(scratch);
                result
            })
            .await
        })
    }

    fn training_start(&self, request: Value) -> ApiFuture<'_, Option<Value>> {
        let manager = self.0.clone();
        Box::pin(blocking(move || {
            let settings = Settings::current(&manager.home)?;
            manager.start(request, settings).map(Some)
        }))
    }

    fn training_job(&self, id: String, cancel: bool) -> ApiFuture<'_, Option<Value>> {
        let manager = self.0.clone();
        Box::pin(blocking(move || manager.job(&id, cancel)))
    }
}

impl Manager {
    fn activate(
        &self,
        name: String,
        reference: String,
        expected: Option<String>,
    ) -> Result<Value, Error> {
        if !registry::alias_valid(&name)
            || !registry::ref_valid(&reference)
            || expected.as_deref().is_some_and(|r| !registry::ref_valid(r))
        {
            return Err(Error::InvalidAlias);
        }
        let _guard = self.alias_lock.lock().map_err(|_| Error::InvalidRegistry)?;
        let root = &self.models.root;
        if registry::record(root, &reference).is_none() {
            return Err(Error::UnknownModel);
        }
        let mut aliases = registry::aliases(root)?;
        if aliases[&name].as_str() != expected.as_deref() {
            return Err(Error::AliasConflict);
        }
        aliases[&name] = json!(reference);
        write_json(&root.join("aliases.json"), &aliases).map_err(|_| Error::InvalidRegistry)?;
        Ok(json!({"alias":name,"model_ref":reference}))
    }

    fn dir(&self, id: &str) -> PathBuf {
        self.models.root.join("jobs").join(id)
    }

    fn read(&self, id: &str) -> Result<Option<Value>, Error> {
        if !valid_id(id) {
            return Ok(None);
        }
        match read_json(&self.dir(id).join("status.json")) {
            Ok(row) if row["job_id"] == id => Ok(Some(row)),
            Ok(_) => Err(Error::InvalidRegistry),
            Err(e) if e.kind() == io::ErrorKind::NotFound => Ok(None),
            Err(_) => Err(Error::InvalidRegistry),
        }
    }

    fn write(&self, id: &str, row: &Value) -> Result<(), Error> {
        write_json(&self.dir(id).join("status.json"), row).map_err(|_| Error::InvalidRegistry)
    }

    fn job(&self, id: &str, cancel: bool) -> Result<Option<Value>, Error> {
        let active = self.active.lock().map_err(|_| Error::CapacityExceeded)?;
        let Some(mut row) = self.read(id)? else {
            return Ok(None);
        };
        if let Some(live) = active.as_ref().filter(|a| a.id == id) {
            if cancel {
                live.cancel.store(true, Ordering::Release);
                row["status"] = json!("cancelling");
                row["stage"] = json!("cancelling");
                self.write(id, &row)?;
            }
        } else if cancel {
            fs::remove_dir_all(self.dir(id)).map_err(|_| Error::InvalidRegistry)?;
            row = json!({"job_id":id,"status":"deleted"});
        } else if matches!(
            row["status"].as_str(),
            Some("running" | "cancelling" | "registering")
        ) {
            row["status"] = json!("failed");
            row["stage"] = json!("interrupted");
            row["error"] = json!("Gateway stopped during training");
            self.write(id, &row)?;
        }
        Ok(Some(row))
    }

    fn checkpoint(&self, model: &str, request: &Value) -> Result<PathBuf, Error> {
        if let Some(source) = request.get("source_job_id") {
            let id = source
                .as_str()
                .filter(|id| valid_id(id))
                .ok_or(Error::InvalidRequest)?;
            let previous = self.job(id, false)?.ok_or(Error::InvalidRequest)?;
            let dir = self.dir(id).join("output/checkpoint");
            if previous["model_id"] != model
                || !matches!(previous["status"].as_str(), Some("completed" | "failed"))
                || !dir.join("PROVENANCE.json").is_file()
            {
                return Err(Error::InvalidRequest);
            }
            return Ok(dir);
        }
        let (_, artifact, path) = self
            .models
            .locate(model, "training")
            .ok_or(Error::InvalidRequest)?;
        if !decision::installed(artifact, &path) {
            return Err(Error::ModelNotInstalled);
        }
        Ok(path)
    }

    fn start(self: &Arc<Self>, request: Value, settings: Settings) -> Result<Value, Error> {
        let model = request
            .get("model_id")
            .map_or(Some("laya-typed-decisions"), Value::as_str)
            .ok_or(Error::InvalidRequest)?;
        let files = INPUTS
            .map(|(key, name, size)| {
                Ok((
                    key,
                    name,
                    size,
                    approved(&settings.data, &request[key], size, name)?,
                ))
            })
            .into_iter()
            .collect::<Result<Vec<_>, Error>>()?;
        let checkpoint = self.checkpoint(model, &request)?;
        let id = job_id()?;
        let dir = self.dir(&id);
        let cancel = Arc::new(AtomicBool::new(false));
        {
            let mut active = self.active.lock().map_err(|_| Error::CapacityExceeded)?;
            if active.is_some() {
                return Err(Error::CapacityExceeded);
            }
            let parent = dir.parent().expect("job root");
            fs::create_dir_all(parent).map_err(|_| Error::InvalidRegistry)?;
            let count = fs::read_dir(parent)
                .map_err(|_| Error::InvalidRegistry)?
                .flatten()
                .filter(|d| d.path().join("status.json").is_file())
                .count();
            if count >= 4 {
                return Err(Error::CapacityExceeded);
            }
            self.models.training.store(true, Ordering::Release);
            if let Err(error) = self.models.release_resident() {
                self.models.training.store(false, Ordering::Release);
                return Err(error);
            }
            *active = Some(Active {
                id: id.clone(),
                cancel: cancel.clone(),
            });
        }
        let out = self.stage_and_run(&dir, &id, model, checkpoint, files, settings, cancel);
        if out.is_err() {
            let _ = fs::remove_dir_all(&dir);
            let mut active = self.active.lock().map_err(|_| Error::CapacityExceeded)?;
            *active = None;
            self.models.training.store(false, Ordering::Release);
        }
        out
    }

    #[allow(clippy::too_many_arguments)]
    fn stage_and_run(
        self: &Arc<Self>,
        dir: &Path,
        id: &str,
        model: &str,
        checkpoint: PathBuf,
        files: Vec<(&str, &str, u64, fs::File)>,
        settings: Settings,
        cancel: Arc<AtomicBool>,
    ) -> Result<Value, Error> {
        fs::create_dir(dir).map_err(|_| Error::InvalidRegistry)?;
        let input = dir.join("input");
        fs::create_dir(&input).map_err(|_| Error::InvalidRegistry)?;
        let mut spec = json!({"model_id":model,"checkpoint":checkpoint,"output_dir":dir.join("output"),
            "archive":dir.join("inference.zip"),"result":dir.join("result.json")});
        for (key, name, size, source) in files {
            let dest = input.join(name);
            let mut file = fs::File::create(&dest).map_err(|_| Error::InvalidRegistry)?;
            let used = io::copy(&mut source.take(size + 1), &mut file)
                .map_err(|_| Error::InvalidRequest)?;
            if !(1..=size).contains(&used) {
                return Err(Error::InvalidRequest);
            }
            spec[key] = json!(dest);
        }
        write_json(&dir.join("spec.json"), &spec).map_err(|_| Error::InvalidRegistry)?;
        let status = json!({"job_id":id,"model_id":model,"status":"running","stage":"staging"});
        self.write(id, &status)?;
        let manager = self.clone();
        let worker_id = id.to_owned();
        let model = model.to_owned();
        let handle = thread::Builder::new()
            .name("decision-training".into())
            .spawn(move || manager.run(&worker_id, &model, settings, cancel))
            .map_err(|_| Error::CapacityExceeded)?;
        let mut slot = self.worker.lock().map_err(|_| Error::CapacityExceeded)?;
        if let Some(old) = slot.replace(handle) {
            let _ = old.join();
        }
        Ok(status)
    }

    fn event(&self, id: &str, event: Value) {
        let Ok(active) = self.active.lock() else {
            return;
        };
        if !active
            .as_ref()
            .is_some_and(|a| a.id == id && !a.cancel.load(Ordering::Acquire))
        {
            return;
        }
        let Some(stage) = event["stage"]
            .as_str()
            .filter(|stage| STAGES.contains(stage))
        else {
            return;
        };
        let step = event["step"].as_u64().filter(|&n| n <= 100000);
        let limit = event["max_steps"]
            .as_u64()
            .filter(|n| (1..=100000).contains(n));
        if !event["step"].is_null() && step.is_none()
            || !event["max_steps"].is_null() && limit.is_none()
        {
            return;
        }
        if let Ok(Some(mut row)) = self.read(id) {
            row["stage"] = json!(stage);
            if let Some(n) = step {
                row["step"] = json!(n);
            }
            if let Some(n) = limit {
                row["max_steps"] = json!(n);
            }
            let _ = self.write(id, &row);
        }
    }

    fn register(
        &self,
        id: &str,
        model: &str,
        dir: &Path,
        cancel: &AtomicBool,
    ) -> Result<(String, Value), Error> {
        let result = read_json(&dir.join("result.json")).map_err(|_| Error::InvalidArchive)?;
        let archive = dir.join("inference.zip");
        let sha = result["sha256"]
            .as_str()
            .filter(|sha| registry::hex(sha, 64))
            .ok_or(Error::InvalidArchive)?;
        let accuracy = |key| {
            result[key]
                .as_f64()
                .is_some_and(|n| (0.0..=1.0).contains(&n))
        };
        let action = if model.starts_with("decision2") || model.starts_with("d3-") {
            result["action_accuracy"].is_null()
        } else {
            accuracy("action_accuracy")
        };
        if !accuracy("decision_accuracy")
            || !action
            || !fs::metadata(&archive).is_ok_and(|f| Some(f.len()) == result["bytes"].as_u64())
        {
            return Err(Error::InvalidArchive);
        }
        {
            let _active = self.active.lock().map_err(|_| Error::CapacityExceeded)?;
            if cancel.load(Ordering::Acquire) {
                return Err(Error::CapacityExceeded);
            }
            let mut row = self.read(id)?.ok_or(Error::InvalidRegistry)?;
            row["status"] = json!("registering");
            row["stage"] = json!("registering");
            self.write(id, &row)?;
        }
        let reference = registry::register(&self.models.root, &archive, sha, model, || {
            cancel.load(Ordering::Acquire)
        })?;
        Ok((
            reference,
            json!({"decision_accuracy":result["decision_accuracy"],"action_accuracy":result["action_accuracy"]}),
        ))
    }

    fn run(&self, id: &str, model: &str, settings: Settings, cancel: Arc<AtomicBool>) {
        let dir = self.dir(id);
        let done = execute(&dir, settings, &cancel, |event| self.event(id, event))
            .and_then(|()| self.register(id, model, &dir, &cancel));
        let _ = fs::remove_file(dir.join("inference.zip"));
        let _ = fs::remove_dir_all(dir.join("output/inference"));
        let Ok(mut active) = self.active.lock() else {
            return;
        };
        if let Ok(Some(mut row)) = self.read(id) {
            let stage = match done {
                Ok((reference, metrics)) => {
                    row["model_ref"] = json!(reference);
                    row["metrics"] = metrics;
                    "completed"
                }
                Err(_) if cancel.load(Ordering::Acquire) => {
                    row["error"] = json!("Decision training was cancelled");
                    "cancelled"
                }
                Err(_) => {
                    row["error"] = json!("Decision training or validation failed");
                    "failed"
                }
            };
            row["stage"] = json!(stage);
            row["status"] = json!(stage);
            let _ = self.write(id, &row);
        }
        *active = None;
        self.models.training.store(false, Ordering::Release);
    }
}

fn approved(root: &Path, value: &Value, size: u64, dest: &str) -> Result<fs::File, Error> {
    let name = value.as_str().ok_or(Error::InvalidRequest)?;
    if !(1..=128).contains(&name.len())
        || !name.as_bytes()[0].is_ascii_alphanumeric()
        || !name
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || b"._-".contains(&b))
        || name.rsplit_once('.').map(|(_, ext)| ext) != dest.rsplit_once('.').map(|(_, ext)| ext)
    {
        return Err(Error::InvalidRequest);
    }
    let file = root.join(name);
    if !file
        .symlink_metadata()
        .is_ok_and(|m| m.is_file() && (1..=size).contains(&m.len()))
        || !file.canonicalize().is_ok_and(|p| p.parent() == Some(root))
    {
        return Err(Error::InvalidRequest);
    }
    fs::File::open(file).map_err(|_| Error::InvalidRequest)
}

fn job_id() -> Result<String, Error> {
    let mut id = nonce().map_err(|_| Error::CapacityExceeded)?;
    id.replace_range(12..13, "4");
    let variant = match id.as_bytes()[16] % 4 {
        0 => "8",
        1 => "9",
        2 => "a",
        _ => "b",
    };
    id.replace_range(16..17, variant);
    for i in [20, 16, 12, 8] {
        id.insert(i, '-');
    }
    Ok(id)
}

fn valid_id(id: &str) -> bool {
    id.len() == 36
        && id.bytes().enumerate().all(|(i, b)| {
            if matches!(i, 8 | 13 | 18 | 23) {
                b == b'-'
            } else {
                b.is_ascii_digit() || (b'a'..=b'f').contains(&b)
            }
        })
}

fn execute(
    dir: &Path,
    settings: Settings,
    cancel: &AtomicBool,
    progress: impl Fn(Value),
) -> Result<(), Error> {
    if cancel.load(Ordering::Acquire) {
        return Err(Error::CapacityExceeded);
    }
    let mut command = Command::new(settings.interpreter);
    command
        .args(["-I", "-m", "blockether.vis_decisions._worker"])
        .arg(dir.join("spec.json"))
        .current_dir(dir)
        .env_clear()
        .env("HOME", settings.user)
        .env("PATH", settings.path)
        .env("LANG", "C.UTF-8")
        .env("HF_HUB_OFFLINE", "1")
        .env("TRANSFORMERS_OFFLINE", "1")
        .env("HF_DATASETS_OFFLINE", "1")
        .env("CUDA_VISIBLE_DEVICES", "")
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::null());
    if let Some(n) = settings.threads {
        command.env("OMP_NUM_THREADS", n.to_string());
    }
    let mut child = command.spawn().map_err(|_| Error::TrainingUnavailable)?;
    let stdout = child.stdout.take().expect("piped output");
    let (send, receive) = mpsc::sync_channel(64);
    if thread::Builder::new()
        .name("decision-progress".into())
        .spawn(move || updates(stdout, send))
        .is_err()
    {
        let _ = child.kill();
        let _ = child.wait();
        return Err(Error::CapacityExceeded);
    }
    let deadline = Instant::now() + settings.timeout;
    let result = loop {
        if cancel.load(Ordering::Acquire) || Instant::now() >= deadline {
            break Err(Error::CapacityExceeded);
        }
        for _ in 0..64 {
            let Ok(event) = receive.try_recv() else {
                break;
            };
            progress(event);
        }
        match child.try_wait() {
            Ok(Some(status)) => {
                break if status.success() {
                    Ok(())
                } else {
                    Err(Error::InvalidBundle)
                };
            }
            Ok(None) => thread::sleep(Duration::from_millis(25)),
            Err(_) => break Err(Error::InvalidBundle),
        }
    };
    if result.is_err() {
        let _ = child.kill();
    }
    let _ = child.wait();
    // Do not wait for a process that inherits stdout and keeps it open.
    let drain = Instant::now() + Duration::from_millis(250);
    while let Ok(event) = receive.recv_timeout(drain.saturating_duration_since(Instant::now())) {
        progress(event);
        if Instant::now() >= drain {
            break;
        }
    }
    result
}

fn updates(mut stdout: impl Read, events: mpsc::SyncSender<Value>) {
    let mut line = Vec::new();
    let mut buffer = [0; 1024];
    let mut skip = false;
    while let Ok(n @ 1..) = stdout.read(&mut buffer) {
        for &byte in &buffer[..n] {
            if byte == b'\n' {
                if !skip && let Ok(event) = serde_json::from_slice(&line) {
                    let _ = events.try_send(event);
                }
                line.clear();
                skip = false;
            } else if line.len() == 1023 {
                skip = true;
            } else if !skip {
                line.push(byte);
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn progress_discards_oversize_and_invalid_lines() {
        let (send, receive) = mpsc::sync_channel(4);
        let input = format!(
            "{}\nnot json\n{{\"stage\":\"exporting\",\"step\":3}}\n",
            " ".repeat(1024)
        );
        updates(input.as_bytes(), send);
        assert_eq!(
            receive.into_iter().collect::<Vec<_>>(),
            [json!({"stage":"exporting","step":3})]
        );
    }
}
