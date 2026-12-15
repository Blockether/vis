use crate::{
    assets::{Scratch, checksum, complete, download, field, model_digest},
    env_path, nonce,
};
use serde_json::Value;
use std::{
    fs,
    io::{self, Write},
    path::{Path, PathBuf},
    process::{Command, Stdio},
    sync::{
        Mutex, OnceLock,
        atomic::{AtomicBool, Ordering},
    },
};
use vis_gateway_core::ports::{
    DecisionRefusal, LocalDecision, Precision, Residency, ResidencyState,
};

pub(crate) fn catalog() -> &'static [Value] {
    static MODELS: OnceLock<Vec<Value>> = OnceLock::new();
    MODELS.get_or_init(crate::catalog::decisions)
}

#[derive(Debug)]
pub(crate) struct Store {
    pub(crate) root: PathBuf,
    pub(crate) training: AtomicBool,
    loading: AtomicBool,
    resident: Mutex<Option<(PathBuf, Runner)>>,
}

#[derive(Debug)]
pub(crate) enum Runner {
    Laya(Box<crate::laya::Model>),
    Other(Box<crate::decision_models::Model>),
}

impl Runner {
    pub(crate) fn valid_signature(&self) -> bool {
        match self {
            Self::Laya(model) => model.valid_signature(),
            Self::Other(model) => model.valid_signature(),
        }
    }

    pub(crate) fn predict(&mut self, work: LocalDecision) -> Result<Value, DecisionRefusal> {
        match self {
            Self::Laya(model) => model.predict(work),
            Self::Other(model) => model.predict(work),
        }
    }
}

impl Store {
    pub(crate) fn new(home: &Path) -> Self {
        Self {
            root: env_path("VIS_DECISION_MODELS_DIR")
                .unwrap_or_else(|| home.join("models/decisions")),
            loading: AtomicBool::new(false),
            training: AtomicBool::new(false),
            resident: Mutex::default(),
        }
    }

    pub(crate) fn locate(
        &self,
        id: &str,
        kind: &str,
    ) -> Option<(&'static Value, &'static Value, PathBuf)> {
        let model = catalog().iter().find(|row| row["id"] == id)?;
        let artifact = model.get("artifacts")?.get(kind)?;
        Some((
            model,
            artifact,
            self.root.join(id).join(field(model, "revision")).join(kind),
        ))
    }

    pub(crate) fn residency(&self, id: &str, precision: Precision) -> Residency {
        let (path, installed) = if let Some((_, artifact, path)) = self.locate(id, kind(precision))
        {
            let installed = installed(artifact, &path);
            (path, installed)
        } else if precision == Precision::Fp32
            && crate::decision_registry::record(&self.root, id).is_some()
        {
            (
                self.root.join("registered").join(id).join("inference"),
                true,
            )
        } else {
            return Residency::default();
        };
        let state = match self.resident.try_lock() {
            Ok(entry) if entry.as_ref().is_some_and(|(key, _)| key == &path) => {
                ResidencyState::Ready
            }
            Err(_) if self.loading.load(Ordering::Acquire) => ResidencyState::Loading,
            _ => ResidencyState::Cold,
        };
        Residency { installed, state }
    }

    pub(crate) fn predict(&self, work: LocalDecision) -> Result<Value, DecisionRefusal> {
        let (model, path) = if work.model_id == work.model_ref {
            let (model, artifact, path) = self
                .locate(&work.model_id, kind(work.precision))
                .ok_or(DecisionRefusal::UnknownArtifact)?;
            if !installed(artifact, &path) {
                return Err(DecisionRefusal::ModelNotInstalled);
            }
            (model.clone(), path)
        } else {
            let saved = crate::decision_registry::record(&self.root, &work.model_ref)
                .filter(|m| m.model_id == work.model_id)
                .ok_or(DecisionRefusal::UnknownModel)?;
            (
                serde_json::json!({"id": saved.model_id, "revision": saved.revision}),
                self.root
                    .join("registered")
                    .join(saved.model_ref)
                    .join("inference"),
            )
        };
        if work.input.questions.is_empty() {
            let engine = if work.model_id == "laya-typed-decisions" {
                "laya-rl-agent"
            } else {
                &work.model_id
            };
            let mut routing = serde_json::json!({"model":work.input.model,"model_ref":work.model_ref,"revision":work.revision});
            if work.precision == Precision::Int8 {
                routing["precision"] = serde_json::json!("int8");
            }
            return Ok(
                serde_json::json!({"model":engine,"routing":routing,"answers":{},"usage":{"input_tokens":0,"output_tokens":0}}),
            );
        }
        if self.training.load(Ordering::Acquire) {
            return Err(DecisionRefusal::CapacityExceeded);
        }
        let mut resident = self
            .resident
            .lock()
            .map_err(|_| DecisionRefusal::CapacityExceeded)?;
        if self.training.load(Ordering::Acquire) {
            return Err(DecisionRefusal::CapacityExceeded);
        }
        if resident.as_ref().is_none_or(|(key, _)| key != &path) {
            self.loading.store(true, Ordering::Release);
            *resident = None;
            let result = open_model(&model, &path, work.precision);
            self.loading.store(false, Ordering::Release);
            *resident = Some((path, result?));
        }
        resident.as_mut().expect("model was opened").1.predict(work)
    }

    pub(crate) fn release_resident(&self) -> Result<(), DecisionRefusal> {
        let mut resident = self
            .resident
            .try_lock()
            .map_err(|_| DecisionRefusal::CapacityExceeded)?;
        *resident = None;
        Ok(())
    }

    pub(crate) fn install(&self, id: &str, kind: &str) -> io::Result<()> {
        let (model, artifact, path) = self
            .locate(id, kind)
            .ok_or_else(|| io::Error::other("Unknown decision artifact"))?;
        if installed(artifact, &path) {
            return Ok(());
        }
        let parent = path.parent().expect("model revision path");
        fs::create_dir_all(parent)?;
        let work = Scratch(parent.join(format!(".vis-decision-{}", nonce()?)));
        fs::create_dir(&work.0)?;
        let archive = work.0.join("bundle.zip");
        let staged = work.0.join("model");
        if let Some(parts) = artifact["parts"].as_array() {
            let mut out = fs::File::create(&archive)?;
            let part = work.0.join("part.zip");
            for row in parts {
                download(row, &part, |_| ())?;
                io::copy(&mut fs::File::open(&part)?, &mut out)?;
                fs::remove_file(&part)?;
            }
            out.flush()?;
        } else {
            download(artifact, &archive, |_| ())?;
        }
        if !model_digest(&archive)?.matches(
            Some(artifact["bytes"].as_u64().unwrap_or(0)),
            field(artifact, "sha256"),
        ) {
            return Err(io::Error::other(
                "Decision archive checksum or size does not match",
            ));
        }
        fs::create_dir(&staged)?;
        // The entire pinned archive is authenticated before opening it.
        let status = Command::new("unzip")
            .arg("-q")
            .arg(&archive)
            .arg("-d")
            .arg(&staged)
            .stdin(Stdio::null())
            .stdout(Stdio::null())
            .stderr(Stdio::null())
            .status()?;
        if !status.success() {
            return Err(io::Error::other("Cannot extract decision archive"));
        }
        verify(model, artifact, kind, &staged)?;
        fs::write(
            staged.join(".vis-verified"),
            format!("{}\n", field(artifact, "sha256")),
        )?;
        let previous = work.0.join("previous");
        if installed(artifact, &path) {
            return Ok(());
        }
        if path.exists() {
            fs::rename(&path, &previous)?;
        }
        if let Err(err) = fs::rename(&staged, &path) {
            if previous.exists() {
                fs::rename(previous, path)?;
            }
            return Err(err);
        }
        Ok(())
    }
}

fn kind(precision: Precision) -> &'static str {
    match precision {
        Precision::Fp32 => "inference",
        Precision::Int8 => "inference-int8",
    }
}

pub(crate) fn open_model(
    model: &Value,
    path: &Path,
    precision: Precision,
) -> Result<Runner, DecisionRefusal> {
    let index: Value = serde_json::from_slice(
        &fs::read(path.join("PROVENANCE.json")).map_err(|_| DecisionRefusal::InvalidBundle)?,
    )
    .map_err(|_| DecisionRefusal::InvalidBundle)?;
    if index["model"] != model["id"]
        || index["revision"] != model["revision"]
        || index["format"] != "onnx"
        || (precision == Precision::Fp32 && index["precision"] != "fp32")
        || (precision == Precision::Int8
            && (index["precision"] != "int8"
                || index["kind"] != "inference"
                || index["source_fp32_sha256"] != model["artifacts"]["inference"]["sha256"]))
    {
        return Err(DecisionRefusal::InvalidBundle);
    }
    match model["id"].as_str().ok_or(DecisionRefusal::InvalidBundle)? {
        "laya-typed-decisions" => {
            crate::laya::Model::open(path).map(|runner| Runner::Laya(Box::new(runner)))
        }
        id => crate::decision_models::Model::open(id, path, &index)
            .map(|runner| Runner::Other(Box::new(runner))),
    }
}

pub(crate) fn installed(artifact: &Value, path: &Path) -> bool {
    fs::read_to_string(path.join(".vis-verified"))
        .is_ok_and(|text| text.trim() == field(artifact, "sha256"))
        && complete(artifact, path)
}

fn verify(model: &Value, artifact: &Value, kind: &str, path: &Path) -> io::Result<()> {
    let index: Value = serde_json::from_reader(fs::File::open(path.join("PROVENANCE.json"))?)?;
    if index["model"] != model["id"]
        || index["revision"] != model["revision"]
        || !complete(artifact, path)
    {
        return Err(io::Error::other(
            "Decision bundle identity or required files do not match",
        ));
    }
    if kind == "inference-int8"
        && (index["precision"] != "int8"
            || index["format"] != "onnx"
            || index["kind"] != "inference"
            || index["source_fp32_sha256"] != model["artifacts"]["inference"]["sha256"])
    {
        return Err(io::Error::other("Decision bundle precision does not match"));
    }
    let files = index["files"]
        .as_object()
        .filter(|files| !files.is_empty())
        .ok_or_else(|| io::Error::other("Decision archive is missing its file inventory"))?;
    for (name, facts) in files {
        use std::path::Component;
        if name.contains('\\')
            || Path::new(name)
                .components()
                .any(|c| !matches!(c, Component::Normal(_)))
        {
            return Err(io::Error::other("Unsafe decision archive path"));
        }
        let file = path.join(name);
        if !file.is_file()
            || fs::metadata(&file)?.len() != facts["bytes"].as_u64().unwrap_or_default()
            || Some(checksum(&file)?.as_str()) != facts["sha256"].as_str()
        {
            return Err(io::Error::other(
                "Decision bundle file checksum or size does not match",
            ));
        }
    }
    Ok(())
}

/// Download a pinned decision artifact into the same model tree as Vis 0.9.
/// No inference library is needed for installation.
pub fn install(
    home: &Path,
    id: &str,
    precision: Precision,
    training: bool,
) -> io::Result<Vec<(&'static str, PathBuf)>> {
    let store = Store::new(home);
    let mut paths = Vec::new();
    let kind = kind(precision);
    for kind in [Some(kind), training.then_some("training")]
        .into_iter()
        .flatten()
    {
        store.install(id, kind)?;
        let (_, _, path) = store
            .locate(id, kind)
            .expect("installed artifact is in the manifest");
        paths.push((kind, path));
    }
    Ok(paths)
}
