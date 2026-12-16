use crate::{assets, catalog, env_path, liquid::Runner};
use serde_json::{Value, json};
use std::{
    fmt,
    path::{Path, PathBuf},
    sync::Mutex,
};
use vis_gateway_core::ports::{
    DecisionRefusal, LocalDecision, Precision, Residency, ResidencyState,
};

pub(crate) struct Store {
    root: PathBuf,
    resident: Mutex<Option<(&'static str, Runner)>>,
    state: Mutex<Option<(&'static str, ResidencyState)>>,
}

impl fmt::Debug for Store {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("Store")
            .field("state", &self.state)
            .finish_non_exhaustive()
    }
}

impl Store {
    pub(crate) fn new(home: &Path) -> Self {
        Self {
            root: env_path("VIS_DECISION_MODELS_DIR")
                .unwrap_or_else(|| home.join("models/decisions")),
            resident: Mutex::default(),
            state: Mutex::default(),
        }
    }

    fn path(&self, model: &Value) -> PathBuf {
        self.root
            .join(assets::field(model, "id"))
            .join(assets::field(model, "revision"))
            .join(assets::field(model, "install-dir"))
    }

    pub(crate) fn residency(&self, id: &str, precision: Precision) -> Residency {
        let Precision::Int8 = precision;
        let Some(model) = catalog::decision(id) else {
            return Residency::default();
        };
        let installed = assets::complete(model, &self.path(model));
        if !installed {
            return Residency::default();
        }
        // Queries do not wait for the model to load or finish a prediction.
        let state = if self.resident.is_poisoned() {
            ResidencyState::Cold
        } else {
            self.state
                .lock()
                .ok()
                .and_then(|state| state.filter(|(key, _)| *key == id).map(|(_, state)| state))
                .unwrap_or_default()
        };
        Residency { installed, state }
    }

    pub(crate) fn predict(&self, mut work: LocalDecision) -> Result<Value, DecisionRefusal> {
        let model = catalog::decision(&work.model_id).ok_or(DecisionRefusal::UnknownModel)?;
        if work.model_id != work.model_ref {
            return Err(DecisionRefusal::UnknownModel);
        }
        let revision = assets::field(model, "revision");
        let Precision::Int8 = work.precision;
        if work.revision.as_deref().is_some_and(|r| r != revision) {
            return Err(DecisionRefusal::UnknownArtifact);
        }
        let path = self.path(model);
        if !assets::complete(model, &path) {
            return Err(DecisionRefusal::ModelNotInstalled);
        }
        work.revision.get_or_insert_with(|| revision.to_owned());
        if work.input.questions.is_empty() {
            return Ok(json!({
                "model": work.model_id,
                "routing": {"model": work.input.model, "model_ref": work.model_ref,
                            "revision": work.revision, "precision": "int8"},
                "answers": {}, "usage": {"input_tokens": 0, "output_tokens": 0}
            }));
        }
        let id = assets::field(model, "id");
        let mut resident = self.resident.lock().unwrap_or_else(|poisoned| {
            let mut resident = poisoned.into_inner();
            *resident = None;
            self.set_state(None);
            self.resident.clear_poison();
            resident
        });
        if resident.as_ref().is_none_or(|(key, _)| *key != id) {
            self.set_state(Some((id, ResidencyState::Loading)));
            // Drop the former model before allocating the next one.
            *resident = None;
            let runner = Runner::open(&path, id == "d1-omni-600M");
            self.set_state(runner.as_ref().ok().map(|_| (id, ResidencyState::Ready)));
            *resident = Some((id, runner?));
        }
        let result = resident
            .as_mut()
            .expect("model was opened")
            .1
            .predict(&work);
        if matches!(
            result,
            Err(DecisionRefusal::Unavailable(_) | DecisionRefusal::InvalidBundle)
        ) {
            *resident = None;
            self.set_state(None);
        }
        result
    }

    fn set_state(&self, value: Option<(&'static str, ResidencyState)>) {
        *self.state.lock().expect("decision residency state") = value;
    }
}

/// Download and verify the official GGUF weights and multimodal projector.
pub fn install(home: &Path, id: &str) -> Result<PathBuf, String> {
    let model = catalog::decision(id).ok_or("Unknown decision model")?;
    let path = Store::new(home).path(model);
    assets::install(model, &path, |_, _| {}).map_err(|err| err.to_string())?;
    Ok(path)
}
