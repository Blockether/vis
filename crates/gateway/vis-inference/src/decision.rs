use crate::{assets, catalog, edge, env_path, liquid, lock};
use serde_json::{Value, json};
use std::{
    fmt, io,
    path::{Path, PathBuf},
    sync::Mutex,
    time::{Duration, Instant},
};
use vis_gateway_core::ports::{
    DecisionRefusal, LocalDecision, Precision, Residency, ResidencyState,
};

enum Runner {
    Edge(edge::Runner),
    Liquid(liquid::Runner),
}

impl Runner {
    fn open(id: &str, path: &Path) -> Result<Self, DecisionRefusal> {
        match id {
            "d3-edge" => edge::Runner::open(path).map(Self::Edge),
            "d1-omni-600M" | "d1-3B" => {
                liquid::Runner::open(path, id == "d1-omni-600M").map(Self::Liquid)
            }
            _ => Err(DecisionRefusal::UnknownModel),
        }
    }
}

struct Loaded {
    id: &'static str,
    runner: Runner,
    used: Instant,
}

pub(crate) struct Store {
    root: PathBuf,
    resident: Mutex<Option<Loaded>>,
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

    fn projector_dir(&self, model: &Value) -> PathBuf {
        self.path(model)
            .with_file_name(assets::field(&model["projector"], "install-dir"))
    }

    pub(crate) fn d3_projector_installed(&self) -> bool {
        catalog::decision("d3-edge")
            .is_some_and(|model| assets::complete(&model["projector"], &self.projector_dir(model)))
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

    fn projector_path(&self, model: &Value) -> Result<PathBuf, DecisionRefusal> {
        let dir = self.projector_dir(model);
        if !assets::complete(&model["projector"], &dir) {
            return Err(DecisionRefusal::ProjectorNotInstalled);
        }
        Ok(dir.join("mmproj.gguf"))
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
        if !assets::complete(model, &self.path(model)) {
            return Err(DecisionRefusal::ModelNotInstalled);
        }
        work.revision.get_or_insert_with(|| revision.to_owned());
        let (media, projector) = if work.model_id == "d3-edge" {
            let images = edge::images(&work)?;
            let projector = if images.is_empty() {
                None
            } else {
                Some(self.projector_path(model)?)
            };
            (images, projector)
        } else {
            (liquid::media(&work)?, None)
        };
        if work.input.questions.is_empty() {
            return Ok(json!({
                "model": work.model_id,
                "routing": {"model": work.input.model, "model_ref": work.model_ref,
                            "revision": work.revision, "precision": "int8"},
                "answers": {}, "usage": {"input_tokens": 0, "output_tokens": 0}
            }));
        }
        self.with_runner(model, |runner| match runner {
            Runner::Edge(runner) => runner.predict(&work, media, projector.as_deref()),
            Runner::Liquid(runner) => runner.predict(&work, media),
        })
    }

    pub(crate) fn load(&self, id: &str, accept_license: bool) -> Result<(), DecisionRefusal> {
        let model = catalog::decision(id).ok_or(DecisionRefusal::UnknownModel)?;
        ensure_installed(model, &self.path(model), accept_license, download)?;
        self.with_runner(model, |_| Ok(()))
    }

    pub(crate) fn sweep(&self, now: Instant, idle: impl Fn(&str) -> Option<Duration>) {
        // Never block a sweep on an active prediction or unload its model.
        let Ok(mut resident) = self.resident.try_lock() else {
            return;
        };
        if resident.as_ref().is_some_and(|loaded| {
            idle(loaded.id).is_some_and(|limit| now.saturating_duration_since(loaded.used) >= limit)
        }) {
            *resident = None;
            self.set_state(None);
        }
    }

    fn with_runner<T>(
        &self,
        model: &'static Value,
        run: impl FnOnce(&mut Runner) -> Result<T, DecisionRefusal>,
    ) -> Result<T, DecisionRefusal> {
        let id = assets::field(model, "id");
        let mut resident = self.resident.lock().unwrap_or_else(|poisoned| {
            let mut resident = poisoned.into_inner();
            *resident = None;
            self.set_state(None);
            self.resident.clear_poison();
            resident
        });
        if resident.as_ref().is_none_or(|loaded| loaded.id != id) {
            self.set_state(Some((id, ResidencyState::Loading)));
            // Drop the former model before allocating the next one.
            *resident = None;
            let runner = Runner::open(id, &self.path(model));
            self.set_state(runner.as_ref().ok().map(|_| (id, ResidencyState::Ready)));
            *resident = Some(Loaded {
                id,
                runner: runner?,
                used: Instant::now(),
            });
        }
        let Some(loaded) = resident.as_mut() else {
            return Err(DecisionRefusal::InvalidBundle);
        };
        let result = run(&mut loaded.runner);
        loaded.used = Instant::now();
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
        *lock(&self.state) = value;
    }
}

fn ensure_installed(
    model: &Value,
    path: &Path,
    accept_license: bool,
    download: impl FnOnce(&Value, &Path) -> io::Result<()>,
) -> Result<(), DecisionRefusal> {
    if assets::complete(model, path) {
        return Ok(());
    }
    if model["is-opt-in"] == true && !accept_license {
        return Err(DecisionRefusal::LicenseRequired);
    }
    download(model, path).map_err(|_| {
        let id = assets::field(model, "id");
        DecisionRefusal::Unavailable(format!(
            "Could not download or verify {id}. Check the network and free disk space."
        ))
    })
}

fn install_error(id: &str, error: DecisionRefusal) -> String {
    if let DecisionRefusal::Unavailable(message) = error {
        message
    } else {
        format!("Could not install {id}: {error:?}")
    }
}

fn download(model: &Value, path: &Path) -> io::Result<()> {
    assets::install(model, path, |_, _| {})
}

/// Download and verify pinned GGUF weights after any required license acceptance.
pub fn install(home: &Path, id: &str, accept_license: bool) -> Result<PathBuf, String> {
    let model = catalog::decision(id).ok_or("Unknown decision model")?;
    let path = Store::new(home).path(model);
    ensure_installed(model, &path, accept_license, download).map_err(|error| {
        if matches!(error, DecisionRefusal::LicenseRequired) {
            return format!(
                "Accept the {} before downloading {id}: {}",
                assets::field(model, "license"),
                assets::field(model, "license-url"),
            );
        }
        install_error(id, error)
    })?;
    Ok(path)
}

/// Download and verify the optional D3 Edge image projector. Does not install text weights.
pub fn install_d3_projector(home: &Path) -> Result<PathBuf, String> {
    let model = catalog::decision("d3-edge").ok_or("Unknown decision model")?;
    let path = Store::new(home).projector_dir(model);
    ensure_installed(&model["projector"], &path, false, download)
        .map_err(|error| install_error("the D3 Edge projector", error))?;
    Ok(path)
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::{
        fs,
        sync::atomic::{AtomicUsize, Ordering},
    };

    #[test]
    fn downloads_require_consent_for_liquid_but_not_edge() {
        let dir = assets::Scratch(std::env::temp_dir().join(crate::nonce().unwrap()));
        let calls = AtomicUsize::new(0);
        let fetch = |_: &Value, _: &Path| {
            calls.fetch_add(1, Ordering::SeqCst);
            Ok(())
        };
        for (i, id) in ["d1-omni-600M", "d1-3B"].into_iter().enumerate() {
            let model = catalog::decision(id).unwrap();
            assert_eq!(
                ensure_installed(model, &dir.0, false, fetch),
                Err(DecisionRefusal::LicenseRequired),
            );
            assert_eq!(calls.load(Ordering::SeqCst), i);
            assert_eq!(ensure_installed(model, &dir.0, true, fetch), Ok(()));
            assert_eq!(calls.load(Ordering::SeqCst), i + 1);
        }
        let edge = catalog::decision("d3-edge").unwrap();
        assert_eq!(ensure_installed(edge, &dir.0, false, fetch), Ok(()));
        assert_eq!(calls.load(Ordering::SeqCst), 3);
        assert!(!dir.0.exists());
    }

    #[test]
    fn edge_accepts_only_explicit_image_bytes() {
        let dir = assets::Scratch(std::env::temp_dir().join(crate::nonce().unwrap()));
        let store = Store {
            root: dir.0.clone(),
            resident: Mutex::default(),
            state: Mutex::default(),
        };
        let work = |images, files| LocalDecision {
            model_ref: "d3-edge".into(),
            model_id: "d3-edge".into(),
            revision: None,
            precision: Precision::Int8,
            input: vis_gateway_core::ports::DecisionInput {
                model: "d3-edge".into(),
                state: json!("ready"),
                images,
                files,
                questions: Vec::new(),
            },
        };
        assert_eq!(
            store.predict(work(vec![], vec![])),
            Err(DecisionRefusal::ModelNotInstalled)
        );
        let image = work(vec![b"\x89PNG\r\n\x1a\n".to_vec()], vec![]);
        assert_eq!(edge::images(&image), Ok(image.input.images.as_slice()));
        assert_eq!(
            store.predict(image),
            Err(DecisionRefusal::ModelNotInstalled)
        );
        assert_eq!(
            edge::images(&work(vec![], vec![vec![0]])),
            Err(DecisionRefusal::InvalidRequest)
        );
        assert_eq!(
            edge::images(&work(vec![vec![0]], vec![])),
            Err(DecisionRefusal::InvalidRequest)
        );
        assert!(!dir.0.exists());
    }

    #[test]
    fn edge_text_install_does_not_depend_on_projector_receipt() {
        let dir = assets::Scratch(std::env::temp_dir().join(crate::nonce().unwrap()));
        let mut model = catalog::decision("d3-edge").unwrap().clone();
        let revision = assets::field(&model, "revision").to_owned();
        assert_eq!(model["projector"]["revision"], revision);
        assert_eq!(
            model["projector"]["sources"][0]["files"][0]["bytes"],
            115_923_744
        );
        model["sources"][0]["files"][0]["bytes"] = json!(1);
        model["projector"]["sources"][0]["files"][0]["bytes"] = json!(1);
        let store = Store {
            root: dir.0.clone(),
            resident: Mutex::default(),
            state: Mutex::default(),
        };
        let text = store.path(&model);
        let projector = store.projector_dir(&model);
        assert_eq!(text.parent(), projector.parent());
        fs::create_dir_all(&text).unwrap();
        fs::write(text.join(".vis-verified"), &revision).unwrap();
        fs::write(text.join("model.gguf"), b"x").unwrap();
        let vision = &model["projector"];
        assert!(assets::complete(&model, &text));
        assert!(!assets::complete(vision, &projector));
        fs::create_dir_all(&projector).unwrap();
        fs::write(projector.join("mmproj.gguf"), b"x").unwrap();
        assert!(!assets::complete(vision, &projector));
        fs::write(projector.join(".vis-verified"), &revision).unwrap();
        assert!(assets::complete(vision, &projector));
        assert!(assets::complete(&model, &text));
    }

    #[test]
    fn installed_liquid_needs_no_consent_but_partial_liquid_does() {
        let dir = assets::Scratch(std::env::temp_dir().join(crate::nonce().unwrap()));
        fs::create_dir(&dir.0).unwrap();
        let mut model = catalog::decision("d1-omni-600M").unwrap().clone();
        // Keep the pinned inventory and receipt checks with tiny fixture files.
        for file in model["sources"][0]["files"].as_array_mut().unwrap() {
            file["bytes"] = json!(1);
        }
        let no_download = |_: &Value, _: &Path| panic!("would download without consent");
        fs::write(
            dir.0.join(".vis-verified"),
            assets::field(&model, "revision"),
        )
        .unwrap();
        fs::write(dir.0.join("model.gguf"), b"x").unwrap();
        assert_eq!(
            ensure_installed(&model, &dir.0, false, no_download),
            Err(DecisionRefusal::LicenseRequired),
        );
        fs::write(dir.0.join("mmproj.gguf"), b"x").unwrap();
        assert_eq!(ensure_installed(&model, &dir.0, false, no_download), Ok(()));
    }
}
