//! Installed bundles: models/generation/<id>/model.gguf and optional mmproj.gguf.
//! Keep one generator at a time. Never load a second set of weights before eviction.
use crate::{ModelIdle, failure, liquid, pressure, resident};
use serde_json::{Value, json};
use std::{
    fs,
    path::{Path, PathBuf},
    sync::{
        Arc, Mutex,
        atomic::{AtomicBool, Ordering},
    },
    time::Instant,
};
use vis_gateway_core::{ApiError, ports::LocalGeneration};
use vis_inference_c::d1::{
    Error,
    generate::{Generator, Prompt},
};

#[derive(Debug)]
struct Loaded {
    id: String,
    model: Generator,
    used: Instant,
    projector: bool,
}
#[derive(Debug)]
pub(crate) struct Store {
    root: PathBuf,
    loaded: Mutex<Option<Loaded>>,
}

fn check_files(path: &Path, projector: &Path, media: bool) -> Result<(), ApiError> {
    if !path.is_file() {
        return Err(ApiError::new(
            404,
            "not-found",
            "Generation model not installed",
        ));
    }
    if media && !projector.is_file() {
        return Err(ApiError::new(
            409,
            "engine-unavailable",
            "This model needs a media projector",
        ));
    }
    Ok(())
}

fn valid_id(id: &str) -> bool {
    (1..=64).contains(&id.len())
        && id
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'-' | b'_'))
}
fn invalid() -> ApiError {
    ApiError::new(
        400,
        "invalid-request",
        "Check prompt, media and model compatibility",
    )
}
fn native(err: Error) -> ApiError {
    match err {
        Error::Library => {
            failure("Generation needs matching libllama and libmtmd libraries in VIS_D1_LIB_DIR")
        }
        Error::Invalid => {
            ApiError::new(422, "invalid-request", "Unsupported media or chat template")
        }
        Error::TooLong(_) => ApiError::new(
            400,
            "invalid-request",
            "Generation exceeds the context or output limit",
        ),
        Error::Model => failure("Could not load the GGUF model or its projector"),
        Error::Inference => failure("Local generation failed"),
    }
}
struct Cancel(Arc<AtomicBool>);
impl Drop for Cancel {
    fn drop(&mut self) {
        self.0.store(true, Ordering::Relaxed);
    }
}
impl Store {
    pub(crate) fn new(root: PathBuf) -> Self {
        Self {
            root,
            loaded: Mutex::default(),
        }
    }
    pub(crate) fn list(&self) -> Result<Value, ApiError> {
        let entries = match fs::read_dir(&self.root) {
            Ok(entries) => entries,
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => return Ok(json!({"models":[]})),
            Err(_) => return Err(failure("Cannot read the generation catalog")),
        };
        let mut models = Vec::new();
        for entry in entries.flatten() {
            let Ok(id) = entry.file_name().into_string() else {
                continue;
            };
            if valid_id(&id) && entry.path().join("model.gguf").is_file() {
                models
                    .push(json!({"id":id,"projector":entry.path().join("mmproj.gguf").is_file()}));
            }
        }
        models.sort_by(|a, b| a["id"].as_str().cmp(&b["id"].as_str()));
        Ok(json!({"models":models}))
    }
    pub(crate) fn sweep(&self, now: Instant, settings: &ModelIdle) {
        if let Ok(mut slot) = self.loaded.try_lock()
            && slot.as_ref().is_some_and(|m| {
                resident::expired(now, m.used, settings.for_model(&m.id), pressure::now())
            })
        {
            *slot = None;
        }
    }
    pub(crate) async fn run(self: Arc<Self>, input: LocalGeneration) -> Result<Value, ApiError> {
        let cancel = Cancel(Arc::default());
        let flag = cancel.0.clone();
        tokio::task::spawn_blocking(move || self.generate(input, &flag))
            .await
            .map_err(|_| failure("Generation worker failed"))?
    }
    fn generate(&self, input: LocalGeneration, cancel: &AtomicBool) -> Result<Value, ApiError> {
        let id = input.model;
        if !valid_id(&id) {
            return Err(invalid());
        }
        let dir = self.root.join(&id);
        let path = dir.join("model.gguf");
        let projector = dir.join("mmproj.gguf");
        let media = !input.media.is_empty();
        check_files(&path, &projector, media)?;
        let mut slot = self
            .loaded
            .lock()
            .map_err(|_| failure("Generation worker unavailable"))?;
        if cancel.load(Ordering::Relaxed) {
            return Err(failure("Generation cancelled"));
        }
        if !slot
            .as_ref()
            .is_some_and(|m| m.id == id && (!media || m.projector))
        {
            *slot = None;
            let size = |p: &PathBuf| fs::metadata(p).map_or(0, |m| m.len());
            let bytes = size(&path).saturating_add(if media { size(&projector) } else { 0 });
            if pressure::would_press(bytes) {
                return Err(failure("Not enough memory to load this model"));
            }
            let lib = liquid::library_dir().map_err(|_| native(Error::Library))?;
            let model = Generator::open(&lib, &path, media.then_some(projector.as_path()))
                .map_err(native)?;
            *slot = Some(Loaded {
                id,
                model,
                used: Instant::now(),
                projector: media,
            });
        }
        let loaded = slot
            .as_mut()
            .ok_or_else(|| failure("Generation model unavailable"))?;
        let answer = loaded
            .model
            .generate(
                Prompt {
                    text: &input.prompt,
                    media: &input.media,
                    audio: input.audio,
                    raw: dir.join("raw").is_file(),
                    max_tokens: input.max_tokens,
                    temperature: input.temperature,
                },
                cancel,
            )
            .map_err(native)?;
        loaded.used = Instant::now();
        Ok(
            json!({"text":answer.text,"prompt_tokens":answer.prompt_tokens,"generated_tokens":answer.generated_tokens}),
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{assets::Scratch, nonce};
    fn input(id: &str) -> LocalGeneration {
        LocalGeneration {
            model: id.to_owned(),
            prompt: "Rewrite: The experiment took three days.\n\n### Rewritten:\n\n".to_owned(),
            media: vec![],
            audio: false,
            max_tokens: 16,
            temperature: 0.0,
        }
    }
    #[test]
    fn lists_only_installed_models_and_rejects_paths_and_missing_projectors() {
        let root = Scratch(std::env::temp_dir().join(nonce().unwrap()));
        let store = Store::new(root.0.clone());
        assert_eq!(store.list().unwrap(), json!({"models":[]}));
        for id in ["b", "a", "bad.name", "empty"] {
            let dir = root.0.join(id);
            fs::create_dir_all(&dir).unwrap();
            if id != "empty" {
                fs::write(dir.join("model.gguf"), []).unwrap();
            }
        }
        fs::write(root.0.join("a/mmproj.gguf"), []).unwrap();
        assert_eq!(
            store.list().unwrap(),
            json!({"models":[{"id":"a","projector":true},{"id":"b","projector":false}]})
        );
        let flag = AtomicBool::default();
        assert!(store.generate(input("../b"), &flag).is_err());
        let mut work = input("b");
        work.media.push(vec![1]);
        assert!(store.generate(work, &flag).is_err());
        assert!(store.loaded.lock().unwrap().is_none());
    }
    #[test]
    #[ignore = "requires VIS_TEST_GENERATION_DIR with a local test/model.gguf and matching llama libraries"]
    fn local_gguf_generates_twice_without_context_leak() {
        let store = Store::new(crate::env_path("VIS_TEST_GENERATION_DIR").unwrap());
        let flag = AtomicBool::default();
        let first = store.generate(input("test"), &flag).unwrap();
        assert!(!first["text"].as_str().unwrap().is_empty());
        assert!((1..=16).contains(&first["generated_tokens"].as_u64().unwrap()));
        assert_eq!(first, store.generate(input("test"), &flag).unwrap());
    }
}
