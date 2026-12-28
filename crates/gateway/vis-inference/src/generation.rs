//! Keep a single model resident across backends. Reject excess work before
//! scheduling it on the blocking pool, including when a caller disconnects.
mod mlx;
mod registry;

use self::registry::Bundle;
use crate::{ModelIdle, failure, pressure, resident};
use std::{
    path::PathBuf,
    sync::{
        Arc, Mutex,
        atomic::{AtomicBool, Ordering},
    },
    time::Instant,
};
use tokio::sync::Semaphore;
use vis_contract::generation::{Generation, GenerationBackendId as Backend, GenerationModels};
use vis_gateway_core::{ApiError, ports::LocalGeneration};
use vis_inference_c::d1::{
    Error,
    generate::{Generator, Prompt},
};

#[derive(Debug)]
enum Engine {
    Llama(Generator),
    Mlx(mlx::Worker),
}
#[derive(Debug)]
struct Loaded {
    id: String,
    bundle: Bundle,
    engine: Engine,
    used: Instant,
    media: bool,
}
#[derive(Debug)]
pub(crate) struct Store {
    root: PathBuf,
    loaded: Mutex<Option<Loaded>>,
    slots: Arc<Semaphore>,
    probes: Arc<Semaphore>,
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
        Error::Library => failure(registry::LLAMA_MISSING),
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

impl Bundle {
    fn validate(&self, media: bool) -> Result<(), ApiError> {
        if !media {
            return Ok(());
        }
        match self.backend {
            Backend::Mlx => Err(ApiError::new(
                422,
                "invalid-request",
                "MLX accepts text only",
            )),
            Backend::LlamaCpp if !self.projector => Err(ApiError::new(
                409,
                "engine-unavailable",
                "This model needs a media projector",
            )),
            Backend::LlamaCpp => Ok(()),
        }
    }
    fn prepare(&self, media: bool) -> Result<(), ApiError> {
        match self.backend {
            Backend::LlamaCpp => {
                let caps = registry::llama()?;
                if media && !caps.media {
                    return Err(failure("Media needs matching libmtmd"));
                }
            }
            Backend::Mlx => {
                mlx::probe().map_err(failure)?;
            }
        }
        Ok(())
    }
    fn load(&self, media: bool) -> Result<Engine, ApiError> {
        if pressure::would_press(self.bytes(media)) {
            return Err(failure("Not enough memory to load this model"));
        }
        match self.backend {
            Backend::LlamaCpp => Generator::open(
                &registry::library()?,
                &self.dir.join("model.gguf"),
                media.then(|| self.dir.join("mmproj.gguf")).as_deref(),
            )
            .map(Engine::Llama)
            .map_err(native),
            Backend::Mlx => mlx::Worker::open(&self.dir)
                .map(Engine::Mlx)
                .map_err(failure),
        }
    }
}
impl Loaded {
    fn generate(
        &mut self,
        input: &LocalGeneration,
        cancel: &AtomicBool,
    ) -> Result<Generation, ApiError> {
        let raw = self.bundle.dir.join("raw").is_file();
        match &mut self.engine {
            Engine::Mlx(worker) => worker.generate(input, raw, cancel).map_err(failure),
            Engine::Llama(model) => {
                let answer = model
                    .generate(
                        Prompt {
                            text: &input.prompt,
                            media: &input.media,
                            audio: input.audio,
                            raw,
                            max_tokens: input.max_tokens,
                            temperature: input.temperature,
                        },
                        cancel,
                    )
                    .map_err(native)?;
                let count = |n| u64::try_from(n).map_err(|_| native(Error::Inference));
                Ok(Generation {
                    text: answer.text,
                    prompt_tokens: count(answer.prompt_tokens)?,
                    generated_tokens: count(answer.generated_tokens)?,
                })
            }
        }
    }
}
fn active(cancel: &AtomicBool) -> Result<(), ApiError> {
    if cancel.load(Ordering::Relaxed) {
        return Err(failure("Generation cancelled"));
    }
    Ok(())
}
impl Store {
    pub(crate) fn new(root: PathBuf) -> Self {
        Self {
            root,
            loaded: Mutex::default(),
            slots: Arc::new(Semaphore::new(2)),
            probes: Arc::new(Semaphore::new(1)),
        }
    }
    pub(crate) async fn list(self: Arc<Self>) -> Result<GenerationModels, ApiError> {
        let permit = self
            .probes
            .clone()
            .try_acquire_owned()
            .map_err(|_| failure("Generation catalog busy"))?;
        tokio::task::spawn_blocking(move || {
            let _permit = permit;
            registry::list(&self.root)
        })
        .await
        .map_err(|_| failure("Generation catalog worker failed"))?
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

    pub(crate) async fn run(
        self: Arc<Self>,
        input: LocalGeneration,
    ) -> Result<Generation, ApiError> {
        let permit = self
            .slots
            .clone()
            .try_acquire_owned()
            .map_err(|_| failure("Generation queue full"))?;
        let cancel = Cancel(Arc::default());
        let flag = cancel.0.clone();
        tokio::task::spawn_blocking(move || {
            let _permit = permit;
            self.generate(&input, &flag)
        })
        .await
        .map_err(|_| failure("Generation worker failed"))?
    }
    fn generate(
        &self,
        input: &LocalGeneration,
        cancel: &AtomicBool,
    ) -> Result<Generation, ApiError> {
        if !valid_id(&input.model) {
            return Err(invalid());
        }
        let mut slot = self
            .loaded
            .lock()
            .map_err(|_| failure("Generation worker unavailable"))?;
        active(cancel)?;
        let media = !input.media.is_empty();
        let bundle = Bundle::inspect(self.root.join(&input.model))?
            .ok_or_else(|| ApiError::new(404, "not-found", "Generation model not installed"))?;
        bundle.validate(media)?;
        if !slot
            .as_ref()
            .is_some_and(|m| m.bundle == bundle && (!media || m.media))
        {
            // A request for an unavailable backend must not evict a working model.
            bundle.prepare(media)?;
            active(cancel)?;
            *slot = None;
            let engine = bundle.load(media)?;
            *slot = Some(Loaded {
                id: input.model.clone(),
                bundle,
                engine,
                used: Instant::now(),
                media,
            });
        }
        active(cancel)?;
        let loaded = slot
            .as_mut()
            .ok_or_else(|| failure("Generation model unavailable"))?;
        let answer = loaded.generate(input, cancel);
        loaded.used = Instant::now();
        // A failed helper may have exited or left an unread reply on its socket.
        if answer.is_err() && matches!(loaded.engine, Engine::Mlx(_)) {
            *slot = None;
        }
        answer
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
    fn rejects_paths_and_incompatible_media_before_opening_a_backend() {
        let root = Scratch(std::env::temp_dir().join(nonce().unwrap()));
        let store = Store::new(root.0.clone());
        let dir = root.0.join("test");
        std::fs::create_dir_all(&dir).unwrap();
        let flag = AtomicBool::default();
        let status = |work: &LocalGeneration| store.generate(work, &flag).unwrap_err().status;
        assert_eq!(status(&input("../test")), 400);
        let mut work = input("test");
        work.media.push(vec![1]);
        assert_eq!(status(&work), 404);
        std::fs::write(dir.join("model.gguf"), []).unwrap();
        assert_eq!(status(&work), 409);
        std::fs::remove_file(dir.join("model.gguf")).unwrap();
        for name in [
            "config.json",
            "tokenizer.json",
            "tokenizer_config.json",
            "model.safetensors",
        ] {
            std::fs::write(dir.join(name), []).unwrap();
        }
        assert_eq!(status(&work), 422);
        assert!(store.loaded.lock().unwrap().is_none());
    }
    #[test]
    fn excess_and_cancelled_work_never_starts_inference() {
        let store = Arc::new(Store::new(PathBuf::new()));
        let _permits = store.slots.try_acquire_many(2).unwrap();
        let error = tokio::runtime::Builder::new_current_thread()
            .build()
            .unwrap()
            .block_on(store.clone().run(input("test")))
            .unwrap_err();
        assert_eq!(error.status, 503);
        let flag = Arc::new(AtomicBool::default());
        drop(Cancel(flag.clone()));
        assert_eq!(
            store.generate(&input("test"), &flag).unwrap_err().status,
            503
        );
    }
    #[test]
    #[ignore = "requires VIS_TEST_GENERATION_DIR with a test bundle and its backend"]
    fn local_model_generates_twice_without_context_leak() {
        let store = Store::new(crate::env_path("VIS_TEST_GENERATION_DIR").unwrap());
        let flag = AtomicBool::default();
        let catalog = registry::list(&store.root).unwrap();
        assert!(
            catalog
                .models
                .iter()
                .any(|row| row.id == "test" && row.available),
            "{catalog:?}"
        );
        let first = store.generate(&input("test"), &flag).unwrap();
        assert!(!first.text.is_empty());
        assert!((1..=16).contains(&first.generated_tokens));
        assert_eq!(first, store.generate(&input("test"), &flag).unwrap());
    }
}
