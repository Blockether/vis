//! Inspect the browser's real standing prompt without using a model or runtime.

use crate::SqliteStore;
use futures_util::lock::Mutex;
use js_sys::{Array, Function, Promise, Uint8Array};
use serde_json::{Value, json};
use std::{rc::Rc, sync::Arc};
use vis_core::{
    ApiError,
    services::PromptOptions,
    store::{SessionFacts, Store},
};
use vis_engine::{
    context::{self, Fields},
    prompt,
    tokenizer::{CATEGORY_LIMIT, O200k, VOCABULARY_LIMIT},
};
use vis_model::TokenizerLoader;
use vis_providers::{canonical::Route, ports::TokenizerPort};
use wasm_bindgen::{JsCast, JsValue};
use wasm_bindgen_futures::JsFuture;

pub(crate) struct Inspector {
    store: SqliteStore,
    route: Route,
    tokenizer: TokenizerLoader,
}

impl Inspector {
    pub(crate) fn new(store: SqliteStore, route: Route, tokenizer: TokenizerLoader) -> Self {
        Self {
            store,
            route,
            tokenizer,
        }
    }

    pub(crate) async fn inspect(
        &self,
        id: String,
        opts: PromptOptions,
        configured: Option<&super::runtime::Config>,
    ) -> Result<Option<Value>, ApiError> {
        let Some(facts) = self.store.session_get(id.clone()).await? else {
            return Ok(None);
        };
        let own = &facts.session.runtime_id;
        let requested = opts
            .runtime
            .as_deref()
            .filter(|s| !s.is_empty())
            .unwrap_or(own);
        let installed = configured.filter(|c| c.open.is_some());
        let Some(runtime) = installed.filter(|c| c.language.as_deref() == Some(requested)) else {
            let message = format!("Session runtime is not available: {requested}");
            return Err(ApiError::new(400, "runtime-unavailable", &message).public(message));
        };
        if own == requested {
            let pin = facts.session.runtime_artifact_digest.as_deref();
            if !runtime.applies_to(own, pin) {
                return Err(pin
                    .map_or_else(crate::virtual_workspace::runtime_unavailable, |pin| {
                        crate::virtual_workspace::runtime_pin_unavailable(own, pin)
                    }));
            }
        }
        let interactive = opts.interactive.unwrap_or(facts.session.channel != "cli");
        let audience = prompt::inspect_audience(opts.audience.as_deref().filter(|s| !s.is_empty()))
            .map_err(api_error)?;
        let runtime = runtime.prompt_runtime(requested);
        let session = session_fields(&self.store, Some(&facts), &id, None, &self.route).await;
        let rules = vis_engine::goal::inspected_prompt(
            facts.session.channel != "cli",
            facts.session.goal.as_ref(),
        );
        let sections = sections(&session, &runtime, audience, interactive, rules);
        let tokenizer = (self.tokenizer)().await.ok_or_else(unavailable)?;
        prompt::inspect_sections(
            &sections,
            &runtime,
            std::iter::once(requested),
            audience,
            interactive,
            &*tokenizer,
        )
        .map(Some)
        .map_err(api_error)
    }
}

fn unavailable() -> ApiError {
    let message = "The prompt tokenizer is not available.";
    ApiError::new(503, "tokenizer-unavailable", message).public(message)
}

fn api_error(error: prompt::PromptError) -> ApiError {
    if error.code == "tokenizer-unavailable" {
        return unavailable();
    }
    ApiError::new(400, error.code, &error.message).public(error.message)
}

pub(crate) fn tokenizer_loader(assets: Function) -> TokenizerLoader {
    let cache = Rc::new(Mutex::new(None::<Arc<O200k>>));
    Rc::new(move || {
        let assets = assets.clone();
        let cache = cache.clone();
        Box::pin(async move {
            let mut slot = cache.lock().await;
            if slot.is_none() {
                *slot = Some(Arc::new(load(&assets).await?));
            }
            slot.clone()
                .map(|t| t as Arc<dyn TokenizerPort + Send + Sync>)
        })
    })
}

async fn load(load: &Function) -> Option<O200k> {
    let pending = load.call0(&JsValue::UNDEFINED).ok()?;
    let assets: Array = JsFuture::from(Promise::resolve(&pending))
        .await
        .ok()?
        .dyn_into()
        .ok()?;
    if assets.length() != 2 {
        return None;
    }
    let vocabulary: Uint8Array = assets.get(0).dyn_into().ok()?;
    let categories: Uint8Array = assets.get(1).dyn_into().ok()?;
    if vocabulary.length() as usize > VOCABULARY_LIMIT
        || categories.length() as usize > CATEGORY_LIMIT
    {
        return None;
    }
    O200k::from_bytes(&vocabulary.to_vec(), &categories.to_vec())
}

pub(super) fn sections(
    session: &Fields,
    runtime: &prompt::Runtime,
    audience: prompt::Audience,
    interactive: bool,
    caller: Option<&str>,
) -> Vec<prompt::Section> {
    let mut standing = context::standing_context(session);
    standing.shift_remove("runtime_id");
    prompt::assemble(
        &prompt::PromptInput {
            overrides: prompt::Overrides {
                caller: caller.map(str::to_owned),
                ..Default::default()
            },
            standing_context: context::format_snapshot(&standing, runtime.snapshot_format()),
            ..Default::default()
        },
        runtime,
        audience,
        interactive,
    )
}

pub(super) async fn session_fields(
    store: &SqliteStore,
    facts: Option<&SessionFacts>,
    sid: &str,
    position: Option<u64>,
    route: &Route,
) -> Fields {
    let mut fields = store
        .session_context(sid.to_owned())
        .await
        .ok()
        .flatten()
        .and_then(|value| match value {
            Value::Object(map) => Some(map),
            _ => None,
        })
        .unwrap_or_default();
    fields.insert("session_id".into(), json!(sid));
    if let Some(position) = position {
        fields.insert("session_turn".into(), json!(position));
    }
    fields.insert("session_routing".into(), json!(route));
    let mut session = context::session_view(&fields);
    if let Some(facts) = facts {
        session.insert("runtime_id".into(), json!(facts.session.runtime_id));
    }
    session
}
