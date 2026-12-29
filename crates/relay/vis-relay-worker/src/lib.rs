//! Cloudflare supplies streams, fetch and rate limits through request-scoped callbacks.
#![cfg_attr(
    not(test),
    deny(
        clippy::unwrap_used,
        clippy::expect_used,
        clippy::panic,
        clippy::unreachable,
        clippy::string_slice
    )
)]

use js_sys::{Function, Promise, Uint8Array};
use serde::Serialize;
use vis_relay_core::{Body, Host, Limit, Post, Relay, TooLarge, Unavailable};
use wasm_bindgen::prelude::*;
use wasm_bindgen_futures::JsFuture;

struct Bindings {
    read: Function,
    allow: Function,
    post: Function,
    delay: Function,
}
async fn call(f: &Function, arg: JsValue) -> Result<JsValue, Unavailable> {
    let result = f
        .call1(&JsValue::UNDEFINED, &arg)
        .map_err(|_| Unavailable)?;
    JsFuture::from(Promise::resolve(&result))
        .await
        .map_err(|_| Unavailable)
}
impl Host for Bindings {
    async fn read(&mut self, limit: usize) -> Result<Vec<u8>, TooLarge> {
        let value = call(
            &self.read,
            JsValue::from(u32::try_from(limit).map_err(|_| TooLarge)?),
        )
        .await
        .map_err(|_| TooLarge)?;
        let bytes = value.dyn_into::<Uint8Array>().map_err(|_| TooLarge)?;
        if usize::try_from(bytes.length()).map_err(|_| TooLarge)? > limit {
            return Err(TooLarge);
        }
        Ok(bytes.to_vec())
    }
    async fn allow(&self, limit: Limit, key: String) -> Result<bool, Unavailable> {
        let input = serde_json::to_string(&(limit, key)).map_err(|_| Unavailable)?;
        call(&self.allow, input.into())
            .await?
            .as_bool()
            .ok_or(Unavailable)
    }
    async fn post(&self, request: Post) -> Result<(u16, String), Unavailable> {
        let input = serde_json::to_string(&request).map_err(|_| Unavailable)?;
        let value = call(&self.post, input.into())
            .await?
            .as_string()
            .ok_or(Unavailable)?;
        serde_json::from_str(&value).map_err(|_| Unavailable)
    }
    async fn delay(&self, ms: u32) {
        let _result = call(&self.delay, ms.into()).await;
    }
}

/// An answer as the JavaScript side reads it.
#[derive(Serialize)]
struct Answer<'a> {
    status: u16,
    headers: Vec<(&'static str, &'static str)>,
    body: &'a Body,
}

#[wasm_bindgen]
#[derive(Default, Debug)]
pub struct Worker(Relay);
#[wasm_bindgen]
impl Worker {
    #[wasm_bindgen(constructor)]
    pub fn new() -> Self {
        Self::default()
    }
    pub async fn handle(
        &self,
        input: String,
        read: Function,
        allow: Function,
        post: Function,
        delay: Function,
    ) -> Result<String, JsValue> {
        let (req, env) = serde_json::from_str(&input).map_err(|_| JsValue::NULL)?;
        let mut host = Bindings {
            read,
            allow,
            post,
            delay,
        };
        let reply = self.0.handle(req, &env, &mut host).await;
        let answer = Answer {
            status: reply.status,
            headers: reply
                .headers()
                .into_iter()
                .map(|(header, value)| (header.name(), value))
                .collect(),
            body: &reply.body,
        };
        serde_json::to_string(&answer).map_err(|_| JsValue::NULL)
    }
}
