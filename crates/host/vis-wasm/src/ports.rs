use js_sys::{Date, Function, Promise};
use vis_core::ports::{Clock, LocalBoxFuture, Random, Spawner};
use wasm_bindgen::prelude::*;
use wasm_bindgen_futures::{JsFuture, spawn_local};

#[wasm_bindgen]
extern "C" {
    #[wasm_bindgen(js_namespace = performance, js_name = now)]
    fn monotonic_now() -> f64;
    #[wasm_bindgen(js_name = setTimeout)]
    fn set_timeout(callback: &Function, delay: i32) -> i32;
    #[wasm_bindgen(js_name = clearTimeout)]
    fn clear_timeout(timer: i32);
    #[wasm_bindgen(catch, js_namespace = crypto, js_name = getRandomValues)]
    fn random_bytes(bytes: &mut [u8]) -> Result<(), JsValue>;
}

struct Timer(i32);

impl Drop for Timer {
    fn drop(&mut self) {
        clear_timeout(self.0);
    }
}

pub(crate) struct BrowserClock;

impl Clock for BrowserClock {
    fn wall_ms(&self) -> u64 {
        Date::now() as u64
    }

    fn monotonic_ms(&self) -> u64 {
        monotonic_now() as u64
    }

    fn sleep(&self, mut ms: u64) -> LocalBoxFuture<'_, ()> {
        Box::pin(async move {
            loop {
                let delay = ms.min(i32::MAX as u64) as i32;
                let mut timer = None;
                let promise = Promise::new(&mut |resolve, _| {
                    timer = Some(Timer(set_timeout(&resolve, delay)));
                });
                let _ = JsFuture::from(promise).await;
                drop(timer);
                ms -= delay as u64;
                if ms == 0 {
                    break;
                }
            }
        })
    }
}

pub(crate) struct BrowserRandom;

impl Random for BrowserRandom {
    fn fill(&self, bytes: &mut [u8]) -> bool {
        bytes
            .chunks_mut(65_536)
            .all(|chunk| random_bytes(chunk).is_ok())
    }
}

pub(crate) struct BrowserSpawner;

impl Spawner for BrowserSpawner {
    fn spawn(&self, work: LocalBoxFuture<'static, ()>) {
        spawn_local(work);
    }
}
