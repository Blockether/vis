use crate::pump::{Pump, Source};
use js_sys::{Promise, Uint8Array};
use std::{cell::RefCell, future::poll_fn, rc::Rc};
use wasm_bindgen::prelude::*;
use wasm_bindgen_futures::future_to_promise;

/// One pull at a time. Dropping this handle also cancels a pending pull.
#[wasm_bindgen]
pub struct BrowserStream(Rc<RefCell<Pump>>);

impl std::fmt::Debug for BrowserStream {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("BrowserStream { .. }")
    }
}

impl BrowserStream {
    pub(crate) fn new(source: Source) -> Self {
        Self(Rc::new(RefCell::new(Pump::new(source))))
    }
}

#[wasm_bindgen]
impl BrowserStream {
    /// Resolves to a copied Uint8Array, or undefined at end of stream.
    #[wasm_bindgen(unchecked_return_type = "Promise<Uint8Array | undefined>")]
    pub fn next_chunk(&self) -> Promise {
        if !self.0.borrow_mut().begin() {
            return Promise::reject(&JsError::new("A browser body pull is active.").into());
        }
        let shared = Rc::clone(&self.0);
        future_to_promise(poll_fn(move |cx| {
            shared
                .borrow_mut()
                .poll(cx, |bytes| Uint8Array::from(bytes))
                .map(|chunk| Ok(chunk.map_or(JsValue::UNDEFINED, Into::into)))
        }))
    }

    pub fn cancel(&self) {
        self.0.take().wake_waiter();
    }
}

impl Drop for BrowserStream {
    fn drop(&mut self) {
        self.cancel();
    }
}
