//! Inline Views of a leased session worker.

use super::field;
use serde_json::Value;
use std::rc::{Rc, Weak};
use vis_core::{Gateway, views::WorkerViews};
use vis_guest::runtime::Fault;

pub(super) struct Lease {
    _identity: Rc<()>,
    owner: WorkerViews,
    gateway: Weak<Gateway>,
    sid: String,
}

impl Lease {
    pub(super) fn new(gateway: Weak<Gateway>, sid: String) -> Rc<Self> {
        let identity = Rc::new(());
        Rc::new(Self {
            owner: WorkerViews::new(&identity, false),
            _identity: identity,
            gateway,
            sid,
        })
    }

    pub(super) async fn call(&self, mut body: Value) -> Result<Value, Fault> {
        match field(&body, "op").as_str() {
            Some("open") if field(field(&body, "view"), "placement") == "inline" => (),
            Some("state" | "patch" | "close") => (),
            _ => return Err(super::host_unavailable()),
        }
        if let Some(fields) = body.as_object_mut() {
            fields.remove("session_id");
        }
        let gw = self.gateway.upgrade().ok_or_else(super::host_unavailable)?;
        self.owner
            .live(&gw, &self.sid, "browser-session/inline", body)
            .await
            .map(|(value, _)| value)
            .map_err(super::api_fault)
    }
}

impl Drop for Lease {
    fn drop(&mut self) {
        let Some(gw) = self.gateway.upgrade() else {
            return;
        };
        let owner = WorkerViews::new(&self._identity, false);
        let sid = self.sid.clone();
        wasm_bindgen_futures::spawn_local(async move {
            let _ = owner.close_inline(&gw, &sid).await;
        });
    }
}
