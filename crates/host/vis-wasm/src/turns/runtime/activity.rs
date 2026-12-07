//! One Activity row of the active worker block.

use serde_json::{Value, json};
use std::{cell::RefCell, rc::Rc};
use vis_engine::driver::{Invocation, Run};
use vis_guest::runtime::{Fault, services::activity_presentation};

pub(super) struct Scope {
    run: Run,
    iteration: u64,
    index: usize,
    call: String,
    operation: String,
    presentation: RefCell<Option<Value>>,
}

impl Scope {
    pub(super) fn new(call: &Invocation) -> Rc<Self> {
        Rc::new(Self {
            run: call.run.clone(),
            iteration: call.iteration,
            index: call.index,
            call: call.call.id.clone(),
            operation: call.call.name.clone(),
            presentation: RefCell::default(),
        })
    }

    pub(super) fn matches(&self, run: &Run, iteration: u64, index: usize) -> bool {
        self.run == *run && self.iteration == iteration && self.index == index
    }

    pub(super) fn picture(&self, state: &str) -> Option<Value> {
        let value = self.presentation.borrow();
        let presentation = value.as_ref()?;
        let mut counts = json!({"running":0,"succeeded":0,"failed":0,"cancelled":0});
        *counts.get_mut(state)? = json!(1);
        Some(
            json!({"state":state,"counts":counts,"rows":[{"id":self.call,"sequence":1,
            "operation":self.operation,"presenter":"generic","signal":"generic","state":state,
            "summary":"","resources":[],"evidence":[],"presentation":presentation}]}),
        )
    }

    pub(super) async fn publish(
        &self,
        gw: &vis_core::Gateway,
        presentation: Value,
    ) -> Result<Value, Fault> {
        if !activity_presentation(&presentation) || presentation.to_string().len() > 64 * 1024 {
            return Ok(json!(false));
        }
        self.presentation.replace(Some(presentation));
        let picture = self
            .picture("running")
            .ok_or_else(super::host_unavailable)?;
        let fields = vis_events::Fields::from_iter([
            ("turn_id".into(), json!(self.run.turn_id)),
            ("iteration".into(), json!(self.iteration)),
            ("form_index".into(), json!(self.index)),
            ("activity".into(), picture),
        ]);
        gw.services()
            .events
            .publish_view(
                Some(&self.run.session_id),
                vis_events::Kind::BlockActivity,
                gw.ports().clock.wall_ms(),
                fields,
                true,
            )
            .await
            .map_err(super::api_fault)?;
        Ok(json!(true))
    }
}
