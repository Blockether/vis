//! Host callbacks admitted by the package peer.

use crate::worker::HostResult;
use serde_json::Value;
use vis_codec::signal::{Signal, Wait, WeakSignal};
use vis_contract::worker::Namespace;
use vis_contract::{
    services::{self, Answer, Refused, SessionCall},
    worker::{CallId, FrameId, HostService},
};

/// Tells the host that the guest no longer waits for its callback.
#[derive(Clone, Debug, Default)]
pub struct CallbackCancel(Signal);

impl CallbackCancel {
    pub(crate) fn new() -> Self {
        Self::default()
    }

    pub fn is_cancelled(&self) -> bool {
        self.0.is_set()
    }

    /// Ends when the call is cancelled or gone.
    pub fn cancelled(&self) -> Wait {
        self.0.wait()
    }

    /// The signal behind this flag, for a wait on more than one.
    pub fn signal(&self) -> Signal {
        self.0.clone()
    }

    /// A registration can see that the call ended without keeping it alive.
    pub fn downgrade(&self) -> WeakSignal {
        self.0.downgrade()
    }

    /// Wake or fence work dispatched by a host-owned callback lease.
    pub fn cancel(&self) {
        self.0.set();
    }
}

/// A callback of an extension worker, admitted for its active call.
/// The namespace comes from the connection, not the guest arguments.
#[derive(Debug)]
pub struct HostRequest {
    pub caller: Namespace,
    pub active_block: CallId,
    pub id: FrameId,
    pub service: HostService,
    pub payload: Value,
}

/// A call of a service, admitted for the active block of a session.
/// The namespace comes from the connection, not the guest arguments.
#[derive(Debug)]
pub struct SessionRequest {
    pub caller: Namespace,
    pub active_block: CallId,
    pub id: FrameId,
    /// A refused call also reaches the host: it shows the call that failed.
    pub call: Result<SessionCall, Refused>,
}

#[derive(Clone, Copy, Debug)]
pub struct HostFailure;

pub trait HostCalls: Send + Sync + 'static {
    /// Whether an extension worker can use this service.
    /// Binding an export does not grant use of a host service.
    fn allows_extension_service(&self, _service: HostService) -> bool {
        false
    }

    /// Release streams of an extension call or of the connection. Implementations
    /// must enqueue cleanup without waiting for the host loop.
    fn close_extension_signals(&self, _call: Option<&CallId>) {}

    /// Release resources owned by one call, or all calls on a closed peer.
    /// Do not wait for cleanup here.
    fn close_extension_call(&self, _call: Option<&CallId>) {}

    /// Cancel private form receipts without waiting for the host loop.
    fn close_extension_inputs(&self, _call: Option<&CallId>) {}

    /// Release resources of a closed shared lane. A host that can bind another lane
    /// with the same authority may keep its service endpoints open.
    fn close_extension_lane(&self) {
        self.close_extension_signals(None);
        self.close_extension_call(None);
        self.close_extension_inputs(None);
    }

    /// Masked inputs may not appear in an extension reply or fault.
    fn extension_reply_is_masked(&self, _call: &CallId, _value: &Value) -> bool {
        false
    }

    /// A callback may call back into the same peer. An interrupt makes the
    /// cancellation flag true and discards a late result. Handlers should
    /// cancel their own work when they see the flag.
    fn call(
        &self,
        request: HostRequest,
        cancel: CallbackCancel,
    ) -> std::result::Result<HostResult, HostFailure>;
}

/// The native tools of one session.
pub trait SessionCalls: Send + Sync + 'static {
    /// The outer error says that the host did not run the call. An interrupt makes the
    /// cancellation flag true and discards a late result.
    ///
    /// # Errors
    /// The host does not serve this caller, or the call ended without an answer.
    fn call(
        &self,
        request: SessionRequest,
        cancel: CallbackCancel,
    ) -> Result<Result<Answer, services::Error>, HostFailure>;
}
