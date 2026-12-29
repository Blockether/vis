//! The port of an extension worker. `vis_contract::worker` has its frames.

use serde_json::Value;
use vis_codec::future::BoxFuture;
use vis_contract::{
    package::{Descriptor, Role},
    runtime::{Eval, Evaluation},
    worker::{Bind, Bound, Call, CallId, Capabilities, Fault, Hello, Operation},
};

pub type RuntimeFuture<'a, T> = BoxFuture<'a, Result<T, Fault>>;

/// The host selects an installed runtime by descriptor. The engine does not
/// choose an adapter by language.
pub trait Runtime: Send + Sync {
    fn start(
        &self,
        descriptor: Descriptor,
        role: Role,
    ) -> RuntimeFuture<'_, Box<dyn RuntimeWorker>>;
}

pub trait RuntimeWorker: Send + Sync {
    /// Revoke this worker and start its shutdown without blocking the host.
    /// Shutdown must proceed even if the caller drops all worker requests.
    fn abort(&self);

    fn request(&self, op: Operation) -> RuntimeFuture<'_, Value>;

    /// Whether this generation can still own callbacks.
    fn is_active(&self) -> bool {
        true
    }

    /// Identity of the OS process behind this worker. Lanes of one shared
    /// process give the same key.
    fn process_key(&self) -> usize {
        std::ptr::from_ref(self).cast::<()>().addr()
    }

    fn is_busy(&self) -> bool {
        false
    }

    fn hello(&self, hello: Hello) -> RuntimeFuture<'_, Capabilities> {
        decode(self.request(Operation::Hello(hello)))
    }
    fn bind(&self, bind: Bind) -> RuntimeFuture<'_, Bound> {
        decode(self.request(Operation::Bind(bind)))
    }
    /// Return the admitted source if the session peer repaired it before execution.
    fn eval_with_repair(&self, _eval: Eval) -> RuntimeFuture<'_, (Evaluation, Option<String>)> {
        Box::pin(async {
            Err(Fault {
                code: "unsupported".into(),
                message: "This runtime worker does not evaluate session blocks.".into(),
                data: None,
            })
        })
    }
    fn call(&self, call: Call) -> RuntimeFuture<'_, Value> {
        self.request(Operation::Call(call))
    }

    /// Call a callback with a deadline selected by the host, not the worker.
    fn timed_call(&self, call: Call, _timeout_ms: u64) -> RuntimeFuture<'_, Value> {
        self.call(call)
    }

    /// Run a call from another extension call. A parent on this peer must be
    /// suspended in a host service. The parent ID comes from the host, not the guest.
    fn nested_call(&self, call: Call, parent: Option<CallId>) -> RuntimeFuture<'_, Value> {
        if parent.is_none() {
            return self.call(call);
        }
        Box::pin(async {
            Err(Fault {
                code: "unsupported".into(),
                message: "This runtime worker does not support nested calls.".into(),
                data: None,
            })
        })
    }
    fn cancel(&self, call: CallId) -> RuntimeFuture<'_, Value> {
        self.request(Operation::Cancel {
            call,
            package: None,
        })
    }
    fn stop(&self) -> RuntimeFuture<'_, Value> {
        self.request(Operation::Stop {})
    }
}

fn decode<T: serde::de::DeserializeOwned>(
    result: RuntimeFuture<'_, Value>,
) -> RuntimeFuture<'_, T> {
    Box::pin(async move {
        serde_json::from_value(result.await?).map_err(|_| Fault {
            code: "invalid_reply".into(),
            message: "The runtime sent an invalid reply.".into(),
            data: None,
        })
    })
}
