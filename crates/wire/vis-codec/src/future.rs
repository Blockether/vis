//! The one boxed future type of the gateway.

use std::{future::Future, pin::Pin};

/// A future that any thread of the runtime can continue.
pub type BoxFuture<'a, T> = Pin<Box<dyn Future<Output = T> + Send + 'a>>;
