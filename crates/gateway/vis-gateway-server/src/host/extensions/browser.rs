//! One serial engine queue per explicitly started session. The last sender owns shutdown.
use std::{path::PathBuf, sync::Arc, time::Duration};
use tokio::sync::{mpsc, oneshot};
use vis_contract::extensions::{BrowserEngine, ClientCall, ClientCallResult};
use vis_gateway_core::{ApiError, extensions::client::Browser, services::ApiFuture};

enum Request {
    Shutdown(oneshot::Sender<()>),
    Execute {
        call: ClientCall,
        reply: oneshot::Sender<ClientCallResult>,
    },
}

struct Session(mpsc::Sender<Request>);

fn unavailable() -> ApiError {
    ApiError::new(
        503,
        "browser_unavailable",
        "Browser engine unavailable. Check Node and the installed browser driver.",
    )
}

impl Browser for Session {
    fn shutdown(&self) -> ApiFuture<'_, ()> {
        Box::pin(async move {
            let (reply, result) = oneshot::channel();
            tokio::time::timeout(Duration::from_secs(65), async {
                self.0
                    .send(Request::Shutdown(reply))
                    .await
                    .map_err(|_| unavailable())?;
                result.await.map_err(|_| unavailable())
            })
            .await
            .map_err(|_| unavailable())?
        })
    }
    fn execute(&self, call: ClientCall) -> ApiFuture<'_, ClientCallResult> {
        Box::pin(async move {
            let (reply, result) = oneshot::channel();
            self.0
                .try_send(Request::Execute { call, reply })
                .map_err(|error| match error {
                    mpsc::error::TrySendError::Full(_) => {
                        ApiError::new(429, "browser_busy", "Browser queue full.")
                    }
                    mpsc::error::TrySendError::Closed(_) => unavailable(),
                })?;
            tokio::time::timeout(Duration::from_secs(60), result)
                .await
                .map_err(|_| ApiError::new(408, "browser_timeout", "Browser timed out."))?
                .map_err(|_| unavailable())
        })
    }
}

pub(crate) fn start(root: PathBuf, engine: BrowserEngine) -> Result<Arc<dyn Browser>, ApiError> {
    let script = if cfg!(debug_assertions) {
        let cwd = std::env::current_dir().map_err(|_| unavailable())?;
        let exe = std::env::current_exe().map_err(|_| unavailable())?;
        let checkout = cwd
            .ancestors()
            .chain(exe.ancestors())
            .find(|dir| {
                exe.starts_with(dir.join("target"))
                    && dir.join("Cargo.toml").is_file()
                    && dir
                        .join("apps/vis-companion/scripts/browser-engine.mjs")
                        .is_file()
            })
            .ok_or_else(unavailable)?;
        checkout.join("apps/vis-companion/scripts/browser-engine.mjs")
    } else {
        std::env::current_exe()
            .map_err(|_| unavailable())?
            .with_file_name("browser-engine.mjs")
    };
    if !script.is_file() {
        return Err(unavailable());
    }
    let (sender, mut queue) = mpsc::channel::<Request>(16);
    std::thread::Builder::new()
        .name("vis-browser".into())
        .spawn(move || {
            let Ok(mut browser) =
                vis_tools::background::Browser::start(script.as_os_str(), root.as_os_str(), engine)
            else {
                return;
            };
            while let Some(request) = queue.blocking_recv() {
                match request {
                    Request::Execute { call, reply } => {
                        if !reply.is_closed() {
                            let _ = reply.send(browser.execute(call));
                        }
                    }
                    Request::Shutdown(reply) => {
                        drop(browser);
                        let _ = reply.send(());
                        return;
                    }
                }
            }
        })
        .map_err(|_| unavailable())?;
    Ok(Arc::new(Session(sender)))
}
