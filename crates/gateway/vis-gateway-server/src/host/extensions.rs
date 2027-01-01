//! Bind callback manifests from the owner of the current session lease.

#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
mod approval;
#[cfg(any(unix, windows))]
pub(crate) mod browser;
pub(crate) use approval::open_regular;
#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
pub(crate) mod loose_review;
#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
pub(crate) use loose_review::worker::{Gate, Proxy, Verdict, gateway_ports};
#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
pub(crate) mod package;
#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
pub(crate) use package::{command, rebuild};

/// Stop the background host programs of every session before the gateway exits.
pub(crate) fn end_host_programs() {
    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    package::session::services::end_host_programs();
}

#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
pub(super) use package::session::{
    AutomationCall, Extensions as Installed, Hold, HostContext as InstalledContext, LoadFailure,
    layers,
    loose::clear as clear_loose_discovery,
    package_skills, reads, run_automation,
    services::{Definition, release_session as release_worker_views, ui_media as media},
    setting_owner,
};

use vis_gateway_core::{
    extensions::{self, Names},
    services::ApiFuture,
    store::SessionFacts,
};

pub(super) struct NativeExtensions {
    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    pub runtime: std::sync::Arc<super::runtime::Installed>,
}

impl extensions::Host for NativeExtensions {
    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    fn browser(
        &self,
        sid: &str,
        engine: vis_contract::extensions::BrowserEngine,
    ) -> Result<std::sync::Arc<dyn extensions::client::Browser>, vis_gateway_core::ApiError> {
        browser::start(self.runtime.browser_root(sid), engine)
    }

    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    fn commands<'a>(
        &'a self,
        facts: &'a SessionFacts,
        _: vis_contract::extensions::SlashChannel,
    ) -> ApiFuture<'a, Vec<vis_contract::sessions::SlashCommand>> {
        Box::pin(self.runtime.command_rows(facts))
    }

    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    fn resolve_command<'a>(
        &'a self,
        facts: &'a SessionFacts,
        name: &'a str,
        raw: &'a str,
        args: &'a str,
    ) -> ApiFuture<'a, Option<extensions::CommandCall>> {
        Box::pin(self.runtime.resolve_command(facts, name, raw, args))
    }

    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    fn automation_runner(&self) -> Option<&dyn vis_gateway_core::automation::AutomationRunner> {
        Some(self.runtime.as_ref())
    }

    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    fn reload(&self, target: extensions::ReloadTarget) -> ApiFuture<'_, extensions::Reload> {
        match target {
            extensions::ReloadTarget::Session(sid) => Box::pin(self.runtime.reload_session(sid)),
            extensions::ReloadTarget::Catalog(root) => self.runtime.reload_extensions(root, true),
            extensions::ReloadTarget::Startup => self.runtime.reload_extensions(None, false),
        }
    }

    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    fn skills<'a>(
        &'a self,
        facts: &'a SessionFacts,
    ) -> ApiFuture<'a, Vec<vis_gateway_core::skills::Skill>> {
        Box::pin(async move { Ok(self.runtime.skills(facts).await?.0) })
    }

    fn names<'a>(&'a self, facts: &'a SessionFacts) -> ApiFuture<'a, Names> {
        Box::pin(async move {
            let mut names = Names::default();
            #[cfg(any(
                all(
                    any(target_os = "macos", target_os = "linux"),
                    any(target_arch = "aarch64", target_arch = "x86_64")
                ),
                all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
            ))]
            self.runtime
                .session_extension_names(facts, &mut names)
                .await?;
            #[cfg(not(any(
                all(
                    any(target_os = "macos", target_os = "linux"),
                    any(target_arch = "aarch64", target_arch = "x86_64")
                ),
                all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
            )))]
            let _ = (&facts, &mut names);
            Ok(names)
        })
    }
}

#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
pub(super) async fn call_observed(
    gw: &vis_gateway_core::Gateway,
    binding: Option<&extensions::client::Binding>,
    name: &str,
    args: vis_contract::services::Arguments,
    waiting: &(dyn Fn(bool) + Sync),
) -> Result<vis_contract::extensions::ClientCallResultSuccess, vis_gateway_core::ApiError> {
    use extensions::client::Expected;
    use vis_contract::extensions::ClientCallResult;
    use vis_gateway_core::ApiError;
    use vis_tools::browser::Tool;
    let binding = binding.ok_or_else(|| {
        extensions::client::owner_error("No client extension owns this callback.")
    })?;
    let id =
        gw.ports().random.uuid().ok_or_else(|| {
            ApiError::new(500, "internal-error", "Cannot generate a client call ID.")
        })?;
    if let Some(native) = gw.services().client_extensions.browser(binding) {
        let call = vis_contract::extensions::ClientCall {
            id,
            name: name.to_owned(),
            args: args.positional,
            kwargs: args.named,
        };
        return match native.execute(call).await? {
            ClientCallResult::Success(answer) => Ok(answer),
            ClientCallResult::Failure(answer) => Err(ApiError::new(
                400,
                "client_call_failed",
                answer.error.message,
            )),
        };
    }
    let browser = Tool::from_wire(name);
    if let Some(action) = browser {
        action
            .validate(&args)
            .map_err(|why| ApiError::new(400, "invalid-arguments", why))?;
    }
    let expected = if browser == Some(Tool::Screenshot) {
        Expected::Screenshot
    } else {
        Expected::Value
    };
    let pending = gw
        .services()
        .client_extensions
        .invoke(binding, id, name, args, expected)?;
    let mut pending = std::pin::pin!(pending);
    let observed = std::future::poll_fn(|cx| {
        let step = pending.as_mut().poll(cx);
        waiting(step.is_pending());
        step
    });
    let reply = tokio::time::timeout(std::time::Duration::from_secs(60), observed)
        .await
        .map_err(|_| {
            ApiError::new(
                408,
                "client_call_timeout",
                "The client did not answer the call.",
            )
        })??;
    match reply {
        ClientCallResult::Success(answer) => Ok(answer),
        ClientCallResult::Failure(answer) => Err(ApiError::new(
            400,
            "client_call_failed",
            answer.error.message,
        )),
    }
}
