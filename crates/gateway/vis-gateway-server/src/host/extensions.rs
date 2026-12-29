//! Bind callback manifests from the owner of the current session lease.

#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
mod approval;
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
    PackageLayer, layers,
    loose::{clear as clear_loose_discovery, names as loose_names},
    package_skills, run_automation,
    services::{contract_problems, release_session as release_worker_views, ui_media as media},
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
    fn commands<'a>(
        &'a self,
        facts: &'a SessionFacts,
        _: extensions::Channel,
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
            let mut names = builtin_names();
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

// Other targets build without the native tool crate. The verb stays the same.
#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
pub(super) const SHELL_VERB: &str = vis_tools::powershell::VERB;
#[cfg(not(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
)))]
pub(super) const SHELL_VERB: &str = if cfg!(windows) { "powershell" } else { "bash" };

pub(super) fn builtin_names() -> Names {
    Names {
        symbols: [
            "py3", SHELL_VERB, "council", "vis", "doc", "apropos", "ls", "grep", "attach",
        ]
        .map(str::to_owned)
        .into(),
        extensions: vec![],
    }
}

#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
pub(super) async fn call(
    gw: &vis_gateway_core::Gateway,
    binding: Option<&extensions::client::Binding>,
    name: &str,
    args: vis_guest::runtime::services::Arguments,
) -> Result<serde_json::Value, vis_gateway_core::ApiError> {
    call_observed(gw, binding, name, args, &|_| {}).await
}

#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
mod client_answer {
    use serde::Deserialize;
    use serde_json::Value;
    use vis_contract::foreign;
    use vis_gateway_core::ApiError;

    /// The answer of a client to a call of its extension. Its result is any JSON.
    #[derive(Default, Deserialize)]
    #[serde(default)]
    struct Answer {
        #[serde(deserialize_with = "foreign::filled")]
        status: Option<String>,
        result: Value,
        /// A text, or an object with a message.
        error: Value,
    }

    #[derive(Default, Deserialize)]
    #[serde(default)]
    struct Fault {
        #[serde(deserialize_with = "foreign::filled")]
        message: Option<String>,
    }

    pub(super) fn read(payload: Value) -> Result<Value, ApiError> {
        let answer: Answer = foreign::view(payload);
        if answer.status.as_deref() == Some("success") {
            return Ok(answer.result);
        }
        let message = answer.error.as_str().map(str::to_owned);
        let message = message
            .or_else(|| foreign::view::<Fault>(&answer.error).message)
            .unwrap_or_else(|| "The client extension did not complete the call.".to_owned());
        Err(ApiError::new(400, "client_call_failed", message))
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
    args: vis_guest::runtime::services::Arguments,
    waiting: &(dyn Fn(bool) + Sync),
) -> Result<serde_json::Value, vis_gateway_core::ApiError> {
    use vis_gateway_core::ApiError;
    let binding = binding.ok_or_else(|| {
        extensions::client::owner_error("No client extension owns this callback.")
    })?;
    let id =
        gw.ports().random.uuid().ok_or_else(|| {
            ApiError::new(500, "internal-error", "Cannot generate a client call ID.")
        })?;
    let pending =
        gw.services()
            .client_extensions
            .invoke(binding, id, name, args.positional, args.named)?;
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
    client_answer::read(reply)
}
