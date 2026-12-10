//! Assemble gateway-owned bindings from the admitted ports.

use vis_guest::{native::file_bindings, runtime::ToolBinding};

pub(in crate::host) fn with_session_services(
    mut declarations: Vec<ToolBinding>,
    shell: bool,
) -> Vec<ToolBinding> {
    declarations.extend(file_bindings());
    if shell {
        declarations.extend(vis_tools::Tools::session_shell_bindings());
    }
    declarations.push(crate::host::input::binding());
    declarations
}

/// Additional service doors used only by the thin peers.
#[cfg_attr(
    not(test),
    expect(dead_code, reason = "native session activation is gated until phase 2")
)]
pub(in crate::host) fn session_services(subagents: bool) -> Vec<ToolBinding> {
    use vis_guest::runtime::services::binding;
    [
        binding(
            "session.app_open",
            &["view"],
            &[],
            "Open an app in this session.",
        ),
        binding(
            "session.app_operation",
            &["view_id", "operation"],
            &["options"],
            "Read public app events, wait for a change, patch or close an owned app.",
        ),
        binding(
            "session.view_media",
            &["operation", "request"],
            &[],
            "Build a View media node from an admitted source.",
        ),
    ]
    .into_iter()
    .chain(
        subagents
            .then(|| {
                [
                    binding(
                        "session.task_wait",
                        &["handles", "mode"],
                        &["timeout_ms"],
                        "Wait for an owned Council task without cancelling siblings.",
                    ),
                    binding(
                        "session.task_operation",
                        &["handle", "operation"],
                        &[],
                        "Inspect or cancel an owned Council task.",
                    ),
                ]
            })
            .into_iter()
            .flatten(),
    )
    .collect()
}
