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

/// Additional service doors used only by session peers.
#[cfg(any(target_os = "macos", target_os = "linux", windows, test))]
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
                        &["timeout"],
                        "Wait for Council handles: mode `one` for one, `first` for the first of several or `all` for all of them. `timeout` is in seconds. `done` and `pending` are zero-based indices; `outcomes` follows `done`. An open child question returns at once. A timeout or user steering can return empty `done`. Leave the block to read new input; pending tasks keep running.",
                    ),
                    binding(
                        "session.task_operation",
                        &["handle", "operation"],
                        &[],
                        "Use `snapshot` to inspect a Council handle or `cancel` to stop it.",
                    ),
                ]
            })
            .into_iter()
            .flatten(),
    )
    .collect()
}
