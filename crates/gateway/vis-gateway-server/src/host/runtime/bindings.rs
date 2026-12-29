//! Assemble gateway-owned bindings from the admitted ports.

use vis_guest::runtime::{ToolBinding, services};

pub(in crate::host) const APP_OPEN: &str = "app.open";
pub(in crate::host) const APP_OPERATION: &str = "app.operation";
pub(in crate::host) const VIEW_MEDIA: &str = "view.media";
pub(in crate::host) const TASK_WAIT: &str = "task.wait";
pub(in crate::host) const TASK_OPERATION: &str = "task.operation";

pub(in crate::host) fn with_session_services(
    mut declarations: Vec<ToolBinding>,
    shell: bool,
) -> Vec<ToolBinding> {
    declarations.extend(services::bindings(shell));
    declarations.push(services::input_binding());
    declarations
}

/// Show the always-bound verbs before a worker or its live catalog exists.
/// The package supplies examples in its language; the gateway owns the service list.
pub(super) fn core_rules(runtime: &str) -> String {
    static GUIDE: std::sync::LazyLock<String> = std::sync::LazyLock::new(|| {
        let mut guide = String::from(
            "## Built-in tools\nUse built-ins for files. Prefer the project language tools over the shell for tests, checks, lint, formatting, builds and REPLs, \
             even if earlier turns used shell commands. They run the project's own toolchain and return typed results. \
             One `check` call covers types and lint together, and its first line names what ran. \
             Use the shell for git, for commands that no tool covers, when a language tool cannot start, or when the user asks for it. Report only failing checks and relevant lines. Do not reuse tool names for variables or helpers. \
             Match your runtime's spelling for multiword names. Use `doc` for full arguments.",
        );
        for binding in with_session_services(Vec::new(), false) {
            guide.push_str("\n- `");
            guide.push_str(&binding.tool);
            guide.push_str("`: ");
            guide.push_str(binding.summary.lines().next().unwrap_or_default());
        }
        guide
    });
    format!("{}\n\n{}", runtime.trim_end(), *GUIDE)
}

/// Additional service doors used only by session peers.
#[cfg(any(target_os = "macos", target_os = "linux", windows, test))]
pub(in crate::host) fn session_services(subagents: bool) -> Vec<ToolBinding> {
    use vis_guest::runtime::services::binding;
    [
        binding(
            APP_OPEN,
            &["view"],
            &[],
            "Open an app in this session.",
        ),
        binding(
            APP_OPERATION,
            &["view_id", "operation"],
            &["options"],
            "Read public app events, wait for a change, patch or close an owned app.",
        ),
        binding(
            VIEW_MEDIA,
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
                        TASK_WAIT,
                        &["handles", "mode"],
                        &["timeout"],
                        "Wait for Council handles: mode `one` for one, `first` for the first of several or `all` for all of them. `timeout` is in seconds. `done` and `pending` are zero-based indices; `outcomes` follows `done`. An open child question returns at once. A timeout or user steering can return empty `done`. Leave the block to read new input; pending tasks keep running.",
                    ),
                    binding(
                        TASK_OPERATION,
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
