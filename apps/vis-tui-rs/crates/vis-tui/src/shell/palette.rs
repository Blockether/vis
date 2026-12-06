//! Command palette presentation. The live keymap supplies each chord.

use serde_json::{Value, json};

use crate::{
    composer::keymap::Keymap,
    dialogs::{Command, CommandWhen, Item, Picker, command_palette},
};

pub(super) fn build(
    map: &Keymap,
    has_turns: bool,
    team: bool,
    parent: bool,
    thinking_summary: bool,
) -> Picker {
    let mut items = Vec::new();
    let mut add = |group: &str, verb: &str, label: &str, description: &str, when| {
        let hint = match verb {
            "toggle-all-details" => Some(format!("C-{} TAB", crate::composer::keymap::prefix())),
            "open-settings" | "close-tab" | "session-settings" | "project-settings" | "mcp"
            | "automations" => None,
            _ => map.chord(verb),
        };
        items.push(Command {
            item: Item {
                id: Value::String(verb.into()),
                label: label.into(),
                hint,
                description: Some(description.into()),
                ..Item::default()
            },
            group: Some(group.into()),
            show_when: when,
        });
    };
    use CommandWhen::*;
    for (verb, label, description, when) in [
        (
            "show-sessions",
            "Switch Session",
            "Open another session",
            Always,
        ),
        (
            "new-session",
            "New Session",
            "Start an empty session",
            Always,
        ),
        (
            "rename-session",
            "Rename Session…",
            "Change the title of this session",
            Always,
        ),
        (
            "fork-session",
            "Fork Session",
            "Copy this session into a new one",
            HasTurns,
        ),
        (
            "fork-at-turn",
            "Fork Session at Turn…",
            "Copy this session up to a turn that you choose",
            HasTurns,
        ),
        (
            "session-metrics",
            "Session Metrics",
            "Show the token use and budgets of this session",
            Always,
        ),
        (
            "export-session",
            "Export Session…",
            "Save this session as HTML, Markdown, ATIF or a snapshot",
            HasTurns,
        ),
        (
            "import-session",
            "Import Session…",
            "Open a snapshot or ATIF file as a new session",
            Always,
        ),
        (
            "archive-session",
            "Archive Session",
            "Archive this session, or restore it",
            Always,
        ),
        (
            "delete-session",
            "Delete Session",
            "Delete this session after you confirm",
            Always,
        ),
        (
            "close-tab",
            "Close Tab",
            "Close this tab and keep the session",
            Always,
        ),
    ] {
        add("Session", verb, label, description, when);
    }
    if team {
        add(
            "Session",
            "agent-team",
            "Agent team",
            "Inspect tasks, budgets and subagents",
            Always,
        );
    }
    if parent {
        add(
            "Session",
            "agent-parent",
            "Back to Parent Session",
            "Open the session that started this subagent",
            Always,
        );
    }
    for (verb, label, description) in [
        (
            "group-new",
            "New Group",
            "Create a group in this session's project",
        ),
        (
            "group-rename",
            "Rename Group",
            "Rename this session's group",
        ),
        (
            "group-recolour",
            "Change Group Colour",
            "Change the colour of this session's group",
        ),
        (
            "group-archive",
            "Archive Group",
            "Archive this session's group, or restore it",
        ),
        (
            "group-delete",
            "Delete Group",
            "Delete this session's group after you confirm",
        ),
    ] {
        add("Group", verb, label, description, Always);
    }
    for (verb, label, description, when) in [
        (
            "search-open",
            "Search in Session",
            "Find text in this conversation",
            Always,
        ),
        (
            "pick-file",
            "Attach File",
            "Add files to the next message",
            Always,
        ),
        (
            "toggle-voice-recording",
            "Voice Recording",
            "Start or stop voice input",
            Always,
        ),
        (
            "toggle-thinking-summary",
            "Thinking Summary",
            "Show or hide the summary of model thinking",
            ThinkingSummary,
        ),
        (
            "toggle-all-details",
            "Fold / Unfold All",
            "Open or close every fold",
            Always,
        ),
        (
            "toggle-detail-labels",
            "Label Folds — jump to one",
            "Put a key on each fold, then press it to jump",
            Always,
        ),
    ] {
        add("Conversation", verb, label, description, when);
    }
    for (verb, label, description) in [
        ("open-settings", "Settings", "Open all settings"),
        (
            "session-settings",
            "Session settings",
            "Settings for this session only",
        ),
        (
            "group-settings",
            "Group settings",
            "Settings for this session group",
        ),
        (
            "project-settings",
            "Project settings",
            "Settings for this project",
        ),
        ("providers", "Providers", "Add model providers and sign in"),
        ("mcp", "MCP Servers", "Add, start and stop MCP servers"),
        (
            "automations",
            "Automations",
            "Run prompts on a schedule or a webhook",
        ),
    ] {
        add("Settings", verb, label, description, Always);
    }
    add(
        "Help",
        "toggle-help",
        "Keyboard Shortcuts",
        "Show every key binding",
        Always,
    );
    command_palette(items, has_turns, thinking_summary)
}

/// Return aliases with a live local handler. Keep their labels in the palette.
pub(super) fn slash_aliases(map: &Keymap, has_turns: bool, thinking_summary: bool) -> Vec<Value> {
    build(map, has_turns, false, false, thinking_summary)
        .items
        .into_iter()
        .filter_map(|item| {
            let verb = item.id.as_str()?;
            let name = match verb {
                "open-settings" => "settings",
                "show-sessions"
                | "new-session"
                | "rename-session"
                | "archive-session"
                | "delete-session"
                | "close-tab"
                | "search-open"
                | "pick-file"
                | "toggle-voice-recording"
                | "toggle-all-details"
                | "toggle-detail-labels"
                | "toggle-thinking-summary"
                | "session-settings"
                | "group-settings"
                | "project-settings"
                | "providers"
                | "mcp"
                | "automations"
                | "toggle-help"
                | "fork-session"
                | "fork-at-turn"
                | "session-metrics"
                | "group-new"
                | "group-rename"
                | "group-recolour"
                | "group-archive"
                | "group-delete" => verb,
                _ => return None,
            };
            Some(json!({"name": name, "label": item.label, "local_verb": verb}))
        })
        .collect()
}
