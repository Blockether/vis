//! The commands of the engine. Each one is a value, so a caller matches it and never its words.

/// A command that talks to a gateway.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum GatewayCommand {
    Status,
    Stop,
    Login,
    Logout,
    Forget,
    Pair,
    Desktop,
    Web,
    Infer,
    /// The decision models that the gateway has.
    DecisionModels,
    Speech(Speech),
    Automations(Automations),
    Providers(Providers),
    Mcp(Mcp),
    Sdk(SdkCommand),
}

/// The verified agent's narrow operator SDK interface.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum SdkCommand {
    Grant,
    Revoke,
    Check,
    ProjectsList,
}

/// A command that this process runs itself.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum LocalCommand {
    Start,
    Activate,
    Recover,
    OneShot,
    /// Print a shell completion script.
    Completion,
    /// The candidates at the cursor, for a completion script.
    Complete,
    SetRuntime,
    Doctor,
    SpeechLicenses,
    DecisionDownload,
    /// Attach the terminal to a background shell.
    ShellAttach,
    Sessions(Sessions),
    Projects(Projects),
    Plugin(Plugin),
    Runtime(Runtime),
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Speech {
    ModelStatus,
    ModelDownload,
    Voices,
    Say,
    Transcribe,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Automations {
    List,
    Create,
    On(AutomationAction),
}

/// Act on one automation.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum AutomationAction {
    Show,
    Run,
    Pause,
    Resume,
    Delete,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Providers {
    List,
    Status,
    Limits,
    Auth,
    Logout,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Mcp {
    Serve,
    AddFromClaudeDesktop,
    Manage(McpServers),
    Act(McpAction),
}

/// List and change the definitions of MCP servers.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum McpServers {
    Add,
    AddJson,
    List,
    Get,
    Remove,
    Test,
}

/// Act on one defined MCP server.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum McpAction {
    Enable,
    Disable,
    Start,
    Kill,
    AuthStart,
    AuthComplete,
    AuthPoll,
    AuthCancel,
    AuthLogout,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Sessions {
    List,
    Import,
    Search,
    On(SessionAction),
}

/// Act on one session.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum SessionAction {
    Show,
    Fork,
    Delete,
    Export,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Projects {
    List,
    Delete,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Plugin {
    List,
    Install,
    Remove,
    Sync,
    Update,
}

/// Commands of runtime packages. The launcher reads their words itself.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Runtime {
    Install,
    List,
    Update,
    Remove,
}
