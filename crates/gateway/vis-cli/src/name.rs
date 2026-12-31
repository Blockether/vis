//! The names of options and arguments. The text of a name occurs only here.

macro_rules! names {
    ($($name:ident => $text:literal,)*) => {
        /// The name of an option or of a positional argument, for all commands of `vis-agent`.
        #[derive(Clone, Copy, Debug, Eq, Ord, PartialEq, PartialOrd)]
        pub enum Name {
            $($name,)*
        }

        impl Name {
            /// The name as a person writes it, without `--`.
            #[must_use]
            pub const fn text(self) -> &'static str {
                match self {
                    $(Self::$name => $text,)*
                }
            }

            /// The name that `text` writes, without `--`.
            #[must_use]
            pub fn read(text: &str) -> Option<Self> {
                match text {
                    $($text => Some(Self::$name),)*
                    _ => None,
                }
            }
        }
    };
}

names! {
    AcceptLicense => "accept-license",
    Advertise => "advertise",
    All => "all",
    AllowHttp => "allow-http",
    Args => "args",
    Atif => "atif",
    Audio => "audio",
    CallbackPort => "callback-port",
    Channel => "channel",
    ClientId => "client-id",
    ClientSecret => "client-secret",
    Code => "code",
    CommandOrUrl => "commandOrUrl",
    Components => "components",
    Console => "console",
    Criteria => "criteria",
    Days => "days",
    Db => "db",
    Debug => "debug",
    DryRun => "dry-run",
    Env => "env",
    Exchange => "exchange",
    Native => "native",
    Panel => "panel",
    Plugins => "plugins",
    File => "file",
    FlowId => "flow-id",
    FullTraceJsonStream => "full-trace-json-stream",
    FullTraceStream => "full-trace-stream",
    Gateway => "gateway",
    GatewayToken => "gateway-token",
    Gigaam => "gigaam",
    Global => "global",
    Header => "header",
    Help => "help",
    Host => "host",
    Html => "html",
    Id => "id",
    Identity => "identity",
    IfIdle => "if-idle",
    Image => "image",
    Input => "input",
    InstallDir => "install-dir",
    Json => "json",
    JsonSchema => "json-schema",
    KeepData => "keep-data",
    KeepGateway => "keep-gateway",
    Key => "key",
    KeyStore => "key-store",
    Limit => "limit",
    Link => "link",
    List => "list",
    Markdown => "markdown",
    Md => "md",
    Model => "model",
    Name => "name",
    NoGateway => "no-gateway",
    NoGlobal => "no-global",
    NoModifyPath => "no-modify-path",
    NoOpen => "no-open",
    NoProject => "no-project",
    Out => "out",
    Pair => "pair",
    Persist => "persist",
    Pokka => "pokka",
    Port => "port",
    Print => "print",
    Project => "project",
    ProjectId => "project-id",
    Projector => "projector",
    Prompt => "prompt",
    Provider => "provider",
    Prune => "prune",
    Purge => "purge",
    Query => "query",
    Questions => "questions",
    Quiet => "quiet",
    Raw => "raw",
    ReasoningEffort => "reasoning-effort",
    Refresh => "refresh",
    RequireToken => "require-token",
    Revision => "revision",
    Root => "root",
    Runtime => "runtime",
    Runtimes => "runtimes",
    Save => "save",
    Scope => "scope",
    SessionId => "session-id",
    Sha256 => "sha256",
    Snapshot => "snapshot",
    Socket => "socket",
    Source => "source",
    Space => "space",
    State => "state",
    StateJson => "state-json",
    Subdirectory => "subdirectory",
    TargetId => "target-id",
    Task => "task",
    Text => "text",
    Title => "title",
    Toggles => "toggles",
    TokenFile => "token-file",
    Track => "track",
    Trajectory => "trajectory",
    Transport => "transport",
    Trust => "trust",
    Update => "update",
    Vanilla => "vanilla",
    Verbose => "verbose",
    Version => "version",
    Voice => "voice",
    WithSessions => "with-sessions",
    Yes => "yes",
}

/// The name as a person writes it, without `--`.
impl std::fmt::Display for Name {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.write_str(self.text())
    }
}
