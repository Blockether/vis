//! The methods of MCP that Vis sends or answers.

macro_rules! methods {
    ($($method:ident => $word:literal,)*) => {
        /// A method of MCP.
        #[derive(Clone, Copy, Debug, Eq, PartialEq)]
        pub enum McpMethod {
            $($method,)*
        }

        impl McpMethod {
            pub const fn wire(self) -> &'static str {
                match self {
                    $(Self::$method => $word,)*
                }
            }

            pub fn from_wire(word: &str) -> Option<Self> {
                match word {
                    $($word => Some(Self::$method),)*
                    _ => None,
                }
            }
        }
    };
}

methods! {
    CallTool => "tools/call",
    CancelTask => "tasks/cancel",
    CreateMessage => "sampling/createMessage",
    Discover => "server/discover",
    Elicit => "elicitation/create",
    GetPrompt => "prompts/get",
    GetTask => "tasks/get",
    Initialize => "initialize",
    Initialized => "notifications/initialized",
    ListPrompts => "prompts/list",
    ListResources => "resources/list",
    ListRoots => "roots/list",
    ListTemplates => "resources/templates/list",
    ListTools => "tools/list",
    Ping => "ping",
    ReadResource => "resources/read",
    ResourceUpdated => "notifications/resources/updated",
    RootsChanged => "notifications/roots/list_changed",
    Subscribe => "resources/subscribe",
    Unsubscribe => "resources/unsubscribe",
    UpdateTask => "tasks/update",
}
