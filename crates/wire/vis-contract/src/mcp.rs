//! The MCP servers of a session and their sign-in. `vis-gen` writes the types from
//! `contract/schema/gateway.json`.

include!("mcp_gen.rs");

crate::vocabulary! {
    /// A method of MCP that Vis sends or answers.
    McpMethod {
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
}

impl From<McpAppRpcMethod> for McpMethod {
    fn from(method: McpAppRpcMethod) -> Self {
        match method {
            McpAppRpcMethod::ToolsCall => Self::CallTool,
            McpAppRpcMethod::ToolsList => Self::ListTools,
            McpAppRpcMethod::ResourcesRead => Self::ReadResource,
            McpAppRpcMethod::ResourcesList => Self::ListResources,
            McpAppRpcMethod::ResourcesTemplatesList => Self::ListTemplates,
        }
    }
}
