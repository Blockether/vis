//! One place of a document that a person writes too: `config.yml`, `vis.yml`, `state.yml` and
//! `.mcp.json`. An edit changes this place only, so the keys that Vis does not know stay.
use serde::Serialize;
use serde_json::{Map, Value};

macro_rules! keys {
    ($($key:ident => $word:literal,)*) => {
        /// A key that Vis reads or writes by its name. Each name is here once.
        #[derive(Clone, Copy, Debug, Eq, PartialEq)]
        pub enum Key {
            $($key,)*
        }

        impl Key {
            pub const fn wire(self) -> &'static str {
                match self {
                    $(Self::$key => $word,)*
                }
            }
        }
    };
}

keys! {
    AccessKeyId => "access_key_id",
    AccessKeySecret => "access_key_secret",
    AgentName => "agent_name",
    Allow => "allow",
    ApiKey => "api_key",
    Bash => "bash",
    // `.mcp.json` of Claude Code.
    ClaudeServers => "mcpServers",
    DefaultModel => "default_model",
    DefaultProvider => "default_provider",
    DenyExec => "deny_exec",
    Enabled => "enabled",
    Environment => "environment",
    Extensions => "extensions",
    FallbackModel => "fallback_model",
    FallbackProvider => "fallback_provider",
    Filesystem => "filesystem",
    Id => "id",
    Jail => "jail",
    Keychain => "keychain",
    MachineName => "machine_name",
    Mcp => "mcp",
    Network => "network",
    ProviderAccounts => "provider_accounts",
    Providers => "providers",
    ReasoningEffort => "reasoning_effort",
    ReasoningLevel => "reasoning_level",
    RemovedProviders => "removed_providers",
    Roots => "roots",
    Runtime => "runtime",
    Servers => "servers",
    // The first name of the `bash` toggle.
    Shell => "shell",
    Toggles => "toggles",
    VisionMemory => "vision_memory",
}

impl Key {
    pub fn is(self, name: &str) -> bool {
        self.wire() == name
    }
}

/// One step of the way to a place: a key of Vis, or a name that the user or the caller gives.
#[derive(Clone, Copy, Debug)]
pub enum Step<'a> {
    Key(Key),
    Name(&'a str),
}

impl<'a> Step<'a> {
    pub const fn text(self) -> &'a str {
        match self {
            Self::Key(key) => key.wire(),
            Self::Name(name) => name,
        }
    }
}

impl From<Key> for Step<'_> {
    fn from(key: Key) -> Self {
        Self::Key(key)
    }
}

impl<'a> From<&'a str> for Step<'a> {
    fn from(name: &'a str) -> Self {
        Self::Name(name)
    }
}

pub fn get<'v>(document: &'v Value, path: &[Step<'_>]) -> Option<&'v Value> {
    path.iter()
        .try_fold(document, |value, step| value.get(step.text()))
}

/// The object at this place. A value of another type counts as absent.
pub fn fields<'v>(document: &'v Value, path: &[Step<'_>]) -> Option<&'v Map<String, Value>> {
    get(document, path)?.as_object()
}

/// The object at this place, for a change. It replaces a value of another type.
pub fn fields_mut<'v>(document: &'v mut Value, path: &[Step<'_>]) -> &'v mut Map<String, Value> {
    let mut fields = object(document);
    for step in path {
        fields = object(fields.entry(step.text()).or_insert(Value::Null));
    }
    fields
}

#[expect(
    clippy::unreachable,
    reason = "the first lines make the value an object"
)]
fn object(value: &mut Value) -> &mut Map<String, Value> {
    if !value.is_object() {
        *value = Value::Object(Map::new());
    }
    let Value::Object(fields) = value else {
        unreachable!("an object");
    };
    fields
}

/// Set the value at this place. A new parent is an object.
pub fn set(document: &mut Value, path: &[Step<'_>], value: impl Serialize) {
    put(document, path, serde_json::json!(value));
}

/// The same for a value that is JSON already. It is not copied.
pub fn put(document: &mut Value, path: &[Step<'_>], value: Value) {
    if let Some((last, parents)) = path.split_last() {
        fields_mut(document, parents).insert(last.text().to_owned(), value);
    }
}

/// Remove the value at this place, then each parent that has nothing more.
pub fn remove(document: &mut Value, path: &[Step<'_>]) -> Option<Value> {
    let (first, rest) = path.split_first()?;
    let fields = document.as_object_mut()?;
    if rest.is_empty() {
        return fields.shift_remove(first.text());
    }
    let child = fields.get_mut(first.text())?;
    let removed = remove(child, rest);
    if removed.is_some() && child.as_object().is_some_and(Map::is_empty) {
        fields.shift_remove(first.text());
    }
    removed
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn an_edit_keeps_the_other_keys_and_their_order() {
        let server = [Key::Mcp.into(), Key::Servers.into(), "docs".into()];
        let mut document = json!({"z":1,"mcp":{"note":"n","servers":{"a":{}}},"b":2});
        set(&mut document, &server, json!({"url":"u"}));
        let text = r#"{"z":1,"mcp":{"note":"n","servers":{"a":{},"docs":{"url":"u"}}},"b":2}"#;
        assert_eq!(document.to_string(), text);
        assert_eq!(get(&document, &server), Some(&json!({"url":"u"})));

        assert_eq!(remove(&mut document, &server), Some(json!({"url":"u"})));
        assert_eq!(remove(&mut document, &server), None);
        remove(
            &mut document,
            &[Key::Mcp.into(), Key::Servers.into(), "a".into()],
        );
        assert_eq!(document.to_string(), r#"{"z":1,"mcp":{"note":"n"},"b":2}"#);
        remove(&mut document, &[Key::Mcp.into(), "note".into()]);
        assert_eq!(document.to_string(), r#"{"z":1,"b":2}"#);
    }

    #[test]
    fn a_new_place_replaces_a_parent_of_another_type() {
        for mut document in [Value::Null, json!({"mcp":null}), json!({"mcp":[1]})] {
            set(&mut document, &[Key::Mcp.into(), "x".into()], true);
            assert_eq!(document, json!({"mcp":{"x":true}}));
        }
    }
}
