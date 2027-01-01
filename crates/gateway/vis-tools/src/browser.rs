//! Browser calls use the client attached to this session. Only the Companion resolves
//! a tab ID and its document-scoped references. No call supplies a session ID.

use vis_contract::services::Arguments;

vis_contract::vocabulary! {
    Tool {
        ProfilesList => "browser.profiles.list",
        ProfilesUse => "browser.profiles.use",
        TabsList => "browser.tabs.list",
        TabsOpen => "browser.tabs.open",
        TabsFocus => "browser.tabs.focus",
        TabsClose => "browser.tabs.close",
        Navigate => "browser.navigate",
        Back => "browser.back",
        Forward => "browser.forward",
        Reload => "browser.reload",
        Snapshot => "browser.snapshot",
        Find => "browser.find",
        Click => "browser.click",
        Fill => "browser.fill",
        Press => "browser.press",
        Scroll => "browser.scroll",
        Wait => "browser.wait",
        Evaluate => "browser.evaluate",
        Screenshot => "browser.screenshot",
        Console => "browser.console",
        NetworkList => "browser.network.list",
        NetworkWait => "browser.network.wait",
        NetworkGet => "browser.network.get",
        TraceStart => "browser.trace.start",
        TraceStop => "browser.trace.stop",
        TraceAnalyze => "browser.trace.analyze",
        HeapSnapshot => "browser.heap.snapshot",
    }
    Field {
        Profile => "profile",
        Tab => "tab",
        Url => "url",
        Ref => "ref",
        Text => "text",
        Key => "key",
        Direction => "direction",
        Id => "id",
        Expression => "expression",
        Filter => "filter",
    }
    Direction {
        Up => "up",
        Down => "down",
        Left => "left",
        Right => "right",
    }
    Key {
        Enter => "Enter",
        Escape => "Escape",
        Tab => "Tab",
        Space => "Space",
        ArrowUp => "ArrowUp",
        ArrowDown => "ArrowDown",
        ArrowLeft => "ArrowLeft",
        ArrowRight => "ArrowRight",
        Backspace => "Backspace",
        Home => "Home",
        End => "End",
        PageUp => "PageUp",
        PageDown => "PageDown",
    }
}

impl Tool {
    #[must_use]
    pub const fn fields(self) -> &'static [Field] {
        match self {
            Self::TabsList => &[],
            Self::ProfilesUse => &[Field::Tab, Field::Profile],
            Self::TabsOpen => &[Field::Url],
            Self::Navigate => &[Field::Tab, Field::Url],
            Self::Click => &[Field::Tab, Field::Ref],
            Self::Fill => &[Field::Tab, Field::Ref, Field::Text],
            Self::Find | Self::Wait => &[Field::Tab, Field::Text],
            Self::Evaluate => &[Field::Tab, Field::Expression],
            Self::NetworkList | Self::NetworkWait => &[Field::Tab, Field::Filter],
            Self::NetworkGet => &[Field::Tab, Field::Id],
            Self::Press => &[Field::Tab, Field::Key],
            Self::Scroll => &[Field::Tab, Field::Direction],
            Self::ProfilesList
            | Self::TabsFocus
            | Self::TabsClose
            | Self::Back
            | Self::Forward
            | Self::Reload
            | Self::Snapshot
            | Self::Screenshot
            | Self::Console
            | Self::TraceStart
            | Self::TraceStop
            | Self::TraceAnalyze
            | Self::HeapSnapshot => &[Field::Tab],
        }
    }

    /// The catalog already bound positional arguments to their names.
    pub fn validate(self, args: &Arguments) -> Result<(), String> {
        let fields = match self {
            Self::NetworkList if !args.named.contains_key(Field::Filter.wire()) => {
                &[Field::Tab][..]
            }
            _ => self.fields(),
        };
        if !args.positional.is_empty() || args.named.len() != fields.len() {
            return Err("Unexpected arguments for this browser action.".into());
        }
        for field in fields {
            let name = field.wire();
            let valid = args
                .named
                .get(name)
                .and_then(|value| value.as_str())
                .is_some_and(|text| field.accepts(self, text));
            if !valid {
                return Err(format!("Invalid {name} for {}.", self.wire()));
            }
        }
        Ok(())
    }
}

impl Field {
    fn accepts(self, tool: Tool, text: &str) -> bool {
        match self {
            Self::Profile => {
                !text.is_empty()
                    && text.trim() == text
                    && text.encode_utf16().count() <= 40
                    && !text.contains(['\n', '\r', '\t', '\0'])
            }
            Self::Url => web_address(text),
            Self::Tab | Self::Ref | Self::Id => {
                !text.is_empty()
                    && text.len() <= 100
                    && text
                        .bytes()
                        .all(|c| c.is_ascii_alphanumeric() || matches!(c, b'-' | b'_'))
            }
            Self::Key => Key::from_wire(text).is_some(),
            Self::Direction => Direction::from_wire(text).is_some(),
            Self::Expression => {
                text.len() <= 4096 && !text.trim().is_empty() && !text.contains('\0')
            }
            Self::Filter => {
                let part = |s: &str, limit| {
                    !s.is_empty()
                        && s.len() <= limit
                        && s.bytes().all(|c| c.is_ascii_alphanumeric())
                };
                match text.split_once('.') {
                    Some((kind, extension)) => part(kind, 24) && part(extension, 8),
                    None => part(text, 24),
                }
            }
            Self::Text if tool == Tool::Fill => text.len() <= 8192 && !text.contains('\0'),
            Self::Text => !text.is_empty() && text.len() <= 512 && !text.contains('\0'),
        }
    }
}

// The Companion also parses the destination with its URL parser before opening it.
fn web_address(url: &str) -> bool {
    let Some((scheme, rest)) = url.split_once("://") else {
        return false;
    };
    let host = rest.split(['/', '?', '#']).next().unwrap_or_default();
    matches!(scheme, "http" | "https")
        && url.len() <= 4096
        && !url.contains(['\\', '\0'])
        && !url.chars().any(|c| c.is_control() || c.is_whitespace())
        && !host.is_empty()
        && !host.contains('@')
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_contract::open::Object;

    fn named(pairs: &[(&str, &str)]) -> Arguments {
        let mut named = Object::new();
        for &(name, value) in pairs {
            named.insert(name.into(), value.into());
        }
        named.into()
    }

    #[test]
    fn new_tabs_only_open_web_urls() {
        let open = Tool::from_wire("browser.tabs.open").unwrap();
        assert!(Tool::from_wire("other.tabs.open").is_none());
        assert!(Tool::from_wire("browser.eval").is_none());
        for url in [
            "file:///tmp/x",
            "javascript:void(0)",
            "http://name@site/",
            "https:///",
            "https://site.test/a b",
        ] {
            assert!(open.validate(&named(&[("url", url)])).is_err());
        }
        assert!(
            open.validate(&named(&[("url", "http://localhost:5173/")]))
                .is_ok()
        );
    }

    #[test]
    fn each_page_operation_requires_one_explicit_tab() {
        let list = Tool::from_wire("browser.tabs.list").unwrap();
        assert!(list.validate(&Arguments::default()).is_ok());
        assert!(list.validate(&named(&[("session", "other")])).is_err());
        for method in [
            "profiles.list",
            "tabs.focus",
            "tabs.close",
            "back",
            "forward",
            "reload",
            "snapshot",
            "screenshot",
            "console",
            "network.list",
            "trace.start",
            "trace.stop",
            "trace.analyze",
            "heap.snapshot",
        ] {
            let tool = Tool::from_wire(&format!("browser.{method}")).unwrap();
            assert!(tool.validate(&named(&[("tab", "tab_2-x")])).is_ok());
            assert!(tool.validate(&Arguments::default()).is_err());
            assert!(tool.validate(&named(&[("tab", "../other")])).is_err());
            assert!(tool.validate(&named(&[("tab", &"a".repeat(101))])).is_err());
        }
    }

    #[test]
    fn only_known_page_arguments_reach_the_client() {
        let valid = |method: &str, key: &str, value: &str| {
            Tool::from_wire(method)
                .unwrap()
                .validate(&named(&[("tab", "tab-1"), (key, value)]))
                .is_ok()
        };
        for (method, key, good, bad) in [
            (
                "browser.navigate",
                "url",
                "https://example.test/",
                "file:///tmp/x",
            ),
            ("browser.profiles.use", "profile", "Work X", " Work X"),
            ("browser.find", "text", "Gdańsk", ""),
            ("browser.wait", "text", "Ready", ""),
            (
                "browser.network.list",
                "filter",
                "fetch.json",
                "fetch?query",
            ),
            (
                "browser.network.wait",
                "filter",
                "fetch.json",
                "fetch.json.js",
            ),
            ("browser.evaluate", "expression", "document.title", " "),
            ("browser.network.get", "id", "item_1", "other/item"),
            ("browser.click", "ref", "field_1", "#field"),
            ("browser.press", "key", "Enter", "Meta+L"),
            ("browser.scroll", "direction", "down", "forward"),
        ] {
            assert!(valid(method, key, good));
            assert!(!valid(method, key, bad));
            assert!(!valid(method, "other", good));
        }
        for method in ["browser.find", "browser.wait"] {
            assert!(valid(method, "text", &"ą".repeat(256)));
            assert!(!valid(method, "text", &"ą".repeat(257)));
        }
        assert!(valid("browser.evaluate", "expression", &"ą".repeat(2048)));
        assert!(!valid("browser.evaluate", "expression", &"ą".repeat(2049)));
        assert!(!valid("browser.evaluate", "expression", "a\0b"));
        assert!(
            Tool::NetworkWait
                .validate(&named(&[("tab", "tab-1")]))
                .is_err()
        );
        for filter in [
            "",
            ".json",
            "fetch.",
            "fetch.123456789",
            "x/y",
            &"x".repeat(25),
        ] {
            assert!(!valid("browser.network.list", "filter", filter));
        }
        let fill = Tool::from_wire("browser.fill").unwrap();
        let write = |text| {
            fill.validate(&named(&[
                ("tab", "tab_a"),
                ("ref", "ref-1"),
                ("text", text),
            ]))
        };
        assert!(write("").is_ok());
        assert!(write("Gdańsk").is_ok());
        assert!(write(&"a".repeat(8193)).is_err());
    }
}
