//! The notification plugin's startup script replaces window.Notification and
//! asks for permission. Only the shell should receive it, never a Browser tab.
use tauri::{
    AppHandle, Wry,
    ipc::Invoke,
    plugin::{Plugin, TauriPlugin},
};

struct Native(TauriPlugin<Wry>);

pub fn native() -> impl Plugin<Wry> {
    Native(tauri_plugin_notification::init())
}

// Keep the plugin's native state, permissions and command dispatch. The default
// Plugin implementation contributes no global webview initialization script.
impl Plugin<Wry> for Native {
    fn name(&self) -> &'static str {
        self.0.name()
    }

    fn initialize(
        &mut self,
        app: &AppHandle,
        config: serde_json::Value,
    ) -> Result<(), Box<dyn std::error::Error>> {
        self.0.initialize(app, config)
    }

    fn extend_api(&mut self, invoke: Invoke<Wry>) -> bool {
        self.0.extend_api(invoke)
    }
}

pub fn shell_script(label: &str) -> String {
    if label != "pake" {
        return String::new();
    }
    tauri_plugin_notification::init::<Wry>()
        .initialization_script()
        .unwrap_or_default()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn only_the_shell_gets_the_original_notification_script() {
        let original = tauri_plugin_notification::init::<Wry>();
        let plugin = native();
        assert_eq!(plugin.name(), original.name());
        assert!(plugin.initialization_script_2().is_none());
        let script = original.initialization_script().unwrap();
        assert!(script.contains("is_permission_granted"));
        assert_eq!(shell_script("pake"), script);
        assert!(shell_script("vis-browser-child").is_empty());
        assert!(shell_script("private-links").is_empty());
    }
}
