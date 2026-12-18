use serde::Deserialize;
use vis_extension::{CallContext, Extension, ExtensionArgs, Result, tool};

#[derive(Deserialize, ExtensionArgs)]
struct Greet {
    /// Name to greet.
    name: String,
    #[serde(default, alias = "uppercase")]
    is_uppercase: bool,
    /// Wait for the host to cancel the call.
    #[serde(default)]
    wait_for_cancel: bool,
}

#[tool(id = "greet", label = "Greet a person")]
async fn greet(cx: &CallContext, args: Greet) -> Result<String> {
    if args.wait_for_cancel {
        cx.cancelled().await;
    }
    cx.check_cancelled()?;
    let message = format!("Hello, {}!", args.name);
    Ok(if args.is_uppercase {
        message.to_uppercase()
    } else {
        message
    })
}

fn main() -> Result<()> {
    let extension = Extension::new()
        .prompt("Use greet to say hello to a person by name.")
        .tool(greet);
    #[cfg(feature = "manifest")]
    if vis_extension::manifest::command(
        &extension,
        serde_json::json!({
            "contract_version": 2,
            "name": "greet", "description": "A small example of a Vis extension.",
            "version": "1.0.0", "category": "tools",
            "implementations": {"native": {"entry": format!("bin/greet{}", std::env::consts::EXE_SUFFIX), "protocol": {"min": 1, "max": 1}}},
        }),
        "vis-extension.json",
    )? {
        return Ok(());
    }
    vis_extension::serve(extension)
}
