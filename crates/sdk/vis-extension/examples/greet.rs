use serde::Deserialize;
use vis_extension::{CallContext, Extension, ExtensionArgs, Result, tool};

#[derive(Deserialize, ExtensionArgs)]
struct Greet {
    /// Name to greet.
    name: String,
    #[serde(default, alias = "uppercase")]
    is_uppercase: bool,
}

#[tool(id = "greet", label = "Greet a person")]
#[expect(
    clippy::unused_async,
    reason = "Tool handlers use the same async interface whether or not they call the host."
)]
async fn greet(cx: &CallContext, args: Greet) -> Result<String> {
    cx.check_cancelled()?;
    let message = format!("Hello, {}!", args.name);
    Ok(if args.is_uppercase {
        message.to_uppercase()
    } else {
        message
    })
}

fn main() -> Result<()> {
    let extension = Extension::new().tool(greet);
    #[cfg(feature = "manifest")]
    if vis_extension::manifest::command(
        &extension,
        serde_json::json!({
            "contract_version": 2,
            "name": "greet", "description": "A small example of a Vis extension.",
            "implementations": {"native": "bin/greet"},
        }),
        "vis-extension.json",
    )? {
        return Ok(());
    }
    vis_extension::serve(extension)
}
