//! Windows has no host program backend, even for an otherwise valid receipt.
use super::*;
use crate::host::extensions::{
    approval,
    package::{Scratch, manifest::declared},
};
use serde_json::json;
use vis_contract::env::Var;

fn check_refusal(background: bool) {
    let (_, root) = crate::host::runtime::scratch::create("vis-host-exec-").unwrap();
    let _scratch = Scratch(root.clone());
    let cmd = PathBuf::from(std::env::var_os(Var::SystemRoot).unwrap()).join("System32/cmd.exe");
    let (path, sha256, size) = approval::executable_pin(&cmd).unwrap();
    let args = ["/d", "/c", "mkdir", "started"];
    // Prove the same command can leave a marker in this directory.
    let status = std::process::Command::new(&path)
        .args(args)
        .current_dir(&root)
        .status()
        .unwrap();
    assert!(status.success());
    std::fs::remove_dir(root.join("started")).unwrap();
    let request = json!({"name":"cmd.exe","args":args,"cwd":root});
    let cancel = CallbackCancel::default();
    for jail in [true, false] {
        let reason = "Create the test marker.";
        let declaration = declared(json!({"permissions":{"executables":{
            "cmd.exe":{"reason":reason,"jail":jail,"background":background}
        }}}));
        let error = approval::review_executables(&declaration).unwrap_err();
        assert_eq!(
            error.to_string(),
            "Extension host programs are not supported on this platform."
        );

        // A pre-existing pin must not enable execution if review was skipped.
        let pins: Vec<approval::Program> = serde_json::from_value(json!([{
            "name":"cmd.exe","path":path,"sha256":sha256,"size":size,
            "reason":reason,"jail":jail,"background":background,
            "home":"private","env":[],"files":[],"display":false
        }]))
        .unwrap();
        let programs = approval::verify_executables(&declaration, &pins).unwrap();
        assert_eq!(programs.len(), 1);
        let approved = Approved::new(
            programs,
            root.clone(),
            Some(root.clone()),
            Some(root.clone()),
            None,
        );
        assert!(approved.is_none());
        for (authority, expected) in [
            (
                approved.as_ref(),
                "Only installed packages can use approved host programs.",
            ),
            (
                Some(&Approved {}),
                "Approved host programs are not supported on this platform.",
            ),
        ] {
            let result = call(authority, request.clone(), &cancel);
            assert!(matches!(result, HostResult::Error {
                error, error_data: None
            } if error == expected));
            assert!(root.read_dir().unwrap().next().is_none());
        }
    }
}

#[test]
fn refuses_foreground_without_side_effects() {
    check_refusal(false);
}

#[test]
fn refuses_background_without_side_effects() {
    check_refusal(true);
}
