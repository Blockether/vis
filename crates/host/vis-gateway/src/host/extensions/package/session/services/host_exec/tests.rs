use super::*;
use crate::host::extensions::{approval, package::Scratch};
use serde_json::json;

fn reviewed() -> (Scratch, Approved, Vec<Value>) {
    let (_, root) = crate::host::runtime::scratch::create("vis-host-exec-").unwrap();
    let scratch = Scratch(root.clone());
    let declaration = json!({"unjailed":[{"name":"cat","reason":"Read the fixture."}]});
    let rows = approval::review_unjailed(&declaration).unwrap();
    let allowed = approval::unjailed_receipt(&declaration, &json!({"unjailed":rows})).unwrap();
    let approved = Approved::new(allowed, root.clone(), root).unwrap();
    (scratch, approved, rows)
}

#[test]
fn runs_an_approved_executable_outside_the_worker() {
    let (_scratch, approved, rows) = reviewed();
    let pin = &approved.programs["cat"];
    assert!(pin.path.is_absolute());
    assert_eq!(
        rows[0]["sha256"],
        approval::executable(&pin.path).unwrap().1
    );
    std::fs::write(
        approved.cwd.join("secret fixture"),
        "file outside the worker jail",
    )
    .unwrap();
    let answer = call(
        Some(&approved),
        json!({"name":"cat","args":["secret fixture","-"],"stdin":"; echo literal"}),
        &CallbackCancel::default(),
    );
    let HostResult::Value { value } = answer else {
        panic!("{answer:?}")
    };
    assert_eq!(
        value["stdout"],
        "file outside the worker jail; echo literal"
    );
    assert_eq!(value["exit_code"], 0);
    assert_eq!(value["path"], rows[0]["path"]);
}

#[test]
fn refuses_changed_digest_undeclared_name_and_unreviewed_worker() {
    let (_scratch, mut approved, _) = reviewed();
    for (authority, name, text) in [
        (None, "cat", "Only installed"),
        (Some(&approved), "echo", "not declared and approved"),
    ] {
        let answer = call(authority, json!({"name":name}), &CallbackCancel::default());
        assert!(matches!(answer, HostResult::Error { error, .. } if error.contains(text)));
    }
    approved.programs.get_mut("cat").unwrap().sha256 = "0".repeat(64);
    let answer = call(
        Some(&approved),
        json!({"name":"cat"}),
        &CallbackCancel::default(),
    );
    assert!(matches!(answer, HostResult::Error { error, .. } if error.contains("Reinstall")));
}

#[test]
fn times_out_and_cancels_a_running_host_program() {
    let (_scratch, mut approved, _) = reviewed();
    let declaration = json!({"unjailed":[{"name":"sleep","reason":"Check process cleanup."}]});
    approved.programs = approval::unjailed_receipt(
        &declaration,
        &json!({"unjailed":approval::review_unjailed(&declaration).unwrap()}),
    )
    .unwrap();
    let answer = call(
        Some(&approved),
        json!({"name":"sleep","args":["30"],"timeout_ms":20}),
        &CallbackCancel::default(),
    );
    assert!(matches!(answer, HostResult::Error { error, .. } if error.contains("timed out")));
    let cancel = CallbackCancel::default();
    std::thread::scope(|scope| {
        let copy = cancel.clone();
        scope.spawn(move || {
            std::thread::sleep(std::time::Duration::from_millis(40));
            copy.cancel();
        });
        let answer = call(
            Some(&approved),
            json!({"name":"sleep","args":["30"]}),
            &cancel,
        );
        assert!(matches!(
            answer,
            HostResult::Error {
                cancelled: Some(true),
                ..
            }
        ));
    });
}
