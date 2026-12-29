use super::tests::{Ids, TestFile, TestPolicy, args, call, caller};
use super::*;
use base64::{Engine as _, engine::general_purpose::STANDARD};
use vis_codec::lock::Lock;
use vis_contract::turns::TurnAttachmentSource;
use vis_testkit::{assert_schema, load_fixture};

#[derive(Default)]
struct Store(Lock<Vec<(String, PendingFile, Vec<u8>)>>);
impl Attachments for Store {
    fn classify(&self, name: &str, _: &[u8], explicit: Option<&str>) -> MediaInfo {
        let csv = name.ends_with(".csv");
        MediaInfo {
            media_type: explicit
                .unwrap_or(if csv { "text/csv" } else { "text/plain" })
                .into(),
            viewer_document: false,
            human_only: csv,
        }
    }
    fn record(
        &self,
        caller: &Caller,
        draft: AttachmentDraft,
    ) -> Result<(SessionFile, Option<String>), Error> {
        let mut rows = self.0.lock();
        let filename = Some(draft.filename);
        let owned = rows.iter().filter(|(owner, _, _)| owner == &caller.session);
        let same = owned
            .clone()
            .filter(|(_, row, _)| row.file.filename == filename);
        let (position, version) = (owned.count() as i64, same.count() as i64 + 1);
        let AttachmentData::Bytes(bytes) = draft.data else {
            unreachable!()
        };
        let row = PendingFile {
            file: FileRow {
                id: format!("a{position}"),
                source: TurnAttachmentSource::Tool,
                filename,
                version,
                media_type: draft.media_type,
                kind: draft.kind,
                size: bytes.len() as i64,
                position,
                turn_id: "turn".into(),
            },
            tool_call_id: "call".into(),
            is_pending: true,
            audience: draft.audience,
            reference: None,
        };
        rows.push((caller.session.clone(), row.clone(), bytes));
        Ok((SessionFile::Pending(row), Some("Attachment".into())))
    }
    fn rows(&self, caller: &Caller, outside: bool) -> Result<Vec<SessionFile>, Error> {
        Ok(self
            .0
            .lock()
            .iter()
            .filter(|(owner, _, _)| !outside && owner == &caller.session)
            .map(|(_, row, _)| SessionFile::Pending(row.clone()))
            .collect())
    }
    fn bytes(&self, caller: &Caller, id: &str) -> Result<Option<Vec<u8>>, Error> {
        Ok(self
            .0
            .lock()
            .iter()
            .find(|(owner, row, _)| owner == &caller.session && row.file.id == id)
            .map(|(_, _, b)| b.clone()))
    }
    fn reinspect(&self, _: &Caller, _: &str) -> Result<bool, Error> {
        Ok(false)
    }
    fn app(&self, _: &Caller, request: &Value) -> Result<Value, Error> {
        assert_schema("view", "live_view", &request["view"]);
        Ok(request["view"].clone())
    }
}

fn held(bytes: &[u8]) -> Value {
    json!({"__vis_bytes__":STANDARD.encode(bytes)})
}

/// The fixture names the keys that every host gives. It writes each id as `<id>`.
fn assert_file(row: &Value, expected: &Value) {
    for (key, wanted) in expected.as_object().unwrap() {
        if key == "id" {
            assert!(row[key].is_string());
        } else {
            assert_eq!(&row[key], wanted, "{key}");
        }
    }
}

/// A wrong call has one answer at each door: the kind and the text of the error.
#[test]
fn a_session_door_answers_a_wrong_call_with_its_error() {
    let ids = Ids::default();
    let store = Store::default();
    let file = TestFile(Lock::new(Vec::new()), None);
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_attachments(&store);
    let session = caller("doors");
    let mut error = |door, args| {
        let mut reply = call(&mut tools, &session, door, args, Value::Null);
        reply["__vis_file_error__"].take()
    };
    assert_eq!(
        error("__vis_attach_page__", json!([{"base64":"!"}])),
        json!({"kind":"ValueError","message":"attach: invalid base64."})
    );
    for (door, verb) in [
        ("__vis_get_attachment__", "get_attachment"),
        ("__vis_read_attachment__", "read_attachment"),
        ("__vis_reinspect_attachment__", "show_attachment"),
    ] {
        assert_eq!(
            error(door, json!(["a", [1]])),
            json!({"kind":"TypeError","message":format!("{verb}: version must be an integer, got [1]")})
        );
    }
}

#[test]
fn attachment_fixture_validates_normalization_and_readers() {
    let source = load_fixture("attachment-verbs");
    let expected = |i: usize| &source["cases"][i]["expect"];
    let ids = Ids::default();
    let store = Store::default();
    let file = TestFile(Lock::new(Vec::new()), None);
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_attachments(&store);
    let session = caller("attach");
    let result = call(
        &mut tools,
        &session,
        "attach",
        json!([held(b"a,b\n1,2\n"), "totals.csv"]),
        json!({"label":"Totals"}),
    );
    assert_file(&result["value"], &expected(0)["value"]);
    for (i, request) in [
        (
            3,
            args(json!([held(b"x\n"), "n.bin"]), json!({"media_type":5})),
        ),
        (
            5,
            args(json!([held(b"x\n"), "n.txt"]), json!({"name":"m.txt"})),
        ),
    ] {
        let Some(HostResult::Value { value }) = tools.call(&session, "attach", request) else {
            panic!("attach error envelope expected");
        };
        assert_eq!(
            value["__vis_file_error__"],
            json!({"kind":expected(i)["error"],"message":expected(i)["message"]})
        );
    }
    let fresh = caller("fresh-attach");
    for bytes in [b"one\n".as_slice(), b"two!\n"] {
        call(
            &mut tools,
            &fresh,
            "attach",
            json!([held(bytes), "n.txt"]),
            Value::Null,
        );
    }
    for (i, v) in [(10, 1), (11, -2)] {
        let row = call(
            &mut tools,
            &fresh,
            "get_attachment",
            json!(["n.txt", v]),
            Value::Null,
        );
        assert_file(&row, &expected(i)["value"]);
    }
    let read = call(
        &mut tools,
        &fresh,
        "__vis_read_attachment__",
        json!(["n.txt", -2]),
        Value::Null,
    );
    let bytes = STANDARD.decode(read.as_str().unwrap()).unwrap();
    assert_eq!(
        json!({"text":String::from_utf8(bytes).unwrap()}),
        expected(19)["value"]
    );
    let listed = call(
        &mut tools,
        &fresh,
        "list_attachments",
        json!([]),
        Value::Null,
    );
    let rows = listed
        .as_array()
        .unwrap()
        .iter()
        .map(|r| json!([r["filename"], r["version"], r["size"]]))
        .collect::<Vec<_>>();
    assert_eq!(json!({"rows":rows}), expected(23)["value"]);
    let Some(HostResult::Error { error, .. }) = tools.call(
        &fresh,
        "show_attachment",
        args(json!(["n.txt"]), Value::Null),
    ) else {
        panic!("show must refuse text");
    };
    assert_eq!(error, expected(21)["message"].as_str().unwrap());
}

#[test]
fn attach_takes_each_keyword_once_under_any_spelling() {
    let ids = Ids::default();
    let store = Store::default();
    let file = TestFile(Lock::new(Vec::new()), None);
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_attachments(&store);
    let mut attach = |options: Value| {
        let args = json!([held(b"x")]);
        let mut reply = call(&mut tools, &caller("spelled"), "attach", args, options);
        let error = reply["__vis_file_error__"]["message"].take();
        (reply["value"]["filename"].take(), error)
    };
    // A null counts as absent.
    let (name, error) = attach(json!({"filename":null,"fname":null,"file-name":"a.txt"}));
    assert_eq!((name, error), (json!("a.txt"), Value::Null));
    let twice = "attach: filename named twice, as 'name' and as 'filename' - pass one.";
    assert_eq!(attach(json!({"name":"b","filename":"a"})).1, twice);
    // No number is so large that it hides a mistake.
    let huge: Value = serde_json::from_str("36893488147419103232").unwrap();
    assert_eq!(
        attach(json!({"title":huge})).1,
        "attach: label must be a string."
    );
    let (_, error) = attach(json!({"size":huge}));
    assert!(
        error
            .as_str()
            .unwrap()
            .starts_with("attach: no keyword 'size'.")
    );
}

#[test]
fn a_model_only_table_stays_private_and_can_be_read() {
    let ids = Ids::default();
    let store = Store::default();
    let file = TestFile(Lock::new(Vec::new()), None);
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_attachments(&store);
    let session = caller("model-table");
    let bytes = b"a,b\n1,2\n";
    let captured = call(
        &mut tools,
        &session,
        "attach",
        json!([held(bytes), "private.csv"]),
        json!({"audience":"model", "media_type":"Text/CSV; charset=utf-8"}),
    );
    assert!(captured["__vis_print__"].is_null());
    assert_eq!(captured["value"]["audience"], "model");
    let row = call(
        &mut tools,
        &session,
        "__vis_get_attachment__",
        json!(["private.csv"]),
        Value::Null,
    );
    assert_eq!(row["media_type"], "Text/CSV; charset=utf-8");
    assert_eq!(row["is_pending"], true);
    assert_eq!(row["audience"], "model");
    assert!(row.get("media-type").is_none());
    let result = call(
        &mut tools,
        &session,
        "__vis_read_attachment__",
        json!(["private.csv"]),
        Value::Null,
    );
    assert_eq!(STANDARD.decode(result.as_str().unwrap()).unwrap(), bytes);
}

#[test]
fn app_bridge_preserves_live_view_contract() {
    let fixture = load_fixture("live-primitives");
    let view = &fixture;
    let ids = Ids::default();
    let file = TestFile(Lock::new(Vec::new()), None);
    let store = Store::default();
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_attachments(&store);
    let reply = call(
        &mut tools,
        &caller("app"),
        "__vis_attach_page__",
        json!([{"app":{"op":"open","view":view}}]),
        Value::Null,
    );
    assert_eq!(&reply["value"], view);
}

#[cfg(all(feature = "native", any(unix, windows)))]
#[test]
fn visualize_stores_user_only_versions_through_the_attachment_door() {
    use vis_guest::native::session_arguments;

    let ids = Ids::default();
    let file = TestFile(Lock::new(Vec::new()), None);
    let store = Store::default();
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_attachments(&store);
    let owner = caller("visualize");
    for version in 1..=2 {
        let html = format!("<p>Próba {version}</p>");
        let input = json!({"html":html});
        let (door, args, _) =
            session_arguments("session.visualize", input.as_object().unwrap().clone()).unwrap();
        let reply = call(
            &mut tools,
            &owner,
            door.unwrap(),
            Value::Array(args),
            Value::Null,
        );
        let row = &reply["value"];
        assert_eq!(row["filename"], "preview.visualize.html");
        assert_eq!(row["audience"], "user");
        assert_eq!(row["media_type"], "text/html");
        assert_eq!(row["version"], version);
        let id = row["id"].as_str().unwrap();
        assert_eq!(store.bytes(&owner, id).unwrap().unwrap(), html.as_bytes());
    }
}
