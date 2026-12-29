use super::tests::{Ids, TestFile, TestPolicy, asked, call, caller, refused};
use super::*;
use base64::{Engine as _, engine::general_purpose::STANDARD};
use serde_json::{Value, json};
use vis_codec::lock::Lock;
use vis_contract::turns::TurnAttachmentSource;
use vis_guest::runtime::services::attachments::{FileRow, PendingFile, SessionFile};
use vis_testkit::load_fixture;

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
}

fn held(bytes: &[u8]) -> Value {
    json!({"base64":STANDARD.encode(bytes)})
}

/// The kind and the text of an error.
fn told(error: &Error) -> Value {
    json!({"kind":error.kind,"message":error.message})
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
    let mut error =
        |door: &str, args| told(&refused(&mut tools, &session, door, args, Value::Null));
    assert_eq!(
        error("session.attach", json!([{"base64":"!"}])),
        json!({"kind":"ValueError","message":"attach: invalid base64."})
    );
    for verb in ["get_attachment", "read_attachment", "show_attachment"] {
        assert_eq!(
            error(&format!("session.{verb}"), json!(["a", [1]])),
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
    let options = json!({"filename":"totals.csv","label":"Totals"});
    let request = json!([held(b"a,b\n1,2\n"), options]);
    let result = call(&mut tools, &session, "session.attach", request, Value::Null);
    assert_file(&result["value"], &expected(0)["value"]);
    for (i, options) in [
        (3, json!({"filename":"n.bin","media_type":5})),
        (5, json!({"filename":"n.txt","name":"m.txt"})),
    ] {
        let request = json!([held(b"x\n"), options]);
        let error = refused(&mut tools, &session, "session.attach", request, Value::Null);
        assert_eq!(
            told(&error),
            json!({"kind":expected(i)["error"],"message":expected(i)["message"]})
        );
    }
    let fresh = caller("fresh-attach");
    let mut ask = |service: &str, places| call(&mut tools, &fresh, service, places, Value::Null);
    for bytes in [b"one\n".as_slice(), b"two!\n"] {
        let request = json!([held(bytes), {"filename":"n.txt"}]);
        ask("session.attach", request);
    }
    for (i, v) in [(10, 1), (11, -2)] {
        let row = ask("session.get_attachment", json!(["n.txt", v]));
        assert_file(&row, &expected(i)["value"]);
    }
    let read = ask("session.read_attachment", json!(["n.txt", -2]));
    let bytes = STANDARD.decode(read.as_str().unwrap()).unwrap();
    assert_eq!(
        json!({"text":String::from_utf8(bytes).unwrap()}),
        expected(19)["value"]
    );
    let listed = ask("session.list_attachments", json!([]));
    let rows = listed
        .as_array()
        .unwrap()
        .iter()
        .map(|r| json!([r["filename"], r["version"], r["size"]]))
        .collect::<Vec<_>>();
    assert_eq!(json!({"rows":rows}), expected(23)["value"]);
    let show = "session.show_attachment";
    let error = refused(&mut tools, &fresh, show, json!(["n.txt"]), Value::Null);
    assert_eq!(error.message, expected(21)["message"].as_str().unwrap());
}

#[test]
fn attach_takes_each_keyword_once_under_any_spelling() {
    let ids = Ids::default();
    let store = Store::default();
    let file = TestFile(Lock::new(Vec::new()), None);
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_attachments(&store);
    let mut attach = |options: Value| {
        let request = json!([held(b"x"), options]);
        let (tools, session) = (&mut tools, caller("spelled"));
        match tools.call(&session, asked("session.attach", request, Value::Null)) {
            Ok(answer) => (json!(answer)["value"]["filename"].take(), Value::Null),
            Err(error) => (Value::Null, json!(error.message)),
        }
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
    let mut ask = |service: &str, places| call(&mut tools, &session, service, places, Value::Null);
    let bytes = b"a,b\n1,2\n";
    let options =
        json!({"filename":"private.csv","audience":"model","media_type":"Text/CSV; charset=utf-8"});
    let captured = ask("session.attach", json!([held(bytes), options]));
    assert!(captured["__vis_print__"].is_null());
    assert_eq!(captured["value"]["audience"], "model");
    let row = ask("session.get_attachment", json!(["private.csv"]));
    assert_eq!(row["media_type"], "Text/CSV; charset=utf-8");
    assert_eq!(row["is_pending"], true);
    assert_eq!(row["audience"], "model");
    assert!(row.get("media-type").is_none());
    let result = ask("session.read_attachment", json!(["private.csv"]));
    assert_eq!(STANDARD.decode(result.as_str().unwrap()).unwrap(), bytes);
}

#[test]
fn visualize_stores_user_only_versions_through_the_attachment_door() {
    let ids = Ids::default();
    let file = TestFile(Lock::new(Vec::new()), None);
    let store = Store::default();
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_attachments(&store);
    let owner = caller("visualize");
    for version in 1..=2 {
        let html = format!("<p>Próba {version}</p>");
        let reply = call(
            &mut tools,
            &owner,
            "session.visualize",
            json!([html]),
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
