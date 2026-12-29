//! A client writes the files of a turn request, and the queue stores them.

use serde_json::json;
use vis_contract::turns::{AttachmentAudience, RequestFile};

#[test]
fn a_file_has_only_the_fields_of_the_contract() {
    let good = json!({"filename":"a.wav","media_type":"audio/wav","kind":"file","size":3,
        "reference":"clip","native_input":true,"base64":"AQID","audience":"user",
        "origin":{"author":"Bob","delivery":"d1","version":1}});
    let file: RequestFile = serde_json::from_value(good.clone()).unwrap();
    assert_eq!(json!(file), good);

    for (key, wrong) in [
        ("size", json!("3")),
        ("origin", json!("Bob")),
        ("audience", json!("nobody")),
        ("other", json!(1)),
    ] {
        let mut odd = good.clone();
        odd[key] = wrong;
        assert!(serde_json::from_value::<RequestFile>(odd).is_err(), "{key}");
    }

    let hidden: RequestFile = serde_json::from_value(json!({"audience":"model"})).unwrap();
    assert_eq!(hidden.audience, Some(AttachmentAudience::Model));
    assert!(serde_json::from_value::<RequestFile>(json!("a.wav")).is_err());
}
