//! A client writes the files of a turn request, and the queue stores them.

use serde_json::json;
use vis_contract::gateway::{AttachmentAudience, RequestFile};

#[test]
fn a_file_keeps_each_field_that_fits() {
    let good = json!({"filename":"a.wav","media_type":"audio/wav","kind":"file","size":3,
        "reference":"clip","native_input":true,"base64":"AQID","audience":"user",
        "origin":{"author":"Bob","delivery":"d1","version":1}});
    let file: RequestFile = serde_json::from_value(good.clone()).unwrap();
    assert_eq!(json!(file), good);

    let mut odd = good.clone();
    odd["size"] = json!("3");
    odd["origin"] = json!("Bob");
    odd["audience"] = json!("nobody");
    odd["upload_id"] = json!("old");
    let file: RequestFile = serde_json::from_value(odd).unwrap();
    let mut kept = good;
    for key in ["size", "origin", "audience"] {
        kept.as_object_mut().unwrap().remove(key);
    }
    assert_eq!(json!(file), kept);

    let hidden: RequestFile = serde_json::from_value(json!({"audience":"model"})).unwrap();
    assert_eq!(hidden.audience, Some(AttachmentAudience::Model));
    assert!(serde_json::from_value::<RequestFile>(json!("a.wav")).is_err());
}
