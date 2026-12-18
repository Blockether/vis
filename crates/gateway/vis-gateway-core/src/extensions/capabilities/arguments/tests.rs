use super::super::{Boundary, Delegation, Installation, Limits, tests::fixture};
use super::*;
use serde_json::json;
use std::num::NonZeroU64;

fn policy(test: impl FnOnce(Descriptor<'_>)) {
    fixture(|d, _, _| {
        let schema = json!({"type":"object","properties":{
            "mode":{"x-vis-aliases":["m"]},"other":{},
            "options":{"type":"object","properties":{
                "root":{"x-vis-aliases":["path"]},"text":{},"path":{}
            }},
            "rows":{"type":"array","items":{"type":"object","properties":{"id":{}}}}
        }});
        let fields = Fields::from([
            ("mode".into(), Argument::Fixed(json!("read"))),
            (
                "options".into(),
                Argument::Object(Fields::from([
                    ("root".into(), Argument::Fixed(json!("private"))),
                    ("text".into(), Argument::CallerScalar),
                ])),
            ),
            (
                "rows".into(),
                Argument::Array(Box::new(Argument::Object(Fields::from([(
                    "id".into(),
                    Argument::CallerScalar,
                )])))),
            ),
        ]);
        test(Descriptor {
            arguments: &fields,
            input_schema: schema.as_object().unwrap(),
            limits: Limits {
                input_bytes: NonZeroU64::new(512).unwrap(),
                ..d.limits
            },
            ..d
        });
    });
}

#[test]
fn merges_only_disjoint_named_inputs() {
    policy(|d| {
        let args = d
            .bind_arguments(br#"{"options":{"text":"hi"},"rows":[{"id":1.25}]}"#)
            .unwrap();
        assert_eq!(
            Value::Object(args),
            json!({"mode":"read","options":{"root":"private","text":"hi"},"rows":[{"id":1.25}]})
        );
        assert_eq!(
            d.bind_arguments(b"{}").unwrap()["options"],
            json!({"root":"private"})
        );
        let tiny = Descriptor {
            limits: Limits {
                input_bytes: NonZeroU64::new(2).unwrap(),
                ..d.limits
            },
            ..d
        };
        assert!(tiny.bind_arguments(b"{}").is_none());
        assert!(d.bind_arguments(&[b' '; 513]).is_none());
    });
}

#[test]
fn rejects_overrides_aliases_duplicates_and_unknown_keys_at_every_level() {
    policy(|d| {
        for raw in [
            r#"{"mode":"read"}"#,
            r#"{"m":"write"}"#,
            r#"{"other":null}"#,
            r#"{"options":{"root":null}}"#,
            r#"{"options":{"path":1}}"#,
            r#"{"options.root":"x"}"#,
            r#"{"options":null}"#,
            r#"{"options":{"text":{"root":0}}}"#,
            r#"{"options":{"text":[0]}}"#,
            r#"{"rows":[{"id":1},{"id":2,"other":0}]}"#,
            r#"{"rows":[{"id":0,"id":1}]}"#,
            r#"{"options":{},"options":{}}"#,
            r#"{"options":{"text":1,"te\u0078t":2}}"#,
            r#"{"options":{"text":{"$serde_json::private::Number":"42"}}}"#,
            r#"{"args":[],"kwargs":{}}"#,
            "[]",
            "{} {}",
        ] {
            assert!(d.bind_arguments(raw.as_bytes()).is_none(), "{raw}");
        }
    });
}

#[test]
fn stale_approval_and_conflicting_policy_are_rejected() {
    policy(|d| {
        let grant = Delegation {
            reviewed: d,
            boundary: Boundary::SameUserLocal,
            require_jail: false,
        };
        let changed = Fields::from([("mode".into(), Argument::Fixed(json!("write")))]);
        let installation = Installation {
            reviewed: d.manifest,
            approved_host_permissions: d.manifest.requested_host_permissions,
        };
        let plan = |active: Descriptor<'_>| {
            active.isolation(
                Some(&installation),
                Some(&grant),
                grant.boundary,
                true,
                true,
            )
        };
        assert!(plan(d).is_some());
        assert!(
            plan(Descriptor {
                arguments: &changed,
                ..d
            })
            .is_none()
        );
        for fields in [
            Fields::from([("m".into(), Argument::CallerScalar)]),
            Fields::from([(
                "options".into(),
                Argument::Object(Fields::from([("path".into(), Argument::CallerScalar)])),
            )]),
            Fields::from([(
                "rows".into(),
                Argument::Array(Box::new(Argument::Fixed(json!(1)))),
            )]),
        ] {
            assert!(
                Descriptor {
                    arguments: &fields,
                    ..d
                }
                .bind_arguments(b"{}")
                .is_none()
            );
        }
    });
}
