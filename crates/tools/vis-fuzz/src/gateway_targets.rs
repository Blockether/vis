//! FUZZ-03A targets: the capability argument binder and the artifact
//! snapshots. The budgets come from the FUZZ-01 pilot. The binder returns a
//! bound map or None. The artifact code accepts a snapshot only for a valid
//! publisher, name, media type and length, and a descriptor only for exactly
//! its bytes. Each target asserts a property of every accepted input and
//! lets no malformed input panic.

use crate::budget::MAX_INPUT_BYTES;
use std::collections::BTreeSet;
use std::num::NonZeroU64;

use serde_json::{Map, Value, json};
use vis_gateway_core::council::artifact::Snapshot;
use vis_gateway_core::extensions::capabilities::arguments::{Argument, Fields};
use vis_gateway_core::extensions::capabilities::{
    Descriptor, Effects, Execution, Limits, Manifest, Provider,
};
use vis_gateway_core::extensions::packages::{Key, Scope};
use vis_gateway_core::membership::Actor;

/// The reviewed operation under test: its argument table, input and output
/// schemas and manifest. Every field but the argument table, the input schema
/// and the input limit has the value it has in the crate's own test fixture.
struct Fixture {
    fields: Fields,
    schema: Map<String, Value>,
    output: Map<String, Value>,
    permissions: BTreeSet<String>,
    package: Key,
}

impl Fixture {
    fn under_test() -> Self {
        let (fields, schema) = table();
        Self {
            fields,
            schema,
            output: Map::new(),
            permissions: BTreeSet::new(),
            package: Key {
                scope: Scope::Global,
                runtime: "test-runtime".into(),
                name: "example".into(),
            },
        }
    }

    /// The operation with the given input length limit, bound to this fixture.
    fn descriptor(&self, input_bytes: u64) -> Descriptor<'_> {
        let manifest = Manifest {
            provider: Provider {
                gateway: "local",
                owner: "alice",
                package: &self.package,
            },
            version: "1.0.0",
            sha256: [1; 32],
            requested_host_permissions: &self.permissions,
        };
        Descriptor {
            export_id: "notes",
            manifest,
            operation: "append",
            arguments: &self.fields,
            input_schema: &self.schema,
            output_schema: &self.output,
            limits: Limits {
                input_bytes: NonZeroU64::new(input_bytes).unwrap_or(NonZeroU64::MIN),
                output_bytes: NonZeroU64::MIN,
                timeout_ms: NonZeroU64::MIN,
                calls: NonZeroU64::MIN,
                concurrent_calls: NonZeroU64::MIN,
            },
            effects: Effects::MayWrite,
            execution: Execution::Direct,
            deterministic: false,
            idempotent: false,
        }
    }
}

/// The argument table and input schema of the crate's own test: a fixed
/// scalar, a fixed value and a caller scalar inside one object, an array of
/// objects with a caller scalar, and two aliases.
#[expect(
    clippy::disallowed_macros,
    reason = "The fixture describes an open JSON Schema, not a wire object"
)]
#[expect(
    clippy::expect_used,
    reason = "The literal schema above the assertion is always an object"
)]
fn table() -> (Fields, Map<String, Value>) {
    let fields = Fields::from([
        ("mode".into(), Argument::Fixed(Value::from("read"))),
        (
            "options".into(),
            Argument::Object(Fields::from([
                ("root".into(), Argument::Fixed(Value::from("private"))),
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
    let schema = json!({
        "type": "object",
        "properties": {
            "mode": {"x-vis-aliases": ["m"]},
            "other": {},
            "options": {
                "type": "object",
                "properties": {
                    "root": {"x-vis-aliases": ["path"]},
                    "text": {},
                    "path": {}
                }
            },
            "rows": {
                "type": "array",
                "items": {"type": "object", "properties": {"id": {}}}
            }
        }
    });
    (
        fields,
        schema.as_object().expect("schema is an object").clone(),
    )
}

/// Capability arguments. The first two bytes set the descriptor's input limit
/// from 1 to 65 536 bytes; the rest of the input is the raw argument object.
pub fn cap_arguments(data: &[u8]) {
    let Some((head, raw)) = data.split_first_chunk::<2>() else {
        return;
    };
    let limit = u64::from(u16::from_be_bytes(*head)).saturating_add(1);
    let fixture = Fixture::under_test();
    let pinned = fixture.descriptor(limit);
    let size = |args: &Map<String, Value>| {
        serde_json::to_vec(args).map_or(u64::MAX, |bytes| {
            u64::try_from(bytes.len()).unwrap_or(u64::MAX)
        })
    };
    if let Some(bound) = pinned.bind_arguments(raw) {
        // The binder returns a map within the limit, and a caller scalar is
        // never an array or an object. Binding the same bytes again gives the
        // same map.
        assert!(
            size(&bound) <= limit,
            "bound arguments are over the input limit"
        );
        assert_scalar(&bound, "options", "text");
        for row in bound
            .get("rows")
            .and_then(Value::as_array)
            .into_iter()
            .flatten()
        {
            if let Some(id) = row.get("id") {
                assert_scalar_value(id);
            }
        }
        assert_eq!(
            pinned.bind_arguments(raw).as_ref(),
            Some(&bound),
            "binding is not deterministic"
        );
    }
    let max_bytes = u64::try_from(MAX_INPUT_BYTES).unwrap_or(u64::MAX);
    let full = fixture.descriptor(max_bytes);
    if let Some(bound) = full.bind_arguments(raw) {
        assert!(
            size(&bound) <= max_bytes,
            "bound arguments are over the harness limit"
        );
    }
}

fn assert_scalar(args: &Map<String, Value>, object: &str, key: &str) {
    if let Some(value) = args.get(object).and_then(|value| value.get(key)) {
        assert_scalar_value(value);
    }
}

fn assert_scalar_value(value: &Value) {
    assert!(
        !value.is_array() && !value.is_object(),
        "a caller scalar bound a compound value"
    );
}

/// Artifact snapshots. The input is three length-prefixed segments: the name,
/// the media type and the bytes of the first snapshot. What follows is the
/// bytes of the proposed successor. The publisher is the verified local user.
#[expect(
    clippy::expect_used,
    reason = "The first revision is one and always has a successor"
)]
pub fn artifact_manifest(data: &[u8]) {
    let mut rest = data;
    let Some(name) = take(&mut rest) else {
        return;
    };
    let Some(media_type) = take(&mut rest) else {
        return;
    };
    let Some(bytes) = take(&mut rest) else {
        return;
    };
    let name = String::from_utf8_lossy(name);
    let media_type = String::from_utf8_lossy(media_type);
    let alice = Actor::User {
        audience: "local",
        subject: "alice",
    };
    let Some(first) = Snapshot::first("local", alice, &name, &media_type, bytes) else {
        return;
    };
    check(&first, &name, &media_type, bytes, NonZeroU64::MIN);
    check_content(&first, bytes, rest);

    // The same user proposes the successor, which keeps the name and the
    // publisher and takes the next revision.
    let next_revision = first
        .descriptor()
        .revision()
        .checked_add(1)
        .expect("revision one has a successor");
    if let Some(next) = first.next(alice, &media_type, rest) {
        check(&next, &name, &media_type, rest, next_revision);
    }
    // Another user, or this user at another gateway, proposes nothing.
    let bob = Actor::User {
        audience: "local",
        subject: "bob",
    };
    assert!(
        first.next(bob, &media_type, rest).is_none(),
        "another user proposed a snapshot"
    );
    let elsewhere = Actor::User {
        audience: "other",
        subject: "alice",
    };
    assert!(
        first.next(elsewhere, &media_type, rest).is_none(),
        "another gateway proposed a snapshot"
    );
    assert!(
        Snapshot::first("local", elsewhere, "report.csv", "text/csv", b"x").is_none(),
        "a user of another gateway started a snapshot"
    );
}

fn check_content(first: &Snapshot, bytes: &[u8], rest: &[u8]) {
    // The descriptor verifies its own bytes and no other bytes: not the
    // proposed successor when it differs, not the same bytes with one byte
    // changed, shortened by one byte or extended by one byte.
    let descriptor = first.descriptor();
    assert!(
        rest == bytes || !descriptor.verifies(rest),
        "the descriptor verified other bytes"
    );
    if let Some(byte) = bytes.first() {
        let mut changed = bytes.to_vec();
        if let Some(head) = changed.first_mut() {
            *head ^= 1;
        }
        assert!(
            !descriptor.verifies(&changed),
            "the descriptor verified changed bytes"
        );
        let mut shorter = bytes.to_vec();
        shorter.pop();
        assert!(
            !descriptor.verifies(&shorter),
            "the descriptor verified shorter bytes"
        );
        let mut longer = bytes.to_vec();
        longer.push(*byte);
        assert!(
            !descriptor.verifies(&longer),
            "the descriptor verified longer bytes"
        );
    }
}

/// Take one length-prefixed segment. A truncated segment ends the input.
fn take<'a>(rest: &mut &'a [u8]) -> Option<&'a [u8]> {
    let (len, tail) = rest.split_first_chunk::<2>()?;
    let (segment, tail) = tail.split_at_checked(usize::from(u16::from_be_bytes(*len)))?;
    *rest = tail;
    Some(segment)
}

/// An accepted snapshot describes exactly its own bytes under the accepted
/// name, media type, publisher and revision.
fn check(snapshot: &Snapshot, name: &str, media_type: &str, bytes: &[u8], revision: NonZeroU64) {
    let descriptor = snapshot.descriptor();
    assert!(
        descriptor.verifies(snapshot.bytes()),
        "an accepted snapshot does not verify"
    );
    assert_eq!(
        snapshot.bytes(),
        bytes,
        "an accepted snapshot changed its bytes"
    );
    assert_eq!(
        descriptor.size(),
        bytes.len(),
        "an accepted size differs from its bytes"
    );
    assert_eq!(
        descriptor.name(),
        name,
        "an accepted name differs from its input"
    );
    assert_eq!(
        descriptor.media_type(),
        media_type,
        "an accepted media type differs from its input"
    );
    assert_eq!(
        descriptor.publisher(),
        ("local", "alice"),
        "an accepted publisher differs"
    );
    assert_eq!(
        descriptor.revision(),
        revision,
        "an accepted revision is not the expected one"
    );
}
