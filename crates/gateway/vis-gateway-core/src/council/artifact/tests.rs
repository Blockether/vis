use super::*;

const ALICE: Actor<'static> = Actor::User {
    audience: "east",
    subject: "alice",
};
const BOB: Actor<'static> = Actor::User {
    audience: "east",
    subject: "bob",
};
const WEST: Actor<'static> = Actor::User {
    audience: "west",
    subject: "alice",
};

#[test]
fn digest_covers_the_exact_bytes_not_publication_metadata() {
    let mut source = *b"abc";
    let original = Snapshot::first("east", ALICE, "żółć.txt", "text/plain", &source).unwrap();
    source.reverse();
    let d = original.descriptor();
    assert_eq!(
        d.digest(),
        &[
            0xba, 0x78, 0x16, 0xbf, 0x8f, 0x01, 0xcf, 0xea, 0x41, 0x41, 0x40, 0xde, 0x5d, 0xae,
            0x22, 0x23, 0xb0, 0x03, 0x61, 0xa3, 0x96, 0x17, 0x7a, 0x9c, 0xb4, 0x10, 0xff, 0x61,
            0xf2, 0x00, 0x15, 0xad,
        ]
    );
    assert_eq!(d.size(), 3);
    assert_eq!(d.name(), "żółć.txt");
    assert_eq!(d.media_type(), "text/plain");
    assert_eq!(d.publisher(), ("east", "alice"));
    assert_eq!(original.bytes(), b"abc");
    assert!(d.verifies(original.bytes()));
    for wrong in [source.as_slice(), b"ab", b"abc\0"] {
        assert!(!d.verifies(wrong));
    }
    let mut corrupt = d.clone();
    corrupt.digest[0] ^= 1;
    assert!(!corrupt.verifies(original.bytes()));
    let other =
        Snapshot::first("east", BOB, "other.bin", "application/octet-stream", b"abc").unwrap();
    assert_eq!(d.digest(), other.descriptor().digest());
    assert_ne!(d, other.descriptor());
}

#[test]
fn revisions_are_immutable_even_when_content_repeats() {
    let first = Snapshot::first("east", ALICE, "report", "text/plain", b"").unwrap();
    let second = first.next(ALICE, "application/json", b"{}").unwrap();
    let mut third = second.next(ALICE, "application/json", b"{}").unwrap();
    assert_eq!(first.descriptor().revision().get(), 1);
    assert_eq!(second.descriptor().revision().get(), 2);
    assert_eq!(third.descriptor().revision().get(), 3);
    assert_ne!(first.descriptor().digest(), second.descriptor().digest());
    assert_eq!(second.descriptor().digest(), third.descriptor().digest());
    assert_eq!(first.bytes(), b"");
    drop(first);
    assert_eq!(second.bytes(), b"{}");
    third.descriptor.revision = NonZeroU64::MAX;
    assert!(third.next(ALICE, "text/plain", b"more").is_none());
}

#[test]
fn publisher_is_a_verified_gateway_subject_not_a_session_or_operator() {
    let first = Snapshot::first("east", ALICE, "report", "text/plain", b"a").unwrap();
    for actor in [BOB, WEST, Actor::Unidentified, Actor::MachineOperator] {
        assert!(first.next(actor, "text/plain", b"b").is_none());
    }
    for actor in [WEST, Actor::Unidentified, Actor::MachineOperator] {
        assert!(Snapshot::first("east", actor, "report", "text/plain", b"a").is_none());
    }
    for bad in ["", " alice", "a\0b", &"x".repeat(MAX_ID + 1)] {
        for (audience, subject) in [("east", bad), (bad, "alice")] {
            assert!(
                Snapshot::first(
                    audience,
                    Actor::User { audience, subject },
                    "report",
                    "text/plain",
                    b"a"
                )
                .is_none()
            );
        }
    }
}

#[test]
fn no_paths_links_controls_or_device_names() {
    for name in [
        "",
        ".",
        "..",
        ".env",
        "../private",
        "/tmp/key",
        r"C:\dir\file",
        r"..\key",
        "vis-ref://secret",
        "https://east/v1/sessions/1",
        "a%2fb",
        "a:b",
        "a\0b",
        "a\nb",
        "a\u{202e}txt",
        " a",
        "a ",
        "a.",
        "nul",
        "Aux.txt",
        "PRN .txt",
        "con.tar.gz",
        "lpt1",
        "COM9.bin",
        "COM¹.txt",
    ] {
        assert!(
            Snapshot::first("east", ALICE, name, "text/plain", b"a").is_none(),
            "{name:?}"
        );
    }
}

#[test]
fn bounds_are_bytes_and_media_has_no_parameters() {
    let name = "ą".repeat(MAX_NAME / 2);
    let media = format!("a/{}", "b".repeat(MAX_MEDIA - 2));
    assert!(Snapshot::first("east", ALICE, &name, &media, b"a").is_some());
    assert!(Snapshot::first("east", ALICE, &format!("{name}b"), &media, b"a").is_none());
    for bad in [
        "",
        "text",
        "a/",
        "/json",
        "text/PLAIN",
        "text/*",
        "text/plain;charset=utf-8",
        "a/b/c",
        "a/b\r\nx",
        &format!("{media}b"),
    ] {
        assert!(Snapshot::first("east", ALICE, &name, bad, b"a").is_none());
    }
    let bytes = vec![0; MAX_BYTES + 1];
    assert!(Snapshot::first("east", ALICE, "large", "application/octet-stream", &bytes).is_none());
}
