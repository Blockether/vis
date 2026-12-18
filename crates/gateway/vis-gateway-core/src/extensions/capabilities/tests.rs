use super::*;
use crate::extensions::packages::Scope;

fn fixture(test: impl FnOnce(Descriptor<'_>, Installation<'_>, Delegation<'_>)) {
    let package = Key {
        scope: Scope::Global,
        runtime: "python".into(),
        name: "example".into(),
    };
    let permissions = BTreeSet::from(["read".to_owned()]);
    let manifest = Manifest {
        provider: Provider {
            gateway: "local",
            owner: "alice",
            package: &package,
        },
        version: "1.0.0",
        sha256: [1; 32],
        requested_host_permissions: &permissions,
    };
    let schema = Map::from_iter([("type".into(), Value::from("string"))]);
    let one = NonZeroU64::MIN;
    let descriptor = Descriptor {
        export_id: "notes",
        manifest,
        operation: "append",
        input_schema: &schema,
        output_schema: &schema,
        limits: Limits {
            input_bytes: one,
            output_bytes: one,
            timeout_ms: one,
            calls: one,
            concurrent_calls: one,
        },
        effects: Effects::MayWrite,
        direct: true,
        deterministic: false,
        idempotent: false,
    };
    test(
        descriptor,
        Installation {
            reviewed: manifest,
            approved_host_permissions: &permissions,
        },
        Delegation {
            reviewed: descriptor,
            boundary: Boundary::SameUserLocal,
            require_jail: false,
        },
    );
}

#[test]
fn only_same_user_local_can_opt_out_of_jail() {
    fixture(|d, install, mut grant| {
        for boundary in [
            Boundary::SameUserLocal,
            Boundary::OtherUserLocal,
            Boundary::Federated,
        ] {
            grant.boundary = boundary;
            for (configured, required) in
                [(false, false), (false, true), (true, false), (true, true)]
            {
                grant.require_jail = required;
                let plan = |available| {
                    d.isolation(
                        Some(&install),
                        Some(&grant),
                        boundary,
                        configured,
                        available,
                    )
                };
                if boundary == Boundary::SameUserLocal && !configured && !required {
                    assert_eq!(plan(false), Some(Isolation::LocalUnjailed));
                    assert_eq!(plan(true), Some(Isolation::LocalUnjailed));
                } else {
                    assert_eq!(plan(false), None);
                    assert_eq!(plan(true), Some(Isolation::Jailed));
                }
            }
        }
    });
}

#[test]
fn independent_approvals_and_exact_boundary_are_required() {
    fixture(|d, install, grant| {
        let local = Boundary::SameUserLocal;
        assert_eq!(d.isolation(None, Some(&grant), local, true, true), None);
        assert_eq!(d.isolation(Some(&install), None, local, true, true), None);
        assert_eq!(
            d.isolation(
                Some(&install),
                Some(&grant),
                Boundary::Federated,
                true,
                true
            ),
            None
        );
        let empty = BTreeSet::new();
        let denied = Installation {
            approved_host_permissions: &empty,
            ..install
        };
        assert_eq!(
            d.isolation(Some(&denied), Some(&grant), local, true, true),
            None
        );
    });
}

#[test]
fn neither_review_survives_manifest_or_provider_swap() {
    fixture(|d, install, grant| {
        let m = d.manifest;
        for manifest in [
            Manifest {
                version: "2.0.0",
                ..m
            },
            Manifest {
                sha256: [2; 32],
                ..m
            },
            Manifest {
                provider: Provider {
                    owner: "bob",
                    ..m.provider
                },
                ..m
            },
            Manifest {
                provider: Provider {
                    gateway: "remote",
                    ..m.provider
                },
                ..m
            },
        ] {
            let changed = Descriptor { manifest, ..d };
            let renewed = Installation {
                reviewed: manifest,
                ..install
            };
            let updated = Delegation {
                reviewed: changed,
                ..grant
            };
            assert_eq!(
                changed.isolation(Some(&install), Some(&updated), grant.boundary, true, true),
                None
            );
            assert_eq!(
                changed.isolation(Some(&renewed), Some(&grant), grant.boundary, true, true),
                None
            );
        }
    });
}

#[test]
fn no_substitution_or_inferred_direct_execution() {
    fixture(|d, install, grant| {
        let schema = Map::from_iter([("type".into(), Value::from("number"))]);
        let limits = Limits {
            timeout_ms: NonZeroU64::MAX,
            ..d.limits
        };
        for changed in [
            Descriptor {
                input_schema: &schema,
                ..d
            },
            Descriptor {
                output_schema: &schema,
                ..d
            },
            Descriptor { limits, ..d },
            Descriptor {
                deterministic: true,
                ..d
            },
            Descriptor {
                idempotent: true,
                ..d
            },
            Descriptor {
                export_id: "other",
                ..d
            },
            Descriptor {
                operation: "delete",
                ..d
            },
            Descriptor {
                effects: Effects::Pure,
                ..d
            },
        ] {
            assert_eq!(
                changed.isolation(Some(&install), Some(&grant), grant.boundary, true, true),
                None
            );
        }
        let empty = Map::new();
        for invalid in [
            Descriptor {
                direct: false,
                deterministic: true,
                idempotent: true,
                ..d
            },
            Descriptor {
                operation: "*",
                ..d
            },
            Descriptor { export_id: "", ..d },
            Descriptor {
                output_schema: &empty,
                ..d
            },
        ] {
            let reviewed = Delegation {
                reviewed: invalid,
                ..grant
            };
            assert_eq!(
                invalid.isolation(Some(&install), Some(&reviewed), grant.boundary, true, true),
                None
            );
        }
    });
}
