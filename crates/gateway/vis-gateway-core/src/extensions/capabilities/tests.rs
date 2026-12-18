use super::*;
use crate::extensions::packages::Scope;

pub(super) fn fixture(test: impl FnOnce(Descriptor<'_>, Installation<'_>, Delegation<'_>)) {
    let package = Key {
        scope: Scope::Global,
        runtime: "test-runtime".into(),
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
    let input = Map::from_iter([("type".into(), Value::from("object"))]);
    let descriptor = Descriptor {
        export_id: "notes",
        manifest,
        operation: "append",
        arguments: &arguments::Fields::new(),
        input_schema: &input,
        output_schema: &schema,
        limits: Limits {
            input_bytes: one,
            output_bytes: one,
            timeout_ms: one,
            calls: one,
            concurrent_calls: one,
        },
        effects: Effects::MayWrite,
        execution: Execution::Direct,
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

fn reviewed(d: Descriptor<'_>) -> ToolReview<'_> {
    ToolReview {
        reviewed: d,
        exportable: true,
        target: Target::OwnedOperation,
        helpers: Some(&[]),
    }
}

#[test]
fn installation_and_delegation_cannot_make_a_tool_exportable() {
    fixture(|d, install, grant| {
        let local = Context {
            boundary: grant.boundary,
            jail_configured: false,
            jail_available: true,
        };
        let tool = reviewed(d);
        let plan =
            |review: Option<&ToolReview<'_>>| d.export(review, Some(&install), Some(&grant), local);
        assert_eq!(plan(Some(&tool)), Some(Isolation::LocalUnjailed));
        assert_eq!(plan(None), None);
        assert_eq!(d.export(Some(&tool), Some(&install), None, local), None);
        assert_eq!(d.export(Some(&tool), None, Some(&grant), local), None);
        for denied in [
            ToolReview {
                exportable: false,
                ..tool
            },
            ToolReview {
                target: Target::ArbitraryExecution,
                ..tool
            },
            ToolReview {
                target: Target::ForwardedTool,
                ..tool
            },
            ToolReview {
                helpers: None,
                ..tool
            },
            reviewed(Descriptor {
                operation: "another",
                ..d
            }),
            reviewed(Descriptor {
                manifest: Manifest {
                    sha256: [9; 32],
                    ..d.manifest
                },
                ..d
            }),
        ] {
            assert_eq!(plan(Some(&denied)), None);
        }
        for wildcard in [
            Descriptor {
                operation: "append.*",
                ..d
            },
            Descriptor {
                export_id: "*",
                ..d
            },
        ] {
            let broad = Delegation {
                reviewed: wildcard,
                ..grant
            };
            assert_eq!(
                wildcard.export(
                    Some(&reviewed(wildcard)),
                    Some(&install),
                    Some(&broad),
                    local
                ),
                None
            );
        }
    });
}

#[test]
fn delegated_export_oracle_checks_every_hop() {
    use Helper::{ArbitraryExecution, ForwardedTool, Jailed, LocalUnjailed};
    // Only the all-jailed route with both independent approvals is allowed.
    // Include each unsafe hop alone first so a failure has a minimal replay.
    fixture(|d, install, mut grant| {
        for boundary in [Boundary::OtherUserLocal, Boundary::Federated] {
            grant.boundary = boundary;
            for depth in 1..=3 {
                for route in 0..4usize.pow(depth) {
                    let helpers: Vec<_> = (0..depth)
                        .map(|hop| {
                            [Jailed, LocalUnjailed, ArbitraryExecution, ForwardedTool]
                                [(route >> (2 * hop)) & 3]
                        })
                        .collect();
                    let tool = ToolReview {
                        helpers: Some(&helpers),
                        ..reviewed(d)
                    };
                    for mask in 0..8 {
                        let context = Context {
                            boundary,
                            jail_configured: true,
                            jail_available: mask & 4 != 0,
                        };
                        let actual = d.export(
                            Some(&tool),
                            (mask & 1 != 0).then_some(&install),
                            (mask & 2 != 0).then_some(&grant),
                            context,
                        );
                        let expected = match (route, mask) {
                            (0, 7) => Some(Isolation::Jailed),
                            _ => None,
                        };
                        assert_eq!(
                            actual, expected,
                            "tools.export {boundary:?} {helpers:?} grants+backend={mask:03b}"
                        );
                    }
                }
            }
        }
    });
}

#[test]
fn a_jailed_worker_cannot_launder_an_unsafe_helper() {
    fixture(|d, install, mut grant| {
        for boundary in [
            Boundary::OtherUserLocal,
            Boundary::Federated,
            Boundary::SameUserLocal,
        ] {
            grant.boundary = boundary;
            let plan = |helpers: &[Helper], configured, available| {
                let tool = ToolReview {
                    helpers: Some(helpers),
                    ..reviewed(d)
                };
                let context = Context {
                    boundary,
                    jail_configured: configured,
                    jail_available: available,
                };
                d.export(Some(&tool), Some(&install), Some(&grant), context)
            };
            assert_eq!(plan(&[Helper::Jailed], true, true), Some(Isolation::Jailed));
            assert_eq!(plan(&[Helper::Jailed], false, false), None);
            for unsafe_hop in [
                Helper::ArbitraryExecution,
                Helper::ForwardedTool,
                Helper::LocalUnjailed,
            ] {
                let chain = [Helper::Jailed, unsafe_hop];
                assert_eq!(plan(&chain, true, true), None);
                let local =
                    boundary == Boundary::SameUserLocal && unsafe_hop == Helper::LocalUnjailed;
                assert_eq!(
                    plan(&chain, false, true),
                    local.then_some(Isolation::LocalUnjailed)
                );
            }
        }
    });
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
                execution: Execution::Indirect,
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
