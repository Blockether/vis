//! Project assignments only. No path, transport or runtime decisions.
use super::project::{Projects, Right};
use crate::client_proof::tests::enrollment::credentials::council::with_people;

const PROJECT: &str = "12345678-1234-1234-1234-123456789abc";
const RIGHTS: [Right; 5] = [
    Right::Read,
    Right::Write,
    Right::Execute,
    Right::Manage,
    Right::Share,
];

fn proposal(mask: u8) -> Vec<(Right, u64)> {
    RIGHTS
        .iter()
        .enumerate()
        .filter(|(bit, _)| mask & (1 << bit) != 0)
        .map(|(_, &right)| (right, u64::MAX))
        .collect()
}

#[test]
fn queued_changes_cannot_follow_a_renewed_mandate() {
    with_people(|clients, people| {
        let client = clients.client(0);
        let gateway = super::council::identity(client.target.gateway);
        let mut projects = Projects::new(&gateway);
        let rights = [(Right::Read, u64::MAX)];
        let mandate = [
            (Right::Manage, u64::MAX),
            (Right::Share, u64::MAX),
            rights[0],
        ];
        client
            .authority
            .interactive(client.credential, client.target, client.parties, |proof| {
                let appoint = |projects: &mut Projects| {
                    let offer = projects.replace(people[0], PROJECT, &mandate).unwrap();
                    projects.accept(proof, PROJECT, &offer).unwrap()
                };
                // A decision names the recipient revision it was prepared against.
                let change = |projects: &mut Projects,
                              pin: &super::project::Pin,
                              revision: u64,
                              rights: &[(Right, u64)]| {
                    projects.manage(proof, people[1], PROJECT, pin, revision, rights)
                };
                let old = appoint(&mut projects);
                let current = appoint(&mut projects);
                let seen = projects
                    .recipient_revision(proof, people[1], PROJECT)
                    .unwrap();
                assert!(change(&mut projects, &old, seen, &rights).is_err());
                let review = current.clone();
                assert!(
                    change(&mut projects, &current, seen, &[(Right::Execute, u64::MAX)]).is_err()
                );
                // A rejected proposal consumes nothing: the same revision still works.
                change(&mut projects, &current, seen, &rights).unwrap();
                assert!(
                    projects
                        .resolve(proof, PROJECT)
                        .unwrap()
                        .publication(&review)
                        .is_ok()
                );
                assert!(change(&mut projects, &current, seen, &[]).is_err());
                let seen = projects
                    .recipient_revision(proof, people[1], PROJECT)
                    .unwrap();
                assert!(change(&mut projects, &old, seen, &[]).is_err());
                change(&mut projects, &current, seen, &[]).unwrap();
            })
            .unwrap();
    });
}

#[test]
fn delegated_rights_match_the_mandate_in_both_directions() {
    const MANAGE: u8 = 0b01000;
    const SHARE: u8 = 0b10000;
    with_people(|clients, people| {
        let gateway = super::council::identity(clients.client(0).target.gateway);
        for actor in 0..2 {
            let manager = clients.client(actor);
            let peer = 1 - actor;
            let recipient = clients.client(peer);
            let mut projects = Projects::new(&gateway);
            for held in 0..32 {
                let mandate = proposal(held);
                let offer = projects.replace(people[actor], PROJECT, &mandate).unwrap();
                // No delegated row survives a new mandate, even a renewal.
                let absent = |projects: &Projects| {
                    recipient
                        .authority
                        .interactive(
                            recipient.credential,
                            recipient.target,
                            recipient.parties,
                            |proof| projects.resolve(proof, PROJECT).is_err(),
                        )
                        .unwrap()
                };
                assert!(absent(&projects));
                manager
                    .authority
                    .interactive(
                        manager.credential,
                        manager.target,
                        manager.parties,
                        |proof| {
                            let pin = if held & MANAGE != 0 {
                                projects.accept(proof, PROJECT, &offer).unwrap()
                            } else {
                                offer
                            };
                            // A nonempty proposal needs both powers. Manage cannot pass on.
                            for requested in 1..32 {
                                let expected = held & (MANAGE | SHARE) == (MANAGE | SHARE)
                                    && requested & MANAGE == 0
                                    && requested & !held == 0;
                                // Live request: read the recipient revision now.
                                let revision =
                                    projects.recipient_revision(proof, people[peer], PROJECT);
                                assert_eq!(revision.is_ok(), held & MANAGE != 0);
                                let seen = revision.unwrap_or(0);
                                let decision = projects.manage(
                                    proof,
                                    people[peer],
                                    PROJECT,
                                    &pin,
                                    seen,
                                    &proposal(requested),
                                );
                                assert_eq!(
                                    decision.is_ok(),
                                    expected,
                                    "actor={actor} held={held:05b} requested={requested:05b}"
                                );
                            }
                        },
                    )
                    .unwrap();
                // Share alone is a valid proposal whenever both powers are held.
                assert_eq!(
                    !absent(&projects),
                    held & (MANAGE | SHARE) == (MANAGE | SHARE)
                );
                projects.replace(people[actor], PROJECT, &mandate).unwrap();
                assert!(absent(&projects), "renewal actor={actor} held={held:05b}");
            }
        }
    });
}

#[test]
fn replacing_one_assignment_preserves_the_other_clients_rights() {
    with_people(|clients, people| {
        let gateway = super::council::identity(clients.client(0).target.gateway);
        for actor in 0..2 {
            let peer = 1 - actor;
            let mut projects = Projects::new(&gateway);
            let stable = projects
                .replace(people[peer], PROJECT, &[(Right::Read, u64::MAX)])
                .unwrap();
            // End with withdrawal after the full grant.
            for mask in (1..32).chain([0]) {
                let case = format!("actor={actor} rights={mask:05b}");
                let grants: Vec<_> = RIGHTS
                    .iter()
                    .enumerate()
                    .filter(|(bit, _)| mask & (1 << bit) != 0)
                    .map(|(bit, &right)| (right, u64::MAX - bit as u64))
                    .collect();
                let first = projects.replace(people[actor], PROJECT, &grants).unwrap();
                let mut current = projects.replace(people[actor], PROJECT, &grants).unwrap();
                let client = clients.client(actor);
                client
                    .authority
                    .interactive(client.credential, client.target, client.parties, |proof| {
                        if grants.iter().any(|&(right, _)| right == Right::Manage) {
                            assert!(projects.resolve(proof, PROJECT).is_err());
                            let offer = current.clone();
                            current = projects.accept(proof, PROJECT, &offer).unwrap();
                            assert!(!projects.resolve(proof, PROJECT).unwrap().current(&offer));
                        }
                        let result = projects.resolve(proof, PROJECT);
                        if mask == 0 {
                            assert!(result.is_err(), "{case}");
                            return;
                        }
                        let row = result.unwrap();
                        assert!(!row.current(&first), "{case}");
                        assert!(!row.current(&stable), "{case}");
                        for (bit, right) in RIGHTS.into_iter().enumerate() {
                            let expected =
                                (mask & (1 << bit) != 0).then_some(u64::MAX - bit as u64);
                            assert_eq!(
                                row.deadline(&current, right).ok(),
                                expected,
                                "{case} bit={bit}"
                            );
                            assert!(row.deadline(&first, right).is_err(), "{case}");
                        }
                        // Read and Share are both required. Share expires first.
                        let expected = (mask & 0b10001 == 0b10001).then_some(u64::MAX - 4);
                        assert_eq!(row.publication(&current).ok(), expected, "{case}");
                    })
                    .unwrap();
                let other = clients.client(peer);
                other
                    .authority
                    .interactive(other.credential, other.target, other.parties, |proof| {
                        let row = projects.resolve(proof, PROJECT).unwrap();
                        assert_eq!(
                            row.deadline(&stable, Right::Read).unwrap(),
                            u64::MAX,
                            "{case}"
                        );
                        assert!(row.deadline(&current, Right::Read).is_err(), "{case}");
                        assert!(row.publication(&stable).is_err(), "{case}");
                    })
                    .unwrap();
            }
        }
    });
}

#[test]
fn withdrawing_one_read_only_share_preserves_the_other_project() {
    const OTHER: &str = "12345678-1234-1234-1234-123456789abd";
    with_people(|clients, people| {
        let gateway = super::council::identity(clients.client(0).target.gateway);
        for actor in 0..2 {
            let manager = clients.client(actor);
            let peer = 1 - actor;
            let reader = clients.client(peer);
            for withdrawn in [PROJECT, OTHER] {
                let mut projects = Projects::new(&gateway);
                let pins = [PROJECT, OTHER].map(|project| {
                    let offer = projects
                        .replace(people[actor], project, &proposal(31))
                        .unwrap();
                    manager
                        .authority
                        .interactive(
                            manager.credential,
                            manager.target,
                            manager.parties,
                            |proof| {
                                let (pin, revision) = projects
                                    .accept_for(proof, project, &offer, people[peer])
                                    .unwrap();
                                projects
                                    .manage(
                                        proof,
                                        people[peer],
                                        project,
                                        &pin,
                                        revision,
                                        &[(Right::Read, u64::MAX)],
                                    )
                                    .unwrap()
                            },
                        )
                        .unwrap()
                });
                // A share is a pair of project and recipient. Compare every pin
                // against both projects before and after the host drops a mandate.
                for removed in [false, true] {
                    if removed {
                        projects.replace(people[actor], withdrawn, &[]).unwrap();
                    }
                    let case = format!("actor={actor} removed={removed} withdrawn={withdrawn}");
                    let check = |proof: &crate::client_proof::authority::Interactive<'_>| {
                        for (index, project) in [PROJECT, OTHER].into_iter().enumerate() {
                            let active = !removed || project != withdrawn;
                            let row = projects.resolve(proof, project);
                            assert_eq!(row.is_ok(), active, "{case} project={project}");
                            let Ok(row) = row else { continue };
                            for (source, pin) in pins.iter().enumerate() {
                                for (bit, right) in RIGHTS.into_iter().enumerate() {
                                    let allowed = source == index && right == Right::Read;
                                    assert_eq!(
                                        row.deadline(pin, right).is_ok(),
                                        allowed,
                                        "{case} project={project} source={source} bit={bit}"
                                    );
                                }
                                assert!(row.publication(pin).is_err(), "{case} project={project}");
                            }
                        }
                    };
                    reader
                        .authority
                        .interactive(reader.credential, reader.target, reader.parties, check)
                        .unwrap();
                }
            }
        }
    });
}
