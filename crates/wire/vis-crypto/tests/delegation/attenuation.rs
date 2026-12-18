use super::{grant, party};
use vis_crypto::{
    delegation::{ChainPolicy, Grant, Right},
    genesis::Kind,
};

// Four independent slots: read/write on each of two resources.
fn slot(i: usize, delegable: bool) -> Right<'static> {
    Right {
        resource: if i < 2 { [1; 32] } else { [2; 32] },
        action: if i.is_multiple_of(2) { "read" } else { "write" },
        delegable,
    }
}

#[test]
fn exact_pairs_intersect_with_the_local_ceiling() {
    let (a, ka) = party(1, Kind::Human);
    let (b, kb) = party(5, Kind::Device);
    let (c, _) = party(9, Kind::Client);
    let (g, _) = party(13, Kind::Gateway);
    let policy = ChainPolicy {
        root: &a,
        gateway: &g,
        max_depth: 2,
    };
    let root = Grant {
        rights: &[slot(0, true), slot(1, false), slot(3, true)],
        ..grant(&a, &b, &g)
    };
    let first = root.issue(&ka, 10, None).unwrap();
    let parent = root.verify(&first, 10, None).unwrap();
    // Every nonempty subset of the four slots, including recombined pairs.
    for mask in 1u8..16 {
        let rights: Vec<_> = (0..4)
            .filter(|i| mask & (1 << i) != 0)
            .map(|i| slot(i, i == 0))
            .collect();
        let leaf = Grant {
            rights: &rights,
            issued_at: 15,
            expires_at: 40,
            depth: mask & 1,
            ..grant(&b, &c, &g)
        };
        let issued = leaf.issue(&kb, 15, Some(&parent));
        if mask & 0b0110 != 0 {
            assert!(issued.is_err(), "escalation {mask}");
            continue;
        }
        let wire = issued.unwrap();
        let chain = policy
            .verify(&c, 15, &[(root, &first), (leaf, &wire)])
            .unwrap();
        // Ternary local policy per slot: absent, use only, use and delegate.
        for code in 0..81 {
            let modes = [code % 3, code / 3 % 3, code / 9 % 3, code / 27];
            let local: Vec<_> = modes
                .iter()
                .enumerate()
                .filter(|(_, m)| **m != 0)
                .map(|(i, m)| slot(i, *m == 2))
                .collect();
            for (i, mode) in modes.into_iter().enumerate() {
                for delegate in [false, true] {
                    for now in [14, 15, 39, 40] {
                        let expected = (15..40).contains(&now)
                            && mask & (1 << i) != 0
                            && mode != 0
                            && (!delegate || (mode == 2 && i == 0));
                        assert_eq!(
                            chain.covers(now, slot(i, delegate), &local),
                            expected,
                            "mask {mask}, local {code}, slot {i}, delegate {delegate}, time {now}"
                        );
                    }
                }
            }
        }
        let unsorted = [slot(3, true), slot(0, true)];
        assert!(!chain.covers(15, slot(0, false), &unsorted));
        let repeated = [slot(0, true), slot(0, false)];
        assert!(!chain.covers(15, slot(0, false), &repeated));
        for action in ["", "*", "read.more", "READ"] {
            let request = Right {
                action,
                ..slot(0, false)
            };
            assert!(!chain.covers(15, request, &[request]));
        }
    }
}
