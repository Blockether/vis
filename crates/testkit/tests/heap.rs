use vis_testkit::heap::{Counting, Used, used};

#[global_allocator]
static HEAP: Counting = Counting;

#[test]
fn the_count_is_exact_and_belongs_to_one_thread() {
    let (block, one) = used(|| Vec::<u8>::with_capacity(100));
    assert_eq!(
        (one, block.capacity()),
        (
            Used {
                requests: 1,
                bytes: 100
            },
            100
        )
    );

    let ((), none) = used(|| drop(block));
    assert_eq!(none, Used::default(), "giving memory back is no request");

    let (_, grown) = used(|| {
        let mut list = Vec::with_capacity(1);
        list.push(1_u64);
        list.reserve_exact(1);
        list
    });
    assert_eq!(
        grown,
        Used {
            requests: 2,
            bytes: 24
        }
    );

    let (_, zeroed) = used(|| vec![0_u8; 64]);
    assert_eq!(
        zeroed,
        Used {
            requests: 1,
            bytes: 64
        }
    );

    let other = std::thread::spawn(|| used(|| Box::new([0_u8; 32])).1);
    let (theirs, ours) = used(|| other.join().unwrap());
    assert_eq!(
        theirs,
        Used {
            requests: 1,
            bytes: 32
        }
    );
    assert_eq!(
        ours,
        Used::default(),
        "work of another thread is not in the count"
    );
}
