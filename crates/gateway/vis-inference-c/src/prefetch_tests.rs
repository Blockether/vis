use super::Model;
use std::io::Write as _;

/// The floats of a model with one layer of width 4.
const FLOATS: [(&str, &[u32]); 37] = [
    ("fe.window", &[400]),
    ("fe.fb", &[80, 257]),
    ("sub.conv0.w", &[9, 4]),
    ("sub.conv0.b", &[4]),
    ("sub.conv2.w", &[4, 36]),
    ("sub.conv2.b", &[4]),
    ("sub.out.w", &[4, 80]),
    ("sub.out.b", &[4]),
    ("dec.w", &[2, 4]),
    ("dec.b", &[2]),
    ("l0.ffn1.l1.w", &[4, 4]),
    ("l0.ffn1.l1.b", &[4]),
    ("l0.ffn1.l2.w", &[4, 4]),
    ("l0.ffn1.l2.b", &[4]),
    ("l0.ffn2.l1.w", &[4, 4]),
    ("l0.ffn2.l1.b", &[4]),
    ("l0.ffn2.l2.w", &[4, 4]),
    ("l0.ffn2.l2.b", &[4]),
    ("l0.att.q.w", &[4, 4]),
    ("l0.att.q.b", &[4]),
    ("l0.att.k.w", &[4, 4]),
    ("l0.att.k.b", &[4]),
    ("l0.att.v.w", &[4, 4]),
    ("l0.att.v.b", &[4]),
    ("l0.att.o.w", &[4, 4]),
    ("l0.att.o.b", &[4]),
    ("l0.att.pos.w", &[4, 4]),
    ("l0.att.u", &[4]),
    ("l0.att.v_bias", &[4]),
    ("l0.conv.pw1.w", &[8, 4]),
    ("l0.conv.pw1.b", &[8]),
    ("l0.conv.dw.w", &[1, 4]),
    ("l0.conv.dw.b", &[4]),
    ("l0.conv.pw2.w", &[4, 4]),
    ("l0.conv.pw2.b", &[4]),
    ("l0.out.ln.g", &[4]),
    ("l0.out.ln.b", &[4]),
];

/// The smallest file that the loader takes, padded to `size`. All tensors point to the same zeros.
fn tiny_model(size: usize) -> Vec<u8> {
    let count = FLOATS.len() + 1;
    let data = (76 + 128 * count).next_multiple_of(64) as u64;
    let mut file = b"TSTT".to_vec();
    let words = [1, count as u32, 1, 4, 1, 4, 1, 80, 512, 160, 400, 1, 1, 4];
    file.extend(words.into_iter().flat_map(u32::to_le_bytes));
    file.resize(76, 0);
    let vocab = ("vocab", 3u32, 1, &[1][..]);
    let floats = FLOATS.map(|(name, shape)| (name, 0, 4, shape));
    for (name, kind, width, shape) in floats.into_iter().chain([vocab]) {
        let mut entry = name.as_bytes().to_vec();
        entry.resize(64, 0);
        let mut words = vec![kind, shape.len() as u32];
        words.extend(shape);
        words.resize(6, 1);
        entry.extend(words.into_iter().flat_map(u32::to_le_bytes));
        entry.resize(96, 0);
        let bytes = u64::from(shape.iter().product::<u32>() * width);
        entry.extend([data, bytes, 0, 0].into_iter().flat_map(u64::to_le_bytes));
        file.extend(entry);
    }
    file.resize(size, 0);
    file
}

#[test]
fn prefetch_reads_what_is_missing_beside_a_busy_decoder() {
    let size = 9 << 20;
    let path = std::env::temp_dir().join(format!("vis-prefetch-{}.tstt", std::process::id()));
    let mut file = std::fs::File::create(&path).unwrap();
    #[cfg(target_os = "macos")]
    {
        use std::{ffi::c_int, os::fd::AsRawFd as _};
        unsafe extern "C" {
            fn fcntl(fd: c_int, cmd: c_int, ...) -> c_int;
        }
        // SAFETY: the descriptor is open. F_NOCACHE (48) keeps what this file writes out of memory.
        assert_eq!(unsafe { fcntl(file.as_raw_fd(), 48, 1 as c_int) }, 0);
    }
    file.write_all(&tiny_model(size)).unwrap();
    drop(file);
    let model = Model::open(&path).unwrap();
    // A decoder that reads a recording holds this lock.
    let busy = model.0.handle.lock().unwrap();
    let read = model.clone().prefetch();
    assert!(read <= size);
    if cfg!(target_os = "macos") {
        assert!(read > 0);
    }
    assert_eq!(model.prefetch(), 0);
    drop(busy);
    assert!(model.info().starts_with("conformer "), "{}", model.info());
    std::fs::remove_file(&path).unwrap();
}
