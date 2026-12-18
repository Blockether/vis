use super::*;

#[test]
fn panic_report_redacts_material() {
    const CHILD: &str = "VIS_WRAPPING_REPORT_CHILD";
    if std::env::var_os(CHILD).is_some() {
        std::panic::set_hook(Box::new(crate::panic_log::write));
        let key = WrappingKey::import(vec![b'K'; 32]).unwrap();
        let sealed = key
            .wrap(Custodian::Human, &[1; 32], vec![b'S'; 64])
            .unwrap();
        let open = key
            .unlock(Custodian::Human, &[1; 32], sealed.as_sealed())
            .unwrap();
        let wrong = key
            .unlock(Custodian::Human, &[2; 32], sealed.as_sealed())
            .unwrap_err();
        panic!("wrap-probe {key:?} {sealed:?} {open:?} {wrong:?}");
    }
    let output = std::process::Command::new(std::env::current_exe().unwrap())
        .args([
            "--exact",
            "identity_files::wrapping::tests::panic_report_redacts_material",
        ])
        .env(CHILD, "1")
        .output()
        .unwrap();
    assert!(!output.status.success());
    let report = String::from_utf8_lossy(&output.stderr);
    assert!(report.contains("Z panic: "));
    assert!(
        report.ends_with(
            "wrap-probe WrappingKey(..) Prepared(Sealed(..), Human) Unlocked(..) Locked\n"
        )
    );
    for stream in [&output.stderr, &output.stdout] {
        for byte in *b"KS" {
            assert!(!stream.windows(16).any(|s| s == [byte; 16]));
            assert!(!String::from_utf8_lossy(stream).contains(&format!("{byte}, ").repeat(8)));
        }
    }
}

#[test]
fn bounded_inputs_include_nonce_and_tag() {
    for length in [0, 31, 33] {
        assert!(WrappingKey::import(vec![0; length]).is_err());
    }
    let key = WrappingKey::import(vec![7; 32]).unwrap();
    for len in [0, MAX - OVERHEAD + 1] {
        assert!(key.wrap(Custodian::Human, &[1; 32], vec![0; len]).is_err());
    }
    let max = key
        .wrap(Custodian::Human, &[1; 32], vec![1; MAX - OVERHEAD])
        .unwrap();
    assert_eq!(max.as_sealed().ciphertext().len(), MAX);
    assert_eq!(
        key.unlock(Custodian::Human, &[1; 32], max.as_sealed())
            .unwrap()
            .expose()
            .len(),
        MAX - OVERHEAD
    );
}
