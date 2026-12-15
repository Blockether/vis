use std::{io::Write, panic::PanicHookInfo};

pub(crate) fn write(info: &PanicHookInfo<'_>) {
    let mut text = Vec::new();
    let _ = line(
        &mut text,
        info.payload_as_str().unwrap_or("non-text panic"),
        info.location().map(|loc| (loc.file(), loc.line())),
    );
    glog!("{}", String::from_utf8_lossy(&text));
}

fn line(out: &mut dyn Write, message: &str, location: Option<(&str, u32)>) -> std::io::Result<()> {
    out.write_all(b"panic: ")?;
    if let Some((file, row)) = location {
        if row == 0 {
            write!(out, "{file}: ")?;
        } else {
            write!(out, "{file}:{row}: ")?;
        }
    }
    let mut parts = message.split(['\r', '\n']);
    out.write_all(parts.next().unwrap_or_default().as_bytes())?;
    for part in parts {
        out.write_all(b" ")?;
        out.write_all(part.as_bytes())?;
    }
    out.write_all(b"\n")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn writes_one_line_with_location() {
        const CHILD: &str = "VIS_PANIC_LOG_TEST_CHILD";
        if std::env::var_os(CHILD).is_some() {
            std::panic::set_hook(Box::new(write));
            panic!("first\nsecond\rthird");
        }
        let output = std::process::Command::new(std::env::current_exe().unwrap())
            .args(["--exact", "panic_log::tests::writes_one_line_with_location"])
            .env(CHILD, "1")
            .output()
            .unwrap();
        assert!(!output.status.success());
        let stderr = String::from_utf8(output.stderr).unwrap();
        assert!(stderr.starts_with("20"), "{stderr:?}");
        assert!(stderr.contains("Z panic: "), "{stderr:?}");
        assert!(stderr.contains("panic_log.rs:"), "{stderr:?}");
        assert!(stderr.ends_with(": first second third\n"), "{stderr:?}");
        assert_eq!(stderr.lines().count(), 1);
    }
}
