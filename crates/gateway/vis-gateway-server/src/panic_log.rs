use std::{io::Write, panic::PanicHookInfo};

/// Log a panic. Stop the process unless a language tool thread can contain it:
/// the state of the gateway itself is not safe to use after a panic.
pub(crate) fn write_or_stop(info: &PanicHookInfo<'_>) {
    write(info);
    if !vis_extension::is_contained() {
        std::process::abort();
    }
}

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
    fn only_a_language_tool_thread_survives_a_panic() {
        const CHILD: &str = "VIS_PANIC_STOP_TEST_CHILD";
        if let Some(place) = std::env::var_os(CHILD) {
            std::panic::set_hook(Box::new(write_or_stop));
            if place == "tool" {
                let local = vis_extension::serve_local("tool", || panic!("in a tool")).unwrap();
                // The thread is gone when its output ends.
                std::io::copy(&mut { local.output }, &mut std::io::sink()).unwrap();
                return;
            }
            drop(std::thread::spawn(|| panic!("in the gateway")).join());
            return;
        }
        for (place, survives) in [("tool", true), ("gateway", false)] {
            let output = std::process::Command::new(std::env::current_exe().unwrap())
                .args([
                    "--exact",
                    "panic_log::tests::only_a_language_tool_thread_survives_a_panic",
                ])
                .env(CHILD, place)
                .output()
                .unwrap();
            assert_eq!(output.status.success(), survives, "{place}");
            assert!(String::from_utf8_lossy(&output.stderr).contains("panic: "));
        }
    }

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
