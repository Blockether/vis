//! The platforms of the runtime archives.

crate::vocabulary! {
    /// A platform of a runtime archive. A descriptor can have an override for it.
    Target {
        DarwinArm64 => "darwin-arm64",
        DarwinX64 => "darwin-x64",
        LinuxArm64 => "linux-arm64",
        LinuxX64 => "linux-x64",
        WindowsArm64 => "windows-arm64",
        WindowsX64 => "windows-x64",
    }
}

impl Target {
    /// The platform of this build. `None` when no runtime has an archive for it.
    #[must_use]
    pub fn host() -> Option<Self> {
        let os = match std::env::consts::OS {
            "macos" => "darwin",
            os => os,
        };
        let arch = match std::env::consts::ARCH {
            "aarch64" => "arm64",
            "x86_64" => "x64",
            _ => return None,
        };
        Self::from_wire(&format!("{os}-{arch}"))
    }
}
