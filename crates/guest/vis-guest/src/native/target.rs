/// Platform tags used by Vis runtime archives and descriptor overrides.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Target {
    DarwinArm64,
    DarwinX64,
    LinuxArm64,
    LinuxX64,
    WindowsArm64,
    WindowsX64,
}

impl Target {
    pub fn host() -> Option<Self> {
        Some(match (std::env::consts::OS, std::env::consts::ARCH) {
            ("macos", "aarch64") => Self::DarwinArm64,
            ("macos", "x86_64") => Self::DarwinX64,
            ("linux", "aarch64") => Self::LinuxArm64,
            ("linux", "x86_64") => Self::LinuxX64,
            ("windows", "aarch64") => Self::WindowsArm64,
            ("windows", "x86_64") => Self::WindowsX64,
            _ => return None,
        })
    }

    pub const fn tag(self) -> &'static str {
        match self {
            Self::DarwinArm64 => "darwin-arm64",
            Self::DarwinX64 => "darwin-x64",
            Self::LinuxArm64 => "linux-arm64",
            Self::LinuxX64 => "linux-x64",
            Self::WindowsArm64 => "windows-arm64",
            Self::WindowsX64 => "windows-x64",
        }
    }
}
