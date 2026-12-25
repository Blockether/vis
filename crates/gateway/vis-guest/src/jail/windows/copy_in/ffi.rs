//! The Windows exports of the pinned visjail.h, ABI 1 or 2.

use serde::Deserialize;
use std::{
    ffi::{CStr, c_char, c_int, c_void},
    io,
    os::windows::ffi::OsStrExt,
    path::Path,
    ptr::{self, NonNull},
};

#[link(name = "kernel32")]
unsafe extern "system" {
    fn LoadLibraryExW(name: *const u16, file: *mut c_void, flags: u32) -> *mut c_void;
    fn GetProcAddress(module: *mut c_void, name: *const c_char) -> *mut c_void;
    fn FreeLibrary(module: *mut c_void) -> i32;
    fn GetDriveTypeW(root: *const u16) -> u32;
    #[cfg(test)]
    fn GetSystemDirectoryW(path: *mut u16, capacity: u32) -> u32;
    fn GetModuleHandleW(name: *const u16) -> *mut c_void;
}

#[link(name = "bcrypt")]
unsafe extern "system" {
    fn BCryptGenRandom(algorithm: *mut c_void, buffer: *mut u8, size: u32, flags: u32) -> i32;
}

pub(super) fn is_wine() -> bool {
    let name = "ntdll.dll\0".encode_utf16().collect::<Vec<_>>();
    // SAFETY: ntdll is the loaded Windows KnownDLL. The name is NUL-terminated.
    let module = unsafe { GetModuleHandleW(name.as_ptr()) };
    // SAFETY: the module is loaded for the life of the host. This only tests
    // for the Wine export. It does not call an emulator-specific function.
    !module.is_null() && !unsafe { GetProcAddress(module, c"wine_get_version".as_ptr()) }.is_null()
}

pub(super) fn fixed_drive(letter: u8) -> bool {
    let root = [u16::from(letter), u16::from(b':'), u16::from(b'\\'), 0];
    // SAFETY: root is a NUL-terminated drive root, for example C:\.
    unsafe { GetDriveTypeW(root.as_ptr()) == 3 }
}

#[cfg(test)]
pub(super) fn system_directory() -> io::Result<std::path::PathBuf> {
    let mut buffer = [0; 261];
    // SAFETY: the buffer has capacity for the supplied number of UTF-16 units.
    let count = unsafe { GetSystemDirectoryW(buffer.as_mut_ptr(), buffer.len() as u32) };
    if count == 0 {
        return Err(io::Error::last_os_error());
    }
    if count as usize >= buffer.len() {
        return Err(io::Error::other("Windows system directory is too long"));
    }
    Ok(std::path::PathBuf::from(
        <std::ffi::OsString as std::os::windows::ffi::OsStringExt>::from_wide(
            &buffer[..count as usize],
        ),
    ))
}

pub(super) fn random_name() -> io::Result<u64> {
    let mut bytes = [0; 8];
    // SAFETY: BCRYPT_USE_SYSTEM_PREFERRED_RNG takes no algorithm handle.
    let status = unsafe { BCryptGenRandom(ptr::null_mut(), bytes.as_mut_ptr(), 8, 2) };
    if status < 0 {
        return Err(io::Error::other(
            "Windows secure random provider is unavailable",
        ));
    }
    Ok(u64::from_ne_bytes(bytes))
}

/// What the pinned library reports. Other fields are not read here.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Capabilities {
    platform: serde_json::Value,
    profile: serde_json::Value,
    policy_fields: serde_json::Value,
}

#[derive(Debug)]
struct Module(NonNull<c_void>);

// SAFETY: Win32 modules can be used or freed from any thread. The Arc owner
// of Symbols keeps the module loaded for each call. The native ABI locks its IDs.
unsafe impl Send for Module {}
// SAFETY: See Send. Neither the module handle nor function pointers are mutated.
unsafe impl Sync for Module {}

impl Module {
    fn load(path: &Path) -> io::Result<Self> {
        let mut wide = path.as_os_str().encode_wide().collect::<Vec<_>>();
        if !path.is_absolute() || wide.contains(&0) {
            return Err(io::Error::new(
                io::ErrorKind::InvalidInput,
                "Expected an absolute jail library path",
            ));
        }
        wide.push(0);
        // SAFETY: wide is NUL-terminated. Limit imports to the staged DLL directory
        // and System32, not the current directory or PATH.
        let module = unsafe { LoadLibraryExW(wide.as_ptr(), ptr::null_mut(), 0x100 | 0x800) };
        NonNull::new(module)
            .map(Self)
            .ok_or_else(io::Error::last_os_error)
    }

    fn symbol(&self, name: &CStr) -> io::Result<NonNull<c_void>> {
        // SAFETY: the module is loaded and name is NUL-terminated.
        NonNull::new(unsafe { GetProcAddress(self.0.as_ptr(), name.as_ptr()) }).ok_or_else(|| {
            io::Error::other(format!(
                "Windows jail library exports no {}",
                name.to_string_lossy()
            ))
        })
    }
}

impl Drop for Module {
    fn drop(&mut self) {
        // SAFETY: this is the one reference returned by LoadLibraryExW.
        unsafe { FreeLibrary(self.0.as_ptr()) };
    }
}

type ErrorBuffer = *mut c_char;
type Spawn = unsafe extern "C" fn(
    *const c_char,
    c_int,
    *const c_char,
    c_int,
    *const c_char,
    *const c_char,
    c_int,
    c_int,
    c_int,
    c_int,
    c_int,
    *mut c_int,
    ErrorBuffer,
    c_int,
) -> c_int;

/// `visjail_launch_op` from the pinned visjail.h.
#[repr(C)]
#[derive(Clone, Copy, Debug)]
pub(super) struct LaunchOp {
    pub kind: c_int,
    pub target: c_int,
    pub value: i64,
    pub hard: i64,
}

/// `visjail_fd` from the pinned visjail.h. On Windows both are handle values.
#[repr(C)]
#[derive(Clone, Copy, Debug)]
pub(super) struct PassFd {
    pub source: c_int,
    pub target: c_int,
}

type SpawnV2 = unsafe extern "C" fn(
    *const c_char,
    c_int,
    *const c_char,
    c_int,
    *const c_char,
    *const c_char,
    c_int,
    c_int,
    c_int,
    c_int,
    c_int,
    *const LaunchOp,
    c_int,
    *const PassFd,
    c_int,
    *mut c_int,
    ErrorBuffer,
    c_int,
) -> c_int;

#[derive(Debug)]
pub(super) struct Symbols {
    _module: Module,
    pub create: unsafe extern "C" fn(*const c_char, ErrorBuffer, c_int) -> c_int,
    pub stage:
        unsafe extern "C" fn(c_int, *const c_char, *const c_char, ErrorBuffer, c_int) -> c_int,
    pub grant: unsafe extern "C" fn(c_int, *const c_char, c_int, ErrorBuffer, c_int) -> c_int,
    pub seal: unsafe extern "C" fn(c_int, ErrorBuffer, c_int) -> c_int,
    pub destroy: unsafe extern "C" fn(c_int) -> c_int,
    pub pid: unsafe extern "C" fn(c_int) -> c_int,
    pub spawn: Spawn,
    /// ABI 2 only. It takes launch steps and handle maps.
    pub spawn_v2: Option<SpawnV2>,
    pub read: unsafe extern "C" fn(c_int, *mut c_void, c_int) -> c_int,
    pub write: unsafe extern "C" fn(c_int, *const c_void, c_int) -> c_int,
    pub poll: unsafe extern "C" fn(c_int, c_int) -> c_int,
    pub close: unsafe extern "C" fn(c_int) -> c_int,
    pub wait: unsafe extern "C" fn(c_int, c_int, *mut c_int) -> c_int,
    pub kill: unsafe extern "C" fn(c_int, c_int) -> c_int,
}

impl Symbols {
    pub(super) fn load(path: &Path) -> io::Result<Self> {
        let module = Module::load(path)?;
        macro_rules! link {
            ($name:literal, $kind:ty) => {{
                let ptr = module.symbol($name)?;
                // SAFETY: the pinned DLL at this path was digest-checked. The
                // function type is its declaration from the pinned visjail.h.
                unsafe { std::mem::transmute::<*mut c_void, $kind>(ptr.as_ptr()) }
            }};
        }
        let version: unsafe extern "C" fn() -> c_int =
            link!(c"visjail_abi_version", unsafe extern "C" fn() -> c_int);
        let capabilities: unsafe extern "C" fn() -> *const c_char = link!(
            c"visjail_capabilities",
            unsafe extern "C" fn() -> *const c_char
        );
        // SAFETY: both calls take no arguments. The version is independent of context.
        let abi = unsafe { version() };
        if abi != 1 && abi != 2 {
            return Err(io::Error::other(format!(
                "Unsupported visjail ABI: {abi} (expected 1 or 2)"
            )));
        }
        // SAFETY: the pin declares this pointer a static NUL-terminated string.
        let data = unsafe { capabilities() };
        if data.is_null() {
            return Err(io::Error::other("No visjail capabilities"));
        }
        // SAFETY: the pinned library owns this non-null string until unload.
        let data = unsafe { CStr::from_ptr(data) }.to_bytes();
        let caps: Capabilities = serde_json::from_slice(data).map_err(io::Error::other)?;
        let fields = caps.policy_fields.as_array();
        if caps.platform != "windows" || caps.profile != "copy-in" {
            return Err(io::Error::other(
                "Invalid visjail capabilities for windows / copy-in",
            ));
        }
        for field in [
            "staged_app",
            "private_work",
            "private_tmp",
            "network_off",
            "host_grant",
        ] {
            if !fields.is_some_and(|fields| fields.iter().any(|value| value == field)) {
                return Err(io::Error::other(format!(
                    "The jail provider does not support policy field: {field}"
                )));
            }
        }
        Ok(Self {
            create: link!(
                c"visjail_windows_create",
                unsafe extern "C" fn(*const c_char, ErrorBuffer, c_int) -> c_int
            ),
            stage: link!(
                c"visjail_windows_stage",
                unsafe extern "C" fn(
                    c_int,
                    *const c_char,
                    *const c_char,
                    ErrorBuffer,
                    c_int,
                ) -> c_int
            ),
            grant: link!(
                c"visjail_windows_grant",
                unsafe extern "C" fn(c_int, *const c_char, c_int, ErrorBuffer, c_int) -> c_int
            ),
            seal: link!(
                c"visjail_windows_seal",
                unsafe extern "C" fn(c_int, ErrorBuffer, c_int) -> c_int
            ),
            destroy: link!(
                c"visjail_windows_destroy",
                unsafe extern "C" fn(c_int) -> c_int
            ),
            pid: link!(c"visjail_windows_pid", unsafe extern "C" fn(c_int) -> c_int),
            spawn: link!(c"visjail_spawn", Spawn),
            spawn_v2: if abi == 2 {
                Some(link!(c"visjail_spawn_v2", SpawnV2))
            } else {
                None
            },
            read: link!(
                c"visjail_read",
                unsafe extern "C" fn(c_int, *mut c_void, c_int) -> c_int
            ),
            write: link!(
                c"visjail_write",
                unsafe extern "C" fn(c_int, *const c_void, c_int) -> c_int
            ),
            poll: link!(c"visjail_poll", unsafe extern "C" fn(c_int, c_int) -> c_int),
            close: link!(c"visjail_close", unsafe extern "C" fn(c_int) -> c_int),
            wait: link!(
                c"visjail_wait",
                unsafe extern "C" fn(c_int, c_int, *mut c_int) -> c_int
            ),
            kill: link!(c"visjail_kill", unsafe extern "C" fn(c_int, c_int) -> c_int),
            _module: module,
        })
    }
}
