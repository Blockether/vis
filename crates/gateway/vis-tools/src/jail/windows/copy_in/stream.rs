use super::Library;
use crate::worker::host::{StopScope, WorkerProcess};
use std::{
    io::{self, Read, Write},
    os::windows::{
        io::{FromRawHandle, OwnedHandle},
        process::ExitStatusExt,
    },
    process::ExitStatus,
    sync::Arc,
    time::Duration,
};

#[derive(Debug)]
struct Descriptor {
    lib: Arc<Library>,
    id: i32,
}

impl Drop for Descriptor {
    fn drop(&mut self) {
        // SAFETY: this owns the descriptor ID. The ABI does not reuse IDs,
        // even if the context has already closed this descriptor.
        unsafe { (self.lib.symbols.close)(self.id) };
    }
}

/// One Windows ABI stream. A terminal's input and output share one descriptor.
#[derive(Debug)]
pub struct WindowsStream(Arc<Descriptor>);

impl WindowsStream {
    /// Wait for readable data or EOF, up to the supplied timeout.
    pub fn readable(&self, timeout: Duration) -> io::Result<bool> {
        let millis = timeout.as_millis().min(i32::MAX as u128) as i32;
        // SAFETY: the descriptor stays owned for the duration of this call.
        let status = unsafe { (self.0.lib.symbols.poll)(self.0.id, millis) };
        checked(status).map(|status| status != 0)
    }
}

impl Read for WindowsStream {
    fn read(&mut self, data: &mut [u8]) -> io::Result<usize> {
        let length = data.len().min(i32::MAX as usize) as i32;
        // SAFETY: the slice has at least length writable bytes and the
        // descriptor stays owned for the duration of this call.
        let status =
            unsafe { (self.0.lib.symbols.read)(self.0.id, data.as_mut_ptr().cast(), length) };
        checked(status).map(|status| status as usize)
    }
}

impl Write for WindowsStream {
    fn write(&mut self, data: &[u8]) -> io::Result<usize> {
        let length = data.len().min(i32::MAX as usize) as i32;
        // SAFETY: the slice has at least length readable bytes and the
        // descriptor stays owned for the duration of this call.
        let status = unsafe { (self.0.lib.symbols.write)(self.0.id, data.as_ptr().cast(), length) };
        checked(status).map(|status| status as usize)
    }

    fn flush(&mut self) -> io::Result<()> {
        Ok(())
    }
}

/// A process tied to its jail context. Keep the jail open for the life of the
/// process. Drain stdout and stderr independently while writing large inputs.
#[derive(Debug)]
pub struct WindowsProcess {
    lib: Arc<Library>,
    process: i32,
    pid: u32,
    status: Option<ExitStatus>,
    pub stdin: Option<WindowsStream>,
    pub stdout: Option<WindowsStream>,
    pub stderr: Option<WindowsStream>,
}

impl WindowsProcess {
    pub(super) fn new(
        lib: Arc<Library>,
        [process, input, output, error]: [i32; 4],
    ) -> io::Result<Self> {
        let stdin = (input > 0).then(|| {
            Arc::new(Descriptor {
                lib: Arc::clone(&lib),
                id: input,
            })
        });
        let stream = |id| {
            if id == input {
                stdin.clone().map(WindowsStream)
            } else {
                (id > 0).then(|| {
                    WindowsStream(Arc::new(Descriptor {
                        lib: Arc::clone(&lib),
                        id,
                    }))
                })
            }
        };
        // SAFETY: process is an opaque ID freshly returned by the loaded ABI.
        let pid = unsafe { (lib.symbols.pid)(process) } as u32;
        let child = Self {
            lib: Arc::clone(&lib),
            process,
            pid,
            status: None,
            stdout: stream(output),
            // A terminal exposes merged output through stdout only.
            stderr: (error != output).then(|| stream(error)).flatten(),
            stdin: stdin.map(WindowsStream),
        };
        if pid == 0 {
            return Err(io::Error::other("Windows jail returned no process ID"));
        }
        if child.stdin.is_none() || child.stdout.is_none() {
            return Err(io::Error::other(
                "Windows jail returned missing process streams",
            ));
        }
        Ok(child)
    }

    /// A process handle with only `PROCESS_DUP_HANDLE`, to take handles that
    /// this jailed process names. Refused once the process is reaped.
    pub fn duplicate_rights(&self) -> io::Result<OwnedHandle> {
        use windows_sys::Win32::System::Threading::{OpenProcess, PROCESS_DUP_HANDLE};
        if self.status.is_some() {
            return Err(io::Error::other("The jailed process has exited"));
        }
        // SAFETY: plain call. The provider holds this process object open until
        // it is reaped, and status is unset, so the PID cannot name another process.
        let handle = unsafe { OpenProcess(PROCESS_DUP_HANDLE, 0, self.pid) };
        if handle.is_null() {
            return Err(io::Error::last_os_error());
        }
        // SAFETY: OpenProcess returned a new handle that nothing else owns.
        Ok(unsafe { OwnedHandle::from_raw_handle(handle) })
    }

    fn collect(&mut self, nohang: bool) -> io::Result<Option<ExitStatus>> {
        if self.status.is_some() {
            return Ok(self.status);
        }
        let mut code = 0;
        // SAFETY: process is never a Win32 PID. The ABI writes one exit code.
        let result = unsafe { (self.lib.symbols.wait)(self.process, i32::from(nohang), &mut code) };
        if checked(result)? != 0 {
            self.status = Some(ExitStatus::from_raw(code as u32));
        }
        Ok(self.status)
    }
}

impl WorkerProcess for WindowsProcess {
    fn id(&self) -> u32 {
        self.pid
    }

    fn try_wait(&mut self) -> io::Result<Option<ExitStatus>> {
        self.collect(true)
    }

    fn capture_descendants(&mut self, scope: StopScope) -> io::Result<()> {
        if scope == StopScope::Worker {
            return Err(io::Error::new(
                io::ErrorKind::Unsupported,
                "The Windows jail stops the whole process tree",
            ));
        }
        // The native job already owns the descendants. Do not enumerate PIDs.
        Ok(())
    }

    fn signal(&mut self, scope: StopScope, force: bool) -> io::Result<()> {
        self.capture_descendants(scope)?;
        if self.status.is_none() {
            // SAFETY: the ABI looks up the job by its process-local ID. Both
            // signal values terminate the job; neither sends a POSIX signal.
            let result =
                unsafe { (self.lib.symbols.kill)(self.process, if force { 9 } else { 15 }) };
            checked(result)?;
        }
        Ok(())
    }

    fn wait(&mut self) -> io::Result<ExitStatus> {
        self.collect(false)?
            .ok_or_else(|| io::Error::other("Windows jail returned no exit status"))
    }
}

impl Drop for WindowsProcess {
    fn drop(&mut self) {
        if self.status.is_none() {
            let _ = self.signal(StopScope::Tree, true);
            let _ = self.wait();
        }
    }
}

fn checked(status: i32) -> io::Result<i32> {
    if status < 0 {
        Err(io::Error::from_raw_os_error(status.saturating_neg()))
    } else {
        Ok(status)
    }
}
