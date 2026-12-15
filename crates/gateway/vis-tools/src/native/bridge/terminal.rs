use super::{UnixStream, find, owned_socket};
use std::{
    io::{self, Read, Write},
    net::Shutdown,
    os::windows::io::AsRawHandle,
    path::Path,
    sync::{
        Arc,
        atomic::{AtomicBool, Ordering},
    },
    thread,
    time::Duration,
};
use windows_sys::Win32::{
    Foundation::HANDLE,
    System::{
        Console::{
            ENABLE_ECHO_INPUT, ENABLE_LINE_INPUT, ENABLE_PROCESSED_INPUT,
            ENABLE_VIRTUAL_TERMINAL_INPUT, GetConsoleMode, SetConsoleMode,
        },
        IO::CancelSynchronousIo,
    },
};

struct Terminal(HANDLE, u32);

impl Terminal {
    fn raw(stdin: &io::Stdin) -> Option<Self> {
        let handle = stdin.as_raw_handle();
        let mut saved = 0;
        // SAFETY: stdin owns the console handle and saved is writable.
        unsafe {
            if GetConsoleMode(handle, &mut saved) == 0 {
                return None;
            }
            let raw = (saved & !(ENABLE_ECHO_INPUT | ENABLE_LINE_INPUT | ENABLE_PROCESSED_INPUT))
                | ENABLE_VIRTUAL_TERMINAL_INPUT;
            (SetConsoleMode(handle, raw) != 0).then_some(Self(handle, saved))
        }
    }
}

impl Drop for Terminal {
    fn drop(&mut self) {
        // SAFETY: The console handle belongs to the running process.
        unsafe {
            SetConsoleMode(self.0, self.1);
        }
    }
}

/// The operator owns this terminal. Close only this socket on Ctrl-] or EOF.
pub fn attach(dir: &Path, id: Option<&str>, socket: Option<&Path>) -> io::Result<bool> {
    let path = match socket {
        Some(path) => owned_socket(path).map(|_| path.to_owned()),
        None => id.and_then(|id| find(dir, id)),
    };
    let Some(path) = path else {
        return Ok(false);
    };
    let Some(parent) = path.parent() else {
        return Ok(false);
    };
    let parent_handle = super::super::file_windows::open_dir(parent)?;
    let mut stream = match UnixStream::connect(&path) {
        Ok(stream) => stream,
        Err(error)
            if matches!(
                error.kind(),
                io::ErrorKind::NotFound | io::ErrorKind::ConnectionRefused
            ) =>
        {
            return Ok(false);
        }
        Err(error) => return Err(error),
    };
    drop(parent_handle);
    let mut writer = stream.try_clone()?;
    let mut out = io::stdout().lock();
    writeln!(
        out,
        "vis-agent: attached to {} — press Ctrl-] to detach (child keeps running).",
        path.display()
    )?;
    out.flush()?;
    let stdin = io::stdin();
    let terminal = Terminal::raw(&stdin);
    let stopped = Arc::new(AtomicBool::new(false));
    let stop_input = Arc::clone(&stopped);
    let input = thread::Builder::new()
        .name("vis-bridge-input".into())
        .spawn(move || {
            let mut input = stdin.lock();
            let mut buf = [0; 4096];
            while !stop_input.load(Ordering::Acquire) {
                let Ok(n) = input.read(&mut buf) else {
                    break;
                };
                let end = buf[..n].iter().position(|byte| *byte == 0x1d);
                if writer.write_all(&buf[..end.unwrap_or(n)]).is_err() || n == 0 || end.is_some() {
                    break;
                }
            }
            let _ = writer.shutdown(Shutdown::Both);
        })?;
    let read = (|| -> io::Result<()> {
        let mut bytes = [0; 4096];
        loop {
            match stream.read(&mut bytes) {
                Ok(0) => break,
                Ok(n) => {
                    out.write_all(&bytes[..n])?;
                    out.flush()?;
                }
                Err(error) if error.raw_os_error() == Some(10058) => break, // WSAESHUTDOWN
                Err(error) => return Err(error),
            }
        }
        Ok(())
    })();
    stopped.store(true, Ordering::Release);
    let _ = stream.shutdown(Shutdown::Both);
    // The remote side can close while the input thread waits for a key.
    while !input.is_finished() {
        // SAFETY: The join handle keeps the thread handle valid.
        unsafe {
            CancelSynchronousIo(input.as_raw_handle());
        }
        thread::sleep(Duration::from_millis(5));
    }
    let _ = input.join();
    drop(terminal);
    read?;
    writeln!(out, "\r\nvis: detached.")?;
    Ok(true)
}
