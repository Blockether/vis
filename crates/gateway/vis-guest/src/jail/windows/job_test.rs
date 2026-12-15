//! Test Job Object tree termination without an AppContainer.

use super::{CloseHandle, pid_alive};
use std::{
    ffi::c_void,
    io::{self, BufRead, BufReader, Write},
    os::windows::io::AsRawHandle,
    process::{Command, Stdio},
    ptr::{self, NonNull},
    sync::mpsc,
    thread,
    time::{Duration, Instant},
};

#[link(name = "kernel32")]
unsafe extern "system" {
    fn CreateJobObjectW(attributes: *const c_void, name: *const u16) -> *mut c_void;
    fn AssignProcessToJobObject(job: *mut c_void, process: *mut c_void) -> i32;
    fn TerminateJobObject(job: *mut c_void, exit_code: u32) -> i32;
}

/// The libtest name of the probe test. It follows the module, so a moved module keeps it.
fn probe() -> String {
    let module = module_path!();
    let path = module.split_once("::").map_or(module, |(_, path)| path);
    format!("{path}::job_probe")
}
const MODE: &str = "VIS_TEST_WINDOWS_JOB_MODE";
const EXIT: u32 = 42;
const DEADLINE: Duration = Duration::from_secs(10);

struct Job(NonNull<c_void>);

impl Drop for Job {
    fn drop(&mut self) {
        // SAFETY: this test owns the unnamed Job Object handle.
        unsafe {
            TerminateJobObject(self.0.as_ptr(), EXIT);
            CloseHandle(self.0.as_ptr());
        }
    }
}

#[test]
fn job_probe() {
    match std::env::var(MODE).as_deref() {
        Ok("parent") => {
            let mut line = String::new();
            io::stdin().read_line(&mut line).unwrap();
            if line.trim_end() != "ready" {
                return;
            }
            let mut child = Command::new(std::env::current_exe().unwrap())
                .args(["--exact", &probe()])
                .env(MODE, "descendant")
                .stdin(Stdio::null())
                .stdout(Stdio::null())
                .spawn()
                .unwrap();
            println!("descendant-id={}", child.id());
            io::stdout().flush().unwrap();
            child.wait().unwrap();
        }
        Ok("descendant") => thread::sleep(Duration::from_secs(30)),
        _ => (),
    }
}

#[test]
fn job_object_terminates_parent_and_descendant() {
    // SAFETY: null arguments request a new, unnamed job with default security.
    let handle = unsafe { CreateJobObjectW(ptr::null(), ptr::null()) };
    let job = Job(NonNull::new(handle).expect("Could not create the test job"));
    let mut child = Command::new(std::env::current_exe().unwrap())
        .args(["--exact", &probe(), "--nocapture"])
        .env(MODE, "parent")
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .spawn()
        .unwrap();
    // SAFETY: both handles stay open for the call. The child waits for input
    // before it makes a descendant, so it cannot start one outside the job.
    let assigned = unsafe { AssignProcessToJobObject(job.0.as_ptr(), child.as_raw_handle()) };
    assert_ne!(assigned, 0, "{}", io::Error::last_os_error());
    child.stdin.take().unwrap().write_all(b"ready\n").unwrap();
    let pipe = child.stdout.take().unwrap();
    let (tx, rx) = mpsc::channel();
    let reader = thread::spawn(move || {
        let pid = BufReader::new(pipe)
            .lines()
            .map_while(Result::ok)
            .find_map(|line| line.strip_prefix("descendant-id=")?.parse::<i64>().ok());
        let _ = tx.send(pid);
    });
    let pid = rx.recv_timeout(DEADLINE).unwrap().unwrap();
    reader.join().unwrap();
    assert!(pid_alive(pid));
    // SAFETY: the job still owns both fixture processes.
    let stopped = unsafe { TerminateJobObject(job.0.as_ptr(), EXIT) };
    assert_ne!(stopped, 0, "{}", io::Error::last_os_error());
    let until = Instant::now() + DEADLINE;
    while pid_alive(pid) || child.try_wait().unwrap().is_none() {
        assert!(Instant::now() < until, "The test job did not stop its tree");
        thread::sleep(Duration::from_millis(10));
    }
    assert_eq!(child.wait().unwrap().code(), Some(EXIT as i32));
}
