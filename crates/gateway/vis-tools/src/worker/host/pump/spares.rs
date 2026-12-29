//! Reuse idle threads, never queue work behind a blocked peer.
use std::{
    io,
    sync::{Mutex, PoisonError, mpsc},
    thread,
};

type Job = Box<dyn FnOnce() + Send>;
// One request can wait for one writer. Neither holds an idle slot while busy.
pub(super) const MAX_IDLE: usize = 2;
static IDLE: Mutex<Vec<mpsc::Sender<Job>>> = Mutex::new(Vec::new());

pub(super) fn dispatch(job: impl FnOnce() + Send + 'static) -> io::Result<()> {
    let spare = IDLE.lock().unwrap_or_else(PoisonError::into_inner).pop();
    let job: Job = Box::new(job);
    if let Some(spare) = spare {
        return spare
            .send(job)
            .map_err(|_| io::Error::other("runtime worker exited"));
    }
    thread::Builder::new()
        .name("vis-runtime-io".into())
        .spawn(move || run(job))?;
    Ok(())
}

fn run(mut job: Job) {
    let (ready, next) = mpsc::channel();
    loop {
        job();
        {
            let mut idle = IDLE.lock().unwrap_or_else(PoisonError::into_inner);
            if idle.len() >= MAX_IDLE {
                return;
            }
            idle.push(ready.clone());
        }
        let Ok(next) = next.recv() else { return };
        job = next;
    }
}
