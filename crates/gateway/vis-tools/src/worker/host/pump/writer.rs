//! Keep a few spare writers, not one thread per open pipe.
use super::{FRAME_BYTES, Fault, Framing, REQUEST, encode, io_fault, protocol, stopped, timeout};
use serde::Serialize;
use std::{io::Write, sync::mpsc, time::Duration};

type Pipe = Box<dyn Write + Send>;

pub(super) struct Writer(Option<Pipe>);

impl Writer {
    pub(super) fn new(pipe: Pipe) -> Self {
        Self(Some(pipe))
    }

    pub(super) fn close(&mut self) {
        self.0 = None;
    }

    pub(super) fn send(&mut self, frame: &impl Serialize) -> Result<(), Fault> {
        self.line(encode(frame, Framing::Lines).map_err(|_| protocol())?)
    }

    pub(super) fn line(&mut self, bytes: Vec<u8>) -> Result<(), Fault> {
        if bytes.len() > FRAME_BYTES + 1 {
            return Err(protocol());
        }
        self.write(bytes, REQUEST)
    }

    fn write(&mut self, bytes: Vec<u8>, limit: Duration) -> Result<(), Fault> {
        // A timed-out write still owns the pipe. Never start another on it.
        let mut pipe = self.0.take().ok_or_else(stopped)?;
        let (ack, done) = mpsc::channel();
        super::spares::dispatch(move || {
            let result = pipe.write_all(&bytes).map_err(io_fault);
            drop(ack.send(result.map(|()| pipe)));
        })
        .map_err(io_fault)?;
        let pipe = done.recv_timeout(limit).map_err(|error| match error {
            mpsc::RecvTimeoutError::Timeout => timeout(),
            mpsc::RecvTimeoutError::Disconnected => stopped(),
        })??;
        self.0 = Some(pipe);
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::super::spares::MAX_IDLE;
    use super::*;
    use std::io;

    #[test]
    fn blocked_pipes_do_not_starve_other_writes() {
        struct Gate(mpsc::Receiver<()>);
        impl Write for Gate {
            fn write(&mut self, data: &[u8]) -> io::Result<usize> {
                let _ = self.0.recv();
                Ok(data.len())
            }
            fn flush(&mut self) -> io::Result<()> {
                Ok(())
            }
        }
        let mut gates = Vec::new();
        for _ in 0..MAX_IDLE {
            let (release, wait) = mpsc::channel();
            gates.push(release);
            let mut writer = Writer::new(Box::new(Gate(wait)));
            let error = writer
                .write(vec![1], Duration::from_millis(10))
                .unwrap_err();
            assert_eq!(error.code, "runtime-timeout");
            assert_eq!(writer.send(&true).unwrap_err().code, "runtime-stopped");
        }
        Writer::new(Box::new(io::sink())).send(&true).unwrap();
        drop(gates);
    }

    #[test]
    fn idle_pipes_do_not_pin_writers() {
        struct Notice(mpsc::Sender<()>);
        impl Drop for Notice {
            fn drop(&mut self) {
                let _ = self.0.send(());
            }
        }
        thread_local! {
            static EXIT: std::cell::RefCell<Option<Notice>> = const { std::cell::RefCell::new(None) };
        }
        struct Track(mpsc::Sender<()>);
        impl Write for Track {
            fn write(&mut self, data: &[u8]) -> io::Result<usize> {
                EXIT.with(|slot| slot.replace(Some(Notice(self.0.clone()))));
                Ok(data.len())
            }
            fn flush(&mut self) -> io::Result<()> {
                Ok(())
            }
        }
        let mut pipes = Vec::new();
        let (tx, reused_or_exited) = mpsc::channel();
        for _ in 0..8 {
            let mut writer = Writer::new(Box::new(Track(tx.clone())));
            writer.send(&true).unwrap();
            pipes.push(writer);
        }
        // Each notice means a thread exited or started writing another pipe.
        for _ in MAX_IDLE..pipes.len() {
            reused_or_exited.recv_timeout(REQUEST).unwrap();
        }
    }
}
