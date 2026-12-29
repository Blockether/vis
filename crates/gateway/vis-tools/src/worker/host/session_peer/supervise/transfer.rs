use super::*;

impl Core {
    pub(super) fn send_blob(
        &self,
        id: u64,
        mut source: impl Read,
        seal: Seal,
        deadline: Instant,
    ) -> Result<()> {
        let mut hash = Sha256::new();
        let mut remaining = seal.bytes;
        let limit = u64::try_from(bulk::CHUNK_BYTES).map_err(io::Error::other)?;
        while remaining != 0 {
            let count = remaining.min(limit);
            let size = usize::try_from(count).map_err(io::Error::other)?;
            let mut chunk = Vec::with_capacity(size);
            if source.by_ref().take(count).read_to_end(&mut chunk)? != size {
                return Err(io::Error::from(io::ErrorKind::UnexpectedEof).into());
            }
            hash.update(&chunk);
            self.queue_chunk(id, chunk, deadline)?;
            remaining -= count;
        }
        if source.read(&mut [0])? != 0 || Digest(hash.finalize()) != seal.sha256 {
            return Err(wire::invalid("bulk source does not match seal").into());
        }
        self.queue_chunk(id, Vec::new(), deadline)
    }

    fn queue_chunk(&self, id: u64, chunk: Vec<u8>, deadline: Instant) -> Result<()> {
        let mut state = self.state();
        loop {
            state.check_open()?;
            if Instant::now() >= deadline {
                return Err(io::Error::from(io::ErrorKind::TimedOut).into());
            }
            let Some(pending) = state.pending.get(&id) else {
                return Err(wire::invalid("restore request missing").into());
            };
            if pending.sent && state.outbound.is_none() {
                state.outbound = Some((id, chunk));
                self.changed.notify_all();
                return Ok(());
            }
            state = self.deadline(state, deadline);
        }
    }

    pub(super) fn capture_chunk(&self, id: u64, chunk: Vec<u8>) -> io::Result<()> {
        let mut state = self.state();
        loop {
            let pending = state
                .pending
                .get(&id)
                .is_some_and(|p| p.sent && p.result.is_none());
            let capture = state
                .capture
                .as_mut()
                .filter(|c| pending && c.id == id && !c.ended)
                .ok_or_else(|| wire::invalid("unexpected bulk stream or ended stream"))?;
            if chunk.is_empty() {
                capture.ended = true;
                return Ok(());
            }
            let total = capture.total + u64::try_from(chunk.len()).map_err(io::Error::other)?;
            if total > capture.max {
                return Err(wire::invalid("capture exceeds declared bound"));
            }
            if capture.chunks.len() < 4 {
                capture.total = total;
                capture.chunks.push_back(chunk);
                self.changed.notify_all();
                return Ok(());
            }
            let deadline = capture.deadline;
            if state.closed.is_some() || Instant::now() >= deadline {
                return Err(wire::invalid("capture sink did not drain"));
            }
            state = self.deadline(state, deadline);
        }
    }
}
