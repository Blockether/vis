//! One-shot descriptor handoff from a session runtime to its shell.
//!
//! The runtime sends one datagram before a launch request that names
//! `pass_fds`. Its payload is an 8-byte little-endian sequence number that
//! must grow on every send; its SCM_RIGHTS message holds the descriptors in
//! `pass_fds` order. A truncated message, a wrong count or an old sequence
//! number is refused, and every received descriptor is closed.

use crate::Error;
use rustix::{
    io::{FdFlags, fcntl_setfd},
    net::{
        AddressFamily, RecvAncillaryBuffer, RecvAncillaryMessage, RecvFlags, ReturnFlags,
        SocketFlags, SocketType, recvmsg, socketpair,
    },
};
use std::{io::IoSliceMut, mem::MaybeUninit, os::fd::OwnedFd, sync::Mutex};

/// The gateway end of a session's descriptor socket.
#[derive(Debug)]
pub struct FdChannel {
    socket: OwnedFd,
    last: Mutex<Option<u64>>,
}

impl FdChannel {
    /// Make the session socket pair. Give the second end to the runtime.
    pub fn pair() -> std::io::Result<(Self, OwnedFd)> {
        #[cfg(target_os = "linux")]
        let flags = SocketFlags::CLOEXEC;
        #[cfg(not(target_os = "linux"))]
        let flags = SocketFlags::empty();
        let (gateway, runtime) = socketpair(AddressFamily::UNIX, SocketType::DGRAM, flags, None)?;
        // macOS has no SOCK_CLOEXEC. The runtime launch clears it on its end.
        fcntl_setfd(&gateway, FdFlags::CLOEXEC)?;
        fcntl_setfd(&runtime, FdFlags::CLOEXEC)?;
        Ok((
            Self {
                socket: gateway,
                last: Mutex::new(None),
            },
            runtime,
        ))
    }

    /// Take the one queued handoff and check that it holds exactly `count` descriptors.
    pub fn receive(&self, count: usize) -> Result<Vec<OwnedFd>, Error> {
        let refused = |why: &str| Error::tool(format!("pass_fds: {why}"));
        let mut space = [MaybeUninit::uninit();
            rustix::cmsg_space!(ScmRights(
                vis_guest::runtime::services::shell::MAX_PASS_FDS + 1
            ))];
        let mut control = RecvAncillaryBuffer::new(&mut space);
        let mut payload = [0_u8; 9];
        #[cfg(target_os = "linux")]
        let flags = RecvFlags::DONTWAIT | RecvFlags::CMSG_CLOEXEC;
        #[cfg(not(target_os = "linux"))]
        let flags = RecvFlags::DONTWAIT;
        let message = recvmsg(
            &self.socket,
            &mut [IoSliceMut::new(&mut payload)],
            &mut control,
            flags,
        )
        .map_err(|error| {
            if error == rustix::io::Errno::AGAIN {
                refused("the runtime sent no descriptors for this launch.")
            } else {
                refused(&format!("the descriptor channel failed: {error}."))
            }
        })?;
        // Own every descriptor first, so each one closes on any refusal below.
        let mut fds = Vec::new();
        for item in control.drain() {
            if let RecvAncillaryMessage::ScmRights(rights) = item {
                fds.extend(rights);
            }
        }
        for fd in &fds {
            fcntl_setfd(fd, FdFlags::CLOEXEC)
                .map_err(|error| refused(&format!("could not mark a descriptor: {error}.")))?;
        }
        if message
            .flags
            .intersects(ReturnFlags::CTRUNC | ReturnFlags::TRUNC)
        {
            return Err(refused("the handoff was truncated."));
        }
        let sequence = <[u8; 8]>::try_from(payload.get(..message.bytes.min(9)).unwrap_or_default())
            .map(u64::from_le_bytes)
            .map_err(|_| refused("the handoff has no 8-byte sequence number."))?;
        if fds.len() != count {
            return Err(refused(&format!(
                "the runtime sent {} descriptors for {count} targets.",
                fds.len()
            )));
        }
        let mut last = self
            .last
            .lock()
            .map_err(|_| refused("the descriptor channel is poisoned."))?;
        if last.is_some_and(|last| sequence <= last) {
            return Err(refused("the handoff was already used."));
        }
        *last = Some(sequence);
        Ok(fds)
    }
}

#[cfg(test)]
mod tests {
    use super::FdChannel;
    use rustix::net::{SendAncillaryBuffer, SendAncillaryMessage, SendFlags, sendmsg};
    use std::{
        io::{IoSlice, Read, Write},
        mem::MaybeUninit,
        os::fd::{AsFd, BorrowedFd, OwnedFd},
    };

    fn send(socket: &OwnedFd, payload: &[u8], fds: &[BorrowedFd<'_>]) {
        let mut space = [MaybeUninit::uninit(); rustix::cmsg_space!(ScmRights(80))];
        let mut control = SendAncillaryBuffer::new(&mut space);
        if !fds.is_empty() {
            assert!(control.push(SendAncillaryMessage::ScmRights(fds)));
        }
        sendmsg(
            socket,
            &[IoSlice::new(payload)],
            &mut control,
            SendFlags::empty(),
        )
        .unwrap();
    }

    fn refusal(channel: &FdChannel, count: usize) -> String {
        format!("{:?}", channel.receive(count).unwrap_err())
    }

    #[test]
    fn descriptors_arrive_once_in_order_and_bad_handoffs_close_them() {
        let (channel, runtime) = FdChannel::pair().unwrap();
        assert!(refusal(&channel, 1).contains("sent no descriptors"));

        let (mut reader, writer) = std::io::pipe().unwrap();
        let (other, _keep) = std::io::pipe().unwrap();
        send(
            &runtime,
            &7_u64.to_le_bytes(),
            &[writer.as_fd(), other.as_fd()],
        );
        let got = channel.receive(2).unwrap();
        let mut first = std::fs::File::from(got.into_iter().next().unwrap());
        first.write_all(b"ok").unwrap();
        drop((first, writer));
        let mut text = String::new();
        reader.read_to_string(&mut text).unwrap();
        assert_eq!(text, "ok");

        // Replay: the same or an older sequence number.
        send(&runtime, &7_u64.to_le_bytes(), &[other.as_fd()]);
        assert!(refusal(&channel, 1).contains("already used"));
        // Wrong count.
        send(&runtime, &8_u64.to_le_bytes(), &[other.as_fd()]);
        assert!(refusal(&channel, 2).contains("1 descriptors for 2"));
        // No sequence number.
        send(&runtime, b"x", &[other.as_fd()]);
        assert!(refusal(&channel, 1).contains("sequence"));
        // More descriptors than the control buffer holds: truncated.
        let many: Vec<_> = (0..70).map(|_| other.as_fd()).collect();
        send(&runtime, &9_u64.to_le_bytes(), &many);
        let answer = refusal(&channel, 70);
        assert!(answer.contains("truncated"), "{answer}");
        // A later good handoff still works.
        send(&runtime, &10_u64.to_le_bytes(), &[other.as_fd()]);
        assert_eq!(channel.receive(1).unwrap().len(), 1);
    }
}
