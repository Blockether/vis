//! Private metadata adapter. No host paths or filesystem errors cross the boundary.
use super::project_admin::{Action, Pin, Requests};
use crate::client_proof::{authority::Client, credentials::Approved, enrollment::Target};
use std::{fs::File, io};
use vis_store::{Error, Result};

pub(crate) struct FileSize {
    target: Target,
    project: String,
    pin: Pin,
    bytes: u64,
}

impl Requests<'_> {
    /// The host must open beneath its pinned project directory, never by joining
    /// an unchecked path. Lexical validation alone does not confine symlinks.
    pub(crate) fn file_size(
        &mut self,
        client: Client<'_, impl Approved>,
        project: &str,
        pin: &Pin,
        relative: &str,
        open: impl FnOnce(&str, &str) -> io::Result<File>,
    ) -> Result<FileSize> {
        if relative.contains(['\\', ':', '\0'])
            || relative
                .split('/')
                .any(|part| matches!(part, "" | "." | ".."))
        {
            return Err(Error::Closed);
        }
        let target = client.target;
        self.perform(client, project, pin, Action::Read, || Ok(()))
            .map_err(|_| Error::Closed)?;
        // Do not hold the credential lock across filesystem I/O.
        let metadata = open(project, relative)
            .and_then(|file| file.metadata())
            .map_err(|_| Error::Closed)?;
        if !metadata.is_file() {
            return Err(Error::Closed);
        }
        Ok(FileSize {
            target,
            project: project.to_owned(),
            pin: pin.clone(),
            bytes: metadata.len(),
        })
    }
}

impl FileSize {
    /// Commit to the local response queue synchronously; never wait for the peer.
    pub(crate) fn publish(
        self,
        requests: &mut Requests<'_>,
        client: Client<'_, impl Approved>,
        send: impl FnOnce(u64),
    ) -> Result<()> {
        if self.target != client.target {
            return Err(Error::Closed);
        }
        requests
            .perform(client, &self.project, &self.pin, Action::Read, || {
                send(self.bytes);
                Ok(())
            })
            .map_err(|_| Error::Closed)
    }
}
