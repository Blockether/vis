//! Migration has no default decoder. Qualify an exact confined converter before use.

use super::*;
use crate::host::runtime::checkpoint::{ledger, legacy};
use std::{fs::File, io::Write};
use vis_store::{CheckpointCodec, RuntimeCheckpoint};

/// A host-reviewed one-shot interpreter with no callbacks, user environment,
/// network or workspace access. Implementations must check the legacy manifest,
/// bound each decoded entry and total expansion, and never replay embedded code.
/// On any failure the launcher must reap the whole converter tree.
pub(crate) trait ConfinedConverter: Send + 'static {
    fn accepts(
        &self,
        source_pin: &str,
        format: &StateFormat,
        target_pin: &str,
        codec: &CheckpointCodec,
    ) -> bool;
    fn transcode(
        self,
        input: legacy::Input,
        output: &mut (dyn Write + Send),
    ) -> io::Result<ledger::Report>;
}

pub(crate) struct Conversion {
    pub home: PathBuf,
    pub review_store: PathBuf,
    pub source: Package,
    pub destination: Package,
}

impl Conversion {
    /// Check review, old pin, codec and converter version before reading any state.
    /// The new pair is published only after a fresh target acknowledges restore.
    pub(crate) async fn run(
        self,
        generation: &mut ledger::Generation,
        store: &NativeStore,
        turn: String,
        converter: impl ConfinedConverter,
        restore_target: impl FnOnce(File, RuntimeCheckpoint) -> io::Result<()> + Send + 'static,
    ) -> io::Result<Vec<ledger::Omission>> {
        let (key, old_pin, codec) = generation.legacy_key()?;
        let session = key.session.clone();
        let runtime_id = key.runtime.clone();
        let old_pin = old_pin.to_owned();
        let codec = codec.clone();
        let (old_format, new_pin, home, converter) = crate::host::spawn_blocking(move || {
            let new_pin = reviewed_pin(&self.destination, &self.review_store, 2)?;
            let format = self.format(&runtime_id, &old_pin, &codec)?;
            if !converter.accepts(&old_pin, &format, &new_pin, &codec) {
                return Err(io::Error::new(
                    io::ErrorKind::Unsupported,
                    "No approved legacy checkpoint decoder for this pin.",
                ));
            }
            Ok((format, new_pin, self.home, converter))
        })
        .await
        .map_err(io::Error::other)??;
        generation
            .convert(
                store,
                turn,
                new_pin,
                move |sink| {
                    let input = legacy::conversion_input(&home, &session, &old_format)?;
                    converter.transcode(input, sink)
                },
                restore_target,
            )
            .await
    }

    fn format(
        &self,
        runtime: &str,
        old_pin: &str,
        codec: &CheckpointCodec,
    ) -> io::Result<StateFormat> {
        let invalid =
            || io::Error::other("The reviewed legacy checkpoint package or codec does not match.");
        if self.source.descriptor().id != runtime
            || self.destination.descriptor().id != runtime
            || reviewed_pin(&self.source, &self.review_store, 1)? != old_pin
            || state_format(&self.destination).as_ref() != Some(&(codec.id.clone(), codec.version))
        {
            return Err(invalid());
        }
        let (format_id, version) = state_format(&self.source).ok_or_else(invalid)?;
        Ok(StateFormat {
            runtime_id: runtime.into(),
            format_id,
            format_version: std::num::NonZeroU64::new(version).ok_or_else(invalid)?,
        })
    }
}

fn reviewed_pin(package: &Package, store: &Path, protocol: u8) -> io::Result<String> {
    let descriptor = package.descriptor();
    if descriptor.protocol_for(Role::Session) != Some(protocol) {
        return Err(io::Error::other(
            "Wrong session wire for legacy conversion.",
        ));
    }
    Ok(format!(
        "{}/{}",
        descriptor.version,
        package.reviewed_digest(store)?
    ))
}
