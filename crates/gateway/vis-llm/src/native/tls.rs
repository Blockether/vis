//! Environment overrides apply only to callers opting into the host settings.
use rustls::ClientConfig;
use std::{ffi::OsString, io, path::PathBuf};
use vis_contract::env::Var;
use vis_transport::tls::{from_file, system};

pub(super) fn from_env(read: fn(Var) -> Option<OsString>) -> io::Result<ClientConfig> {
    let source = [Var::CaCert, Var::SslCertFile, Var::CurlCaBundle]
        .into_iter()
        .find_map(|var| Some((var, PathBuf::from(read(var)?))));
    if let Some((var, path)) = source {
        return from_file(&path).map_err(|error| {
            io::Error::other(format!("Cannot load TLS roots from {var}: {error}"))
        });
    }
    system()
}
