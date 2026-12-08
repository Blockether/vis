use std::{env, fs, io, io::Read, path::Path, sync::Arc};

use rustls::{
    ClientConfig,
    pki_types::{CertificateDer, pem::PemObject},
};
use rustls_platform_verifier::Verifier;

const MAX_BUNDLE: usize = 8 * 1024 * 1024;

pub(super) fn from_env() -> io::Result<ClientConfig> {
    let source = [
        "VIS_CA_CERT",
        "VIS_SYSTEM_CA_CERT",
        "SSL_CERT_FILE",
        "CURL_CA_BUNDLE",
    ]
    .into_iter()
    .find_map(|name| {
        env::var_os(name)
            .filter(|path| !path.is_empty())
            .map(|path| (name, path))
    });
    if let Some((name, path)) = source {
        return from_file(Path::new(&path)).map_err(|error| {
            io::Error::other(format!("Cannot load TLS roots from {name}: {error}"))
        });
    }
    if ["VIS_TRUSTSTORE", "VIS_SYSTEM_TRUSTSTORE"]
        .into_iter()
        .any(|key| env::var_os(key).is_some_and(|path| !path.is_empty()))
    {
        return Err(io::Error::other(
            "Set VIS_CA_CERT to a PEM bundle. The gateway cannot read trust store files.",
        ));
    }
    system()
}

pub(super) fn system() -> io::Result<ClientConfig> {
    build(vec![])
}

/// Without platform roots (for example, Linux with no CA bundle), trust no root:
/// each TLS connection then fails, and the process continues.
pub(super) fn system_or_no_roots() -> ClientConfig {
    system().unwrap_or_else(|_| no_roots())
}

#[allow(deprecated, reason = "use ring on each supported native target")]
#[expect(
    clippy::expect_used,
    reason = "the ring provider supports the default TLS versions"
)]
fn no_roots() -> ClientConfig {
    ClientConfig::builder_with_provider(Arc::new(rustls::crypto::ring::default_provider()))
        .with_safe_default_protocol_versions()
        .expect("ring supports TLS 1.2 and 1.3")
        .with_root_certificates(rustls::RootCertStore::empty())
        .with_no_client_auth()
}

pub(super) fn from_file(path: &Path) -> io::Result<ClientConfig> {
    let mut buffer = Vec::new();
    fs::File::open(path)?
        .take(MAX_BUNDLE as u64 + 1)
        .read_to_end(&mut buffer)?;
    if buffer.len() > MAX_BUNDLE {
        return Err(io::Error::other(
            "The TLS root bundle is larger than 8 MiB.",
        ));
    }
    let roots = CertificateDer::pem_slice_iter(&buffer)
        .collect::<Result<Vec<_>, _>>()
        .map_err(io::Error::other)?;
    if roots.is_empty() {
        return Err(io::Error::other(
            "The TLS root bundle contains no certificates.",
        ));
    }
    build(roots)
}

#[allow(deprecated, reason = "use ring on each supported native target")]
fn build(roots: Vec<CertificateDer<'static>>) -> io::Result<ClientConfig> {
    let provider = Arc::new(rustls::crypto::ring::default_provider());
    // An empty extra store must not create a Windows certificate chain engine.
    let verifier = if roots.is_empty() {
        Verifier::new(provider.clone())
    } else {
        Verifier::new_with_extra_roots(roots, provider.clone())
    }
    .map_err(io::Error::other)?;
    Ok(ClientConfig::builder_with_provider(provider)
        .with_safe_default_protocol_versions()
        .map_err(io::Error::other)?
        .dangerous()
        .with_custom_certificate_verifier(Arc::new(verifier))
        .with_no_client_auth())
}
