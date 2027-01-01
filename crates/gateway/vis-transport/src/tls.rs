//! Platform trust and TLS over an already connected stream.
//! The caller owns endpoint policy, DNS, dialing, timeouts and redirects.
use rustls::{
    ClientConfig,
    pki_types::{CertificateDer, ServerName, pem::PemObject},
};
use rustls_platform_verifier::Verifier;
use std::{fs, io, io::Read, path::Path, sync::Arc};
use tokio::io::{AsyncRead, AsyncWrite};
use tokio_rustls::{TlsConnector, client::TlsStream};

const MAX_BUNDLE: u32 = 8 * 1024 * 1024;

pub fn system() -> io::Result<ClientConfig> {
    build(vec![])
}

/// Without platform roots (for example, Linux with no CA bundle), trust no root:
/// each TLS connection then fails, and the process continues.
pub fn system_or_no_roots() -> ClientConfig {
    system().unwrap_or_else(|_| no_roots())
}

#[expect(deprecated, reason = "use ring on each supported native target")]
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

/// Extend platform trust with an explicit PEM bundle. An invalid bundle is an error.
pub fn from_file(path: &Path) -> io::Result<ClientConfig> {
    let mut buffer = Vec::new();
    fs::File::open(path)?
        .take(u64::from(MAX_BUNDLE.saturating_add(1)))
        .read_to_end(&mut buffer)?;
    if u32::try_from(buffer.len()).map_err(io::Error::other)? > MAX_BUNDLE {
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

#[expect(deprecated, reason = "use ring on each supported native target")]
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

#[derive(Clone, Copy, Debug)]
pub enum Protocol {
    Http1,
    Http2,
}

pub struct Connector(TlsConnector);

impl std::fmt::Debug for Connector {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Connector").finish_non_exhaustive()
    }
}

impl Connector {
    pub fn new(mut config: ClientConfig) -> Self {
        config.alpn_protocols = vec![b"http/1.1".to_vec()];
        Self(TlsConnector::from(Arc::new(config)))
    }

    /// Verify the origin host, not the resolved address or proxy name.
    pub async fn connect<S: AsyncRead + AsyncWrite + Unpin>(
        &self,
        host: &str,
        io: S,
        protocol: Protocol,
    ) -> io::Result<TlsStream<S>> {
        let name = ServerName::try_from(host.to_owned())
            .map_err(|_| io::Error::new(io::ErrorKind::InvalidInput, "Invalid TLS host"))?;
        match protocol {
            Protocol::Http1 => self.0.connect(name, io).await,
            Protocol::Http2 => {
                let stream = self
                    .0
                    .with_alpn(vec![b"h2".to_vec()])
                    .connect(name, io)
                    .await?;
                if stream.get_ref().1.alpn_protocol() != Some(b"h2") {
                    return Err(io::Error::other("Server did not negotiate HTTP/2"));
                }
                Ok(stream)
            }
        }
    }
}
