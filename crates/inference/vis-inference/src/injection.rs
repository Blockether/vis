//! Install the pinned prompt-injection classifier. The gateway calls this only
//! when a person asks for the model; request handling never downloads anything.
//!
//! The bytes land in `<home>/models/injection.vbrt`, the file the jail guard
//! reads. A file that does not match the pin is never replaced, so a model
//! someone built by hand or from another checkout stays where it is.

use crate::assets::{Transfer, field, pinned};
use crate::catalog;
use serde_json::Value;
use std::{
    fs::{self, OpenOptions},
    io,
    path::{Path, PathBuf},
};

/// The model file, relative to `<home>/models`.
fn destination(home: &Path) -> PathBuf {
    home.join("models")
        .join(field(catalog::injection(), "file"))
}

/// Download the pinned classifier into the model tree. Returns its path and the
/// SHA-256 pin for `jail.injection_model_sha256`.
///
/// The visible file appears only after the size and digest match, and a cached
/// copy under `.vis-downloads` is reused instead of a second transfer.
pub fn install(home: &Path) -> io::Result<(PathBuf, String)> {
    let pin = catalog::injection();
    let destination = destination(home);
    install_pin(pin, &destination, Transfer::default())?;
    Ok((destination, field(pin, "sha256").to_owned()))
}

fn install_pin(pin: &Value, destination: &Path, http: Transfer<'_>) -> io::Result<()> {
    if destination.exists() {
        return ensure_pinned(destination, pin);
    }
    let parent = destination
        .parent()
        .ok_or_else(|| io::Error::other("Invalid model directory"))?;
    fs::create_dir_all(parent)?;
    let partials = parent.join(".vis-downloads").join(field(pin, "id"));
    fs::create_dir_all(&partials)?;
    // Keep the lock file so two gateways always lock the same file.
    let lock = OpenOptions::new()
        .write(true)
        .create(true)
        .truncate(false)
        .open(partials.join("lock"))?;
    lock.lock()?;
    // Another gateway may have published the model while this one waited.
    if destination.exists() {
        return ensure_pinned(destination, pin);
    }
    // The transfer keeps a partial file for resume and checks the pin before it
    // returns. Curl bounds the wait: 15 s to connect, 30 minutes in total.
    let part = super::assets::fetch(pin, &partials, http, |_| ())?;
    // Link, never rename: the publish fails instead of replacing a file that
    // appeared after the check above.
    match fs::hard_link(&part, destination) {
        Ok(()) => {
            fs::remove_file(&part).ok();
            Ok(())
        }
        Err(error) if error.kind() == io::ErrorKind::AlreadyExists => {
            ensure_pinned(destination, pin)
        }
        Err(error) => Err(error),
    }
}

fn ensure_pinned(path: &Path, pin: &Value) -> io::Result<()> {
    if pinned(path, pin)? {
        return Ok(());
    }
    Err(io::Error::other(format!(
        "{} is not the pinned injection model; Vis does not replace it",
        path.display()
    )))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::assets::loopback;
    use crate::nonce;
    use serde_json::json;
    use std::{
        io::{BufRead, Write},
        net::TcpListener,
        time::{Duration, Instant},
    };
    use vis_codec::etag::sha256_hex;

    const BODY: &[u8] = b"VBRTmodel";

    fn scratch() -> PathBuf {
        let home = std::env::temp_dir().join(format!("vis-injection-{}", nonce().unwrap()));
        fs::create_dir(&home).unwrap();
        home
    }

    fn pin(url: &str) -> Value {
        json!({"id":"fixture", "file":"injection.vbrt", "bytes":BODY.len(),
            "sha256":sha256_hex(BODY), "url":url})
    }

    /// Answer one plain HTTP request on loopback and record what arrived.
    fn mock_http() -> (u16, std::thread::JoinHandle<Vec<String>>) {
        let server = TcpListener::bind(("127.0.0.1", 0)).unwrap();
        let port = server.local_addr().unwrap().port();
        server.set_nonblocking(true).unwrap();
        let worker = std::thread::spawn(move || {
            let until = Instant::now() + Duration::from_secs(8);
            let (stream, _) = loop {
                match server.accept() {
                    Ok(accepted) => break accepted,
                    Err(error) if error.kind() == io::ErrorKind::WouldBlock => {
                        assert!(Instant::now() < until, "no download request");
                        std::thread::sleep(Duration::from_millis(10));
                    }
                    Err(error) => panic!("mock HTTP accept: {error}"),
                }
            };
            // BSD accept keeps the listener's non-blocking flag.
            stream.set_nonblocking(false).unwrap();
            stream
                .set_read_timeout(Some(Duration::from_secs(3)))
                .unwrap();
            let mut reader = io::BufReader::new(&stream);
            let mut request = String::new();
            loop {
                let mut line = String::new();
                assert!(reader.read_line(&mut line).unwrap() > 0);
                if line == "\r\n" {
                    break;
                }
                request.push_str(&line.to_ascii_lowercase());
            }
            let mut reply = format!(
                "HTTP/1.1 200 OK\r\nContent-Length: {}\r\nConnection: close\r\n\r\n",
                BODY.len()
            );
            reply.push_str(std::str::from_utf8(BODY).unwrap());
            (&stream).write_all(reply.as_bytes()).unwrap();
            vec![request]
        });
        (port, worker)
    }

    #[test]
    fn install_publishes_the_pinned_bytes_and_keeps_another_model() {
        let home = scratch();
        let model = destination(&home);
        let (port, worker) = mock_http();
        let pin = pin(&format!("http://127.0.0.1:{port}/model"));
        install_pin(&pin, &model, loopback()).unwrap();
        assert_eq!(fs::read(&model).unwrap(), BODY);
        // The verified copy is published, so it is not kept twice.
        let partials = home.join("models/.vis-downloads/fixture");
        assert_eq!(
            fs::read_dir(&partials)
                .unwrap()
                .flatten()
                .filter(|row| row.path().extension().is_some_and(|ext| ext == "part"))
                .count(),
            0
        );
        // A second install reads the file it already has and stays offline.
        install_pin(&pin, &model, loopback()).unwrap();
        assert_eq!(worker.join().unwrap().len(), 1);
        fs::write(&model, b"custom").unwrap();
        let error = install_pin(&pin, &model, loopback()).unwrap_err();
        assert!(error.to_string().contains("does not replace"));
        assert_eq!(fs::read(&model).unwrap(), b"custom");
        let _ = fs::remove_dir_all(home);
    }

    #[test]
    fn a_cached_verified_copy_installs_without_network() {
        let home = scratch();
        let partials = home.join("models/.vis-downloads/fixture");
        fs::create_dir_all(&partials).unwrap();
        fs::write(partials.join(format!("{}.part", sha256_hex(BODY))), BODY).unwrap();
        let model = destination(&home);
        // The URL is unreachable, so only the cached copy can satisfy the pin.
        install_pin(&pin("https://invalid.invalid/model"), &model, loopback()).unwrap();
        assert_eq!(fs::read(&model).unwrap(), BODY);
        let _ = fs::remove_dir_all(home);
    }

    #[test]
    fn manifest_pins_one_verified_assets_pack_file() {
        let pin = catalog::injection();
        assert_eq!(field(pin, "file"), "injection.vbrt");
        assert_eq!(field(pin, "license"), "Apache-2.0");
        assert_eq!(pin["bytes"].as_u64(), Some(149_311_204));
        assert_eq!(
            field(pin, "sha256"),
            "ac548794db5bca8aeaaf000985156ab771d8bf00fdf33e6ad9f0e4cb69bf1b0f"
        );
        assert_eq!(
            field(pin, "url"),
            "https://github.com/Blockether/vis/releases/download/assets-pack/horizon-small-q8.vbrt"
        );
    }
}
