use crate::catalog::{Asset, Digest, Pin};
use crate::{env_path, lock, nonce};
use std::{
    collections::HashMap,
    fs::{self, File, OpenOptions},
    io::{self, Read, Write},
    path::{Path, PathBuf},
    process::{Command, Stdio},
    sync::{Arc, Mutex},
    time::Duration,
};
use vis_contract::{
    env::Var,
    nullable::Nullable,
    voice::{SpeechModelState, SpeechModelStatus},
};

#[derive(Debug)]
pub(crate) struct Assets {
    root: PathBuf,
    manifest: Vec<Asset>,
    downloads: Mutex<HashMap<String, SpeechModelState>>,
}

impl Assets {
    pub(crate) fn new(home: &Path) -> Self {
        Self::at(env_path(Var::SpeechModelsDir).unwrap_or_else(|| home.join("models")))
    }

    pub(crate) fn at(root: PathBuf) -> Self {
        Self {
            root,
            manifest: crate::catalog::speech(),
            downloads: Mutex::default(),
        }
    }

    #[expect(
        clippy::expect_used,
        reason = "Callers pass ID constants that the embedded manifest contains"
    )]
    pub(crate) fn entry(&self, id: &str) -> &Asset {
        self.manifest
            .iter()
            .find(|row| row.id == id)
            .expect("known asset")
    }

    pub(crate) fn dir(&self, asset: &Asset) -> PathBuf {
        self.root.join(&asset.install_dir)
    }

    pub(crate) fn spoken_sample(&self, engine: &str, file: &str) -> PathBuf {
        self.root
            .join(format!("{engine}-samples-spoken"))
            .join(file)
    }

    pub(crate) fn required(&self, engine: &str) -> Result<Vec<&Asset>, String> {
        let assets = match engine {
            crate::asr::ENGINE => {
                vec![self.entry(crate::asr::ASSET), self.entry(crate::vad::ASSET)]
            }
            _ => return Err("The model engine is not available".into()),
        };
        Ok(assets)
    }

    pub(crate) fn installed(&self, asset: &Asset) -> bool {
        complete(asset, &self.dir(asset))
    }

    pub(crate) fn state(&self, needed: &[&Asset], native_ready: bool) -> SpeechModelState {
        let jobs = lock(&self.downloads);
        let count = needed.len().saturating_add(usize::from(native_ready));
        let mut ready = usize::from(native_ready);
        let mut progress: u64 = if native_ready { 100 } else { 0 };
        let mut phase = None;
        for asset in needed {
            if self.installed(asset) {
                ready = ready.saturating_add(1);
                progress = progress.saturating_add(100);
            } else if let Some(row) = jobs.get(&asset.id) {
                if row.status == SpeechModelStatus::Failed {
                    return row.clone();
                }
                progress = progress.saturating_add(row.progress.unwrap_or_default());
                phase = phase.or(row.phase.as_deref());
            }
        }
        if ready == count {
            SpeechModelState::new(SpeechModelStatus::Ready)
        } else if let Some(phase) = phase {
            transfer(phase, progress / u64::try_from(count).unwrap_or(u64::MAX))
        } else {
            SpeechModelState::new(SpeechModelStatus::Absent)
        }
    }

    pub(crate) fn start(self: &Arc<Self>, asset: &Asset) {
        let id = asset.id.clone();
        let mut jobs = lock(&self.downloads);
        let ready = self.installed(asset)
            && (transcription_license(asset).is_none()
                || matches_text(
                    &self.dir(asset).join("MODEL-NOTICE.txt"),
                    model_notice(asset).as_bytes(),
                ));
        if ready
            || jobs
                .get(&id)
                .is_some_and(|job| job.status == SpeechModelStatus::Downloading)
        {
            return;
        }
        jobs.insert(id.clone(), transfer("downloading", 0));
        drop(jobs);
        let assets = self.clone();
        let asset = asset.clone();
        tokio::task::spawn_blocking(move || {
            let result = install(&asset, &assets.dir(&asset), |phase, progress| {
                lock(&assets.downloads).insert(id.clone(), transfer(phase, progress));
            });
            let mut jobs = lock(&assets.downloads);
            if result.is_ok() {
                jobs.remove(&id);
            } else {
                let error = format!("Could not install {id} from any source");
                jobs.insert(id, failed(error));
            }
        });
    }
}

fn transcription_license(asset: &Asset) -> Option<&'static [u8]> {
    match asset.id.as_str() {
        crate::asr::ASSET => Some(include_bytes!("../licenses/gigaam.txt")),
        crate::vad::ASSET => Some(include_bytes!("../licenses/fireredvad.txt")),
        _ => None,
    }
}

fn matches_text(path: &Path, text: &[u8]) -> bool {
    path.metadata()
        .is_ok_and(|m| m.is_file() && u64::try_from(text.len()) == Ok(m.len()))
        && fs::read(path).is_ok_and(|bytes| bytes == text)
}

pub(crate) fn complete(asset: &Asset, dir: &Path) -> bool {
    inventory_present(asset, dir)
        && transcription_license(asset)
            .is_none_or(|text| matches_text(&dir.join("LICENSE.txt"), text))
}

// The C API distinguishes incomplete downloads from same-size corrupt files.
pub(crate) fn inventory_present(asset: &Asset, dir: &Path) -> bool {
    let revision = asset.revision.as_deref();
    if let Some(revision) = revision
        && !fs::read_to_string(dir.join(".vis-verified")).is_ok_and(|text| text.trim() == revision)
    {
        return false;
    }
    // Both transcription models have a fixed inventory but no revision receipt.
    if revision.is_some() || matches!(asset.id.as_str(), crate::asr::ASSET | crate::vad::ASSET) {
        // Speech models may link to a shared cache. Revision receipts cover regular files only.
        let metadata = |path: &Path| match revision {
            Some(_) => fs::symlink_metadata(path),
            None => fs::metadata(path),
        };
        return asset.requires.iter().all(|name| {
            let path = dir.join(name);
            asset
                .files()
                .iter()
                .find(|file| file.path == *name)
                .is_some_and(|file| {
                    metadata(&path).is_ok_and(|m| m.is_file() && Some(m.len()) == file.bytes)
                })
        });
    }
    asset.requires.iter().all(|file| dir.join(file).is_file())
}

fn model_notice(asset: &Asset) -> String {
    format!(
        "Modified file: {}\n{}\nSource: {}\n",
        asset.files().first().map_or("", |file| &file.path),
        asset.attribution,
        asset.source_url.as_deref().unwrap_or_default()
    )
}

// Publish through a new file, never truncate a link to a shared cache.
fn publish_text(dir: &Path, name: &str, text: &[u8]) -> io::Result<()> {
    let path = dir.join(name);
    if matches_text(&path, text) {
        return Ok(());
    }
    let temp = dir.join(format!(".vis-notice-{}", nonce()?));
    let mut file = File::create_new(&temp)?;
    let result = file.write_all(text).and_then(|()| fs::rename(&temp, path));
    if result.is_err() {
        fs::remove_file(temp).ok();
    }
    result
}

fn publish_credits(asset: &Asset, dir: &Path) -> io::Result<()> {
    if transcription_license(asset).is_some() {
        publish_text(dir, "MODEL-NOTICE.txt", model_notice(asset).as_bytes())?;
    }
    Ok(())
}

fn transfer(phase: &str, progress: u64) -> SpeechModelState {
    SpeechModelState {
        phase: Some(phase.to_owned()),
        progress: Some(progress),
        ..SpeechModelState::new(SpeechModelStatus::Downloading)
    }
}

pub(crate) fn failed(error: String) -> SpeechModelState {
    SpeechModelState {
        error: Nullable::Value(error),
        ..SpeechModelState::new(SpeechModelStatus::Failed)
    }
}

pub(crate) struct Scratch(pub(crate) PathBuf);
impl Drop for Scratch {
    fn drop(&mut self) {
        fs::remove_dir_all(&self.0).ok();
    }
}

/// Download each file of a source and put it in `files`.
fn fetch_all(
    items: &[Pin],
    partials: &Path,
    files: &Path,
    http: Transfer<'_>,
    report: &mut impl FnMut(&str, u64),
) -> io::Result<()> {
    let total: u64 = items.iter().filter_map(|file| file.bytes).sum();
    let total = total.max(1);
    let mut done = 0u64;
    for file in items {
        let weight = file.bytes.unwrap_or_default();
        let part = cached(file, partials, http, |bytes| {
            let part = weight.saturating_mul(percent(bytes, file)) / 100;
            report("downloading", share(done.saturating_add(part), total));
        })?;
        let output = files.join(&file.path);
        if let Some(parent) = output.parent() {
            fs::create_dir_all(parent)?;
        }
        if fs::hard_link(&part, &output).is_err() {
            fs::copy(part, output)?;
        }
        done = done.saturating_add(weight);
    }
    Ok(())
}

/// Remove unfinished downloads after an install. Best effort.
fn remove_parts(partials: &Path) {
    for file in fs::read_dir(partials).into_iter().flatten().flatten() {
        let path = file.path();
        if path.extension().is_some_and(|ext| ext == "part") {
            fs::remove_file(path).ok();
        }
    }
}

pub(crate) fn install(
    asset: &Asset,
    destination: &Path,
    mut report: impl FnMut(&str, u64),
) -> io::Result<()> {
    let parent = destination
        .parent()
        .ok_or_else(|| io::Error::other("Invalid model directory"))?;
    fs::create_dir_all(parent)?;
    let partials = parent.join(".vis-downloads").join(&asset.id);
    fs::create_dir_all(&partials)?;
    // Keep the lock file so two gateways always lock the same file.
    let lock = OpenOptions::new()
        .write(true)
        .create(true)
        .truncate(false)
        .open(partials.join("lock"))?;
    lock.lock()?;
    if let Some(text) = transcription_license(asset)
        && !matches_text(&destination.join("LICENSE.txt"), text)
        && let Some(weight) = asset.files().first()
        && pinned(&destination.join(&weight.path), weight)?
    {
        publish_text(destination, "LICENSE.txt", text)?;
    }
    if complete(asset, destination) {
        return publish_credits(asset, destination);
    }
    let scratch = Scratch(parent.join(format!(".vis-model-{}", nonce()?)));
    fs::create_dir(&scratch.0)?;
    let files = scratch.0.join("files");
    let token = [Var::HfToken, Var::HuggingFaceHubToken]
        .into_iter()
        .filter_map(Var::text)
        .find(|token| bearer_token(token));
    let (gated, open): (Vec<_>, Vec<_>) = asset
        .sources
        .iter()
        .partition(|source| source.is_token_required);
    let gated = gated.into_iter().filter(|_| token.is_some());
    for source in gated.chain(open) {
        let http = Transfer {
            token: token.as_deref().filter(|_| source.is_token_required),

            #[cfg(test)]
            loopback: false,
        };
        fs::remove_dir_all(&files).ok();
        fs::create_dir(&files)?;
        let result = if let Some(archive) = source.archive() {
            cached(&archive, &partials, http, |bytes| {
                report("downloading", percent(bytes, &archive) * 9 / 10)
            })
            .and_then(|archive| {
                // The pinned digest above authenticates every archive member.
                extract(&archive, &files, |progress| report("extracting", progress))
            })
        } else {
            fetch_all(&source.files, &partials, &files, http, &mut report)
        };
        let nested = files.join(&asset.install_dir);
        let content = if nested.is_dir() {
            nested
        } else {
            files.clone()
        };
        if result.is_err() {
            continue;
        }
        if let Some(revision) = &asset.revision {
            fs::write(content.join(".vis-verified"), format!("{revision}\n"))?;
        }
        if complete(asset, &content) {
            publish_credits(asset, &content)?;
            report("extracting", 99);
            if !complete(asset, destination) && destination.exists() {
                fs::remove_dir_all(destination)?;
            }
            if !complete(asset, destination) {
                fs::rename(content, destination)?;
            }
            remove_parts(&partials);
            return Ok(());
        }
    }
    Err(io::Error::other(
        "No verified source produced all model files",
    ))
}

fn extract(path: &Path, destination: &Path, mut report: impl FnMut(u64)) -> io::Result<()> {
    vis_gateway_core::host_helpers::require()?;
    let mut source = File::open(path)?;
    let total = source.metadata()?.len().max(1);
    let mut tar = Command::new("tar")
        .args(["-xjf", "-", "-C"])
        .arg(destination)
        .stdin(Stdio::piped())
        .stdout(Stdio::null())
        .stderr(Stdio::null())
        .spawn()?;
    let mut input = tar
        .stdin
        .take()
        .ok_or_else(|| io::Error::other("tar has no input"))?;
    let result = (|| {
        let mut bytes = vec![0; 256 * 1024];
        let mut sent = 0u64;
        let mut last = 89;
        loop {
            let n = source.read(&mut bytes)?;
            if n == 0 {
                return Ok(());
            }
            input.write_all(&bytes[..n])?;
            sent = sent.saturating_add(u64::try_from(n).unwrap_or(u64::MAX));
            // The copy is the last tenth of the bar.
            let progress = share(sent, total)
                .saturating_mul(9)
                .div_euclid(100)
                .saturating_add(90);
            if progress > last {
                report(progress);
                last = progress;
            }
        }
    })();
    drop(input);
    let status = tar.wait()?;
    if status.success() {
        result
    } else {
        Err(io::Error::other("Cannot extract model archive"))
    }
}

fn percent(bytes: u64, source: &Pin) -> u64 {
    share(bytes, source.bytes.unwrap_or(1))
}

/// The percentage of `total` that is done. It stays below 100 until the work ends.
fn share(done: u64, total: u64) -> u64 {
    done.saturating_mul(100)
        .checked_div(total)
        .map_or(0, |percent| percent.min(99))
}

fn bearer_token(token: &str) -> bool {
    !token.is_empty()
        && token.len() <= 4096
        && token
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'_' | b'-'))
}

#[derive(Clone, Copy, Default)]
pub(crate) struct Transfer<'a> {
    token: Option<&'a str>,
    #[cfg(test)]
    loopback: bool,
}

impl Transfer<'_> {
    fn protocols(self) -> &'static str {
        #[cfg(test)]
        if self.loopback {
            return "=http";
        }
        "=https"
    }

    fn accepts_token(self, url: &str) -> bool {
        #[cfg(test)]
        if self.loopback {
            return url.starts_with("http://127.0.0.1:");
        }
        url.starts_with("https://huggingface.co/")
    }
}

/// Transfer over loopback for tests. Product code only reaches HTTPS hosts.
#[cfg(test)]
pub(crate) fn loopback() -> Transfer<'static> {
    Transfer {
        token: None,
        loopback: true,
    }
}

/// Keep a verified copy of `source` in `directory`, resuming a partial transfer.
pub(crate) fn fetch(
    source: &Pin,
    directory: &Path,
    http: Transfer<'_>,
    progress: impl FnMut(u64),
) -> io::Result<PathBuf> {
    cached(source, directory, http, progress)
}

/// Check a file against the size and digest pinned for it.
pub(crate) fn pinned(path: &Path, source: &Pin) -> io::Result<bool> {
    let bytes = source.bytes;
    if bytes.is_some_and(|bytes| fs::metadata(path).map_or(true, |meta| meta.len() != bytes)) {
        return Ok(false);
    }
    Ok(model_digest(path)?.matches(bytes, &source.sha256))
}

fn cached(
    source: &Pin,
    directory: &Path,
    http: Transfer<'_>,
    mut progress: impl FnMut(u64),
) -> io::Result<PathBuf> {
    let expected = &source.sha256;
    let path = directory.join(format!("{expected}.part"));
    let total = source.bytes.filter(|n| *n > 0);
    let partial = fs::symlink_metadata(&path)
        .ok()
        .filter(|metadata| metadata.is_file());
    let resume = partial.as_ref().is_some_and(|metadata| {
        let len = metadata.len();
        len > 0 && total.is_some_and(|size| len < size)
    });
    if !resume && partial.is_some() && pinned(&path, source)? {
        progress(fs::metadata(&path)?.len());
        return Ok(path);
    }
    let status = transfer_file(source, &path, resume, http, &mut progress)?;
    // Servers that do not accept ranges must restart the transfer.
    let status = if resume && matches!(status.code(), Some(22 | 33 | 36)) {
        transfer_file(source, &path, false, http, &mut progress)?
    } else {
        status
    };
    verify_transfer(source, &path, status.success())?;
    progress(fs::metadata(&path)?.len());
    Ok(path)
}

fn transfer_file(
    source: &Pin,
    dest: &Path,
    resume: bool,
    http: Transfer<'_>,
    progress: &mut impl FnMut(u64),
) -> io::Result<std::process::ExitStatus> {
    vis_gateway_core::host_helpers::require()?;
    if let Some(parent) = dest.parent() {
        fs::create_dir_all(parent)?;
    }
    if !resume {
        match fs::remove_file(dest) {
            Ok(()) => (),
            Err(err) if err.kind() == io::ErrorKind::NotFound => (),
            Err(err) => return Err(err),
        }
    }
    let url = &source.url;
    if http
        .token
        .is_some_and(|token| !bearer_token(token) || !http.accepts_token(url))
    {
        return Err(io::Error::other("Invalid host or token for gated download"));
    }
    // Curl reads the proxy and the CA file of the person.
    vis_contract::env::login::wait();
    let mut command = Command::new("curl");
    command.args([
        "-q",
        "--fail",
        "--silent",
        "--location",
        "--max-redirs",
        "5",
        "--proto",
        http.protocols(),
        "--proto-redir",
        http.protocols(),
        "--connect-timeout",
        "15",
        "--max-time",
        "1800",
    ]);
    if resume {
        command.args(["--continue-at", "-"]);
    }
    if http.token.is_some() {
        // Curl drops Authorization across origins unless --location-trusted is set.
        // Send the header on stdin, not on the command line or in an error.
        command.args(["--config", "-"]).stdin(Stdio::piped());
    } else {
        command.stdin(Stdio::null());
    }
    #[cfg(test)]
    if http.loopback {
        command.args(["--noproxy", "*"]);
    }
    let mut curl = command
        .arg("--output")
        .arg(dest)
        .arg("--")
        .arg(url)
        .stdout(Stdio::null())
        .stderr(Stdio::null())
        .spawn()?;
    if let Some(token) = http.token {
        let mut input = curl
            .stdin
            .take()
            .ok_or_else(|| io::Error::other("curl has no input"))?;
        if let Err(error) = writeln!(input, "header = \"Authorization: Bearer {token}\"") {
            let _ = curl.kill();
            let _ = curl.wait();
            return Err(error);
        }
    }
    loop {
        match curl.try_wait() {
            Ok(Some(status)) => return Ok(status),
            Ok(None) => {
                if let Ok(metadata) = fs::metadata(dest) {
                    progress(metadata.len());
                }
                std::thread::sleep(Duration::from_millis(250));
            }
            Err(err) => {
                let _ = curl.kill();
                let _ = curl.wait();
                return Err(err);
            }
        }
    }
}

fn verify_transfer(source: &Pin, dest: &Path, success: bool) -> io::Result<()> {
    if !success {
        return Err(io::Error::other("Model download failed"));
    }
    if pinned(dest, source)? {
        Ok(())
    } else {
        fs::remove_file(dest)?;
        Err(io::Error::other(
            "Model download size or checksum does not match",
        ))
    }
}

fn model_digest(dest: &Path) -> io::Result<Digest> {
    let mut file = File::open(dest)?;
    let mut digest = Digest::default();
    let mut buffer = vec![0; 32 * 1024];
    loop {
        let n = file.read(&mut buffer)?;
        if n == 0 {
            break;
        }
        digest.update(&buffer[..n]);
    }
    Ok(digest)
}

/// Write a file so that a reader never gets a part of it.
pub(crate) fn write_atomic(path: &Path, bytes: &[u8]) -> io::Result<()> {
    let pending = path.with_file_name(format!(".voice-{}", nonce()?));
    let result = fs::write(&pending, bytes).and_then(|()| fs::rename(&pending, path));
    let _ = fs::remove_file(pending);
    result
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::catalog::Source;

    fn pin(path: &str, bytes: usize) -> Pin {
        Pin {
            path: path.into(),
            bytes: Some(bytes as u64),
            ..Pin::default()
        }
    }

    #[test]
    fn cached_model_checks_the_digest_and_removes_bad_bytes() {
        let scratch = Scratch(std::env::temp_dir().join(format!("vis-asset-{}", nonce().unwrap())));
        fs::create_dir(&scratch.0).unwrap();
        let expected = "9182cdb55fcda67e1b5b4cf5950eddd82cccddb0963a2f202ad80184fb4723f76";
        let part = scratch.0.join(format!("{expected}.part"));
        let bytes = b"model";
        fs::write(&part, bytes).unwrap();
        let expected = vis_codec::etag::sha256_hex(bytes);
        let cached_path = scratch.0.join(format!("{expected}.part"));
        fs::rename(&part, &cached_path).unwrap();
        let asset = Pin {
            url: "https://invalid.invalid".into(),
            sha256: expected,
            ..pin("", bytes.len())
        };
        assert_eq!(
            cached(&asset, &scratch.0, Transfer::default(), |n| assert_eq!(
                n,
                5
            ))
            .unwrap(),
            cached_path
        );
        fs::write(&cached_path, b"other").unwrap();
        assert!(verify_transfer(&asset, &cached_path, true).is_err());
        assert!(!cached_path.exists());
        fs::write(&cached_path, b"mo").unwrap();
        assert!(verify_transfer(&asset, &cached_path, false).is_err());
        assert!(cached_path.exists());
        fs::write(&cached_path, bytes).unwrap();
        let mut wrong_size = asset;
        wrong_size.bytes = Some(bytes.len() as u64 + 1);
        assert!(verify_transfer(&wrong_size, &cached_path, true).is_err());
        assert!(!cached_path.exists());
    }

    #[test]
    fn transcription_rejects_replaced_licenses_and_backfills_missing_credits() {
        let scratch = Scratch(std::env::temp_dir().join(format!("vis-asset-{}", nonce().unwrap())));
        let store = Assets::at(scratch.0.clone());
        for (id, license) in [
            (
                crate::vad::ASSET,
                include_bytes!("../licenses/fireredvad.txt").as_slice(),
            ),
            (
                crate::asr::ASSET,
                include_bytes!("../licenses/gigaam.txt").as_slice(),
            ),
        ] {
            let mut fixture = store.entry(id).clone();
            let bytes = b"fixture weights";
            let weight = &mut fixture.sources[0].files[0];
            weight.bytes = Some(bytes.len() as u64);
            weight.sha256 = vis_codec::etag::sha256_hex(bytes);
            let asset = &fixture;
            let dir = store.dir(asset);
            fs::create_dir_all(&dir).unwrap();
            let weight = &asset.files()[0];
            let weights = dir.join(&weight.path);
            fs::write(&weights, bytes).unwrap();
            let path = dir.join("LICENSE.txt");
            assert!(!store.installed(asset));
            fs::write(&path, vec![0; license.len()]).unwrap();
            assert!(!store.installed(asset));
            install(asset, &dir, |_, _| panic!("no transfer needed")).unwrap();
            assert!(store.installed(asset));
            assert_eq!(fs::read(&path).unwrap(), license);
            assert!(pinned(&path, &asset.files()[1]).unwrap());
            fs::remove_file(dir.join("MODEL-NOTICE.txt")).unwrap();
            install(asset, &dir, |_, _| panic!("no transfer needed")).unwrap();
            assert_eq!(fs::read(&weights).unwrap(), bytes);
            let notice = fs::read_to_string(dir.join("MODEL-NOTICE.txt")).unwrap();
            assert!(notice.contains(&asset.attribution));
            assert!(notice.contains(&weight.path));
        }
    }

    #[test]
    fn a_truncated_speech_model_needs_installation_even_with_its_license() {
        let scratch = Scratch(std::env::temp_dir().join(format!("vis-asset-{}", nonce().unwrap())));
        let store = Assets::at(scratch.0.clone());
        let vad = store.entry(crate::vad::ASSET);
        let dir = store.dir(vad);
        fs::create_dir_all(&dir).unwrap();
        for file in vad.files() {
            File::create(dir.join(&file.path))
                .unwrap()
                .set_len(file.bytes.unwrap())
                .unwrap();
        }
        fs::write(
            dir.join("LICENSE.txt"),
            include_bytes!("../licenses/fireredvad.txt"),
        )
        .unwrap();
        assert!(store.installed(vad));
        #[cfg(unix)]
        {
            let cached = scratch.0.join("cached.vvad");
            fs::rename(dir.join(crate::vad::FILE), &cached).unwrap();
            std::os::unix::fs::symlink(cached, dir.join(crate::vad::FILE)).unwrap();
            assert!(store.installed(vad));
        }
        fs::write(dir.join(crate::vad::FILE), b"short").unwrap();
        assert!(!store.installed(vad));
    }

    #[test]
    fn revisioned_pack_needs_its_receipt_and_both_pinned_sizes() {
        let scratch = Scratch(std::env::temp_dir().join(format!("vis-asset-{}", nonce().unwrap())));
        fs::create_dir(&scratch.0).unwrap();
        let asset = Asset {
            revision: Some("pinned".into()),
            requires: vec!["model.gguf".into(), "mmproj.gguf".into()],
            sources: vec![Source {
                files: vec![pin("model.gguf", 5), pin("mmproj.gguf", 6)],
                ..Source::default()
            }],
            ..Asset::default()
        };
        fs::write(scratch.0.join("model.gguf"), b"model").unwrap();
        fs::write(scratch.0.join("mmproj.gguf"), b"mmproj").unwrap();
        assert!(!complete(&asset, &scratch.0));
        fs::write(scratch.0.join(".vis-verified"), "wrong\n").unwrap();
        assert!(!complete(&asset, &scratch.0));
        fs::write(scratch.0.join(".vis-verified"), "pinned\n").unwrap();
        assert!(complete(&asset, &scratch.0));
        fs::write(scratch.0.join("mmproj.gguf"), b"short").unwrap();
        assert!(!complete(&asset, &scratch.0));
    }

    fn mock_http(replies: Vec<String>) -> (u16, std::thread::JoinHandle<Vec<String>>) {
        use std::{io::BufRead, net::TcpListener, time::Instant};
        let server = TcpListener::bind(("127.0.0.1", 0)).unwrap();
        let port = server.local_addr().unwrap().port();
        server.set_nonblocking(true).unwrap();
        let worker = std::thread::spawn(move || {
            let mut requests = Vec::new();
            for reply in replies {
                let until = Instant::now() + Duration::from_secs(8);
                let mut stream = loop {
                    match server.accept() {
                        Ok((stream, _)) => break stream,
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
                requests.push(request);
                stream.write_all(reply.as_bytes()).unwrap();
            }
            requests
        });
        (port, worker)
    }

    fn fixture_source(port: u16) -> Pin {
        Pin {
            url: format!("http://127.0.0.1:{port}/model"),
            sha256: "9372c470eeadd5ecd9c3c74c2b3cb633f8e2f2fad799250a0f70d652b6b825e4".into(),
            ..pin("", 5)
        }
    }

    #[test]
    fn range_retry_resumes_and_drops_authorization_on_redirect() {
        let scratch = Scratch(std::env::temp_dir().join(format!("vis-asset-{}", nonce().unwrap())));
        fs::create_dir(&scratch.0).unwrap();
        let (cdn, cdn_worker) = mock_http(vec![
            "HTTP/1.1 206 Partial Content\r\nContent-Length: 3\r\nContent-Range: bytes 2-4/5\r\nConnection: close\r\n\r\ndel".into(),
        ]);
        let (origin, origin_worker) = mock_http(vec![
            "HTTP/1.1 200 OK\r\nContent-Length: 5\r\nConnection: close\r\n\r\nmo".into(),
            format!(
                "HTTP/1.1 302 Found\r\nLocation: http://localhost:{cdn}/asset\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"
            ),
        ]);
        let source = fixture_source(origin);
        let http = Transfer {
            token: Some("fixture"),
            loopback: true,
        };
        assert!(cached(&source, &scratch.0, http, |_| {}).is_err());
        let found = cached(&source, &scratch.0, http, |_| {}).unwrap();
        assert_eq!(fs::read(found).unwrap(), b"model");
        let requests = origin_worker.join().unwrap();
        assert!(
            requests
                .iter()
                .all(|row| row.contains("authorization: bearer fixture\r\n"))
        );
        assert!(requests[1].contains("range: bytes=2-\r\n"));
        let request = &cdn_worker.join().unwrap()[0];
        assert!(!request.contains("authorization:"));
        assert!(request.contains("range: bytes=2-\r\n"));
    }

    #[test]
    fn range_retry_starts_over_if_server_ignores_range() {
        let scratch = Scratch(std::env::temp_dir().join(format!("vis-asset-{}", nonce().unwrap())));
        fs::create_dir(&scratch.0).unwrap();
        let (port, worker) = mock_http(vec![
            "HTTP/1.1 200 OK\r\nContent-Length: 5\r\nConnection: close\r\n\r\nmo".into(),
            "HTTP/1.1 200 OK\r\nContent-Length: 5\r\nConnection: close\r\n\r\nmodel".into(),
            "HTTP/1.1 200 OK\r\nContent-Length: 5\r\nConnection: close\r\n\r\nmodel".into(),
        ]);
        let source = fixture_source(port);
        let http = Transfer {
            token: None,
            loopback: true,
        };
        assert!(cached(&source, &scratch.0, http, |_| {}).is_err());
        let found = cached(&source, &scratch.0, http, |_| {}).unwrap();
        assert_eq!(fs::read(found).unwrap(), b"model");
        let requests = worker.join().unwrap();
        assert!(requests[1].contains("range: bytes=2-\r\n"));
        assert!(!requests[2].contains("range:"));
    }

    #[test]
    fn native_tts_download_progress_counts_the_ready_runtime() {
        let asset = Asset {
            id: "asset".into(),
            install_dir: "asset".into(),
            requires: vec!["model.gguf".into()],
            ..Asset::default()
        };
        let store = Assets {
            root: std::env::temp_dir().join(format!("vis-asset-{}", nonce().unwrap())),
            manifest: Vec::new(),
            downloads: Mutex::default(),
        };
        assert_eq!(
            store.state(&[&asset], true).status,
            SpeechModelStatus::Absent
        );
        store
            .downloads
            .lock()
            .unwrap()
            .insert("asset".into(), transfer("downloading", 38));
        assert_eq!(store.state(&[&asset], true), transfer("downloading", 69));
        assert_eq!(store.state(&[&asset], false), transfer("downloading", 38));
    }

    #[test]
    fn extraction_reports_an_ordered_progress_range() {
        let scratch = Scratch(std::env::temp_dir().join(format!("vis-asset-{}", nonce().unwrap())));
        fs::create_dir(&scratch.0).unwrap();
        let output = scratch.0.join("result");
        fs::create_dir(&output).unwrap();
        fs::write(scratch.0.join("model"), b"fixture").unwrap();
        let archive = scratch.0.join("model.tar.bz2");
        assert!(
            Command::new("tar")
                .args(["-cjf"])
                .arg(&archive)
                .arg("-C")
                .arg(&scratch.0)
                .arg("model")
                .status()
                .unwrap()
                .success()
        );
        let mut progress = Vec::new();
        extract(&archive, &output, |n| progress.push(n)).unwrap();
        assert_eq!(progress, [98]);
        assert!(progress.windows(2).all(|pair| pair[0] < pair[1]));
        assert_eq!(fs::read(output.join("model")).unwrap(), b"fixture");
    }
}
