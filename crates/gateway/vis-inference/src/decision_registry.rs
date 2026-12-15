//! Immutable registration for validated offline trainer output.

use crate::{
    assets::{Scratch, checksum},
    decision::{self, catalog},
    nonce,
};
use serde_json::{Value, json};
use std::{
    fs,
    io::{self, Read, Write},
    path::Path,
    process::{Command, Stdio},
};
use vis_gateway_core::ports::{
    DecisionInput, DecisionQuestion, DecisionRefusal as Error, ImportedDecision, LocalDecision,
    Precision, QuestionKind,
};

const ARCHIVE_MAX: u64 = 6_000_000_000;
const META_MAX: u64 = 1_048_576;

pub(crate) fn hex(value: &str, len: usize) -> bool {
    value.len() == len
        && value
            .bytes()
            .all(|b| b.is_ascii_digit() || (b'a'..=b'f').contains(&b))
}

pub(crate) fn read_json(path: &Path) -> io::Result<Value> {
    let mut bytes = Vec::new();
    fs::File::open(path)?
        .take(META_MAX + 1)
        .read_to_end(&mut bytes)?;
    if bytes.len() as u64 > META_MAX {
        return Err(io::Error::other("Decision metadata is too large"));
    }
    Ok(serde_json::from_slice(&bytes)?)
}

pub(crate) fn write_json(path: &Path, value: &Value) -> io::Result<()> {
    crate::voice::write_atomic(path, format!("{value}\n").as_bytes())
}

pub(crate) fn ref_valid(reference: &str) -> bool {
    reference
        .strip_prefix("sha256-")
        .is_some_and(|sha| hex(sha, 64))
}

fn revision_valid(revision: &str) -> bool {
    hex(revision, 40) || hex(revision, 64)
}

pub(crate) fn alias_valid(name: &str) -> bool {
    (1..=64).contains(&name.len())
        && name.as_bytes()[0].is_ascii_lowercase()
        && name
            .bytes()
            .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit() || b == b'-')
        && !catalog().iter().any(|m| m["id"] == name)
}

// The pin lists the minimum inference files for each family.
fn required(model: &str) -> Option<&'static [Value]> {
    catalog().iter().find(|row| row["id"] == model)?["artifacts"]["inference"]["requires"]
        .as_array()
        .map(Vec::as_slice)
}

pub(crate) fn record(root: &Path, reference: &str) -> Option<ImportedDecision> {
    if !ref_valid(reference) {
        return None;
    }
    let home = root.join("registered").join(reference);
    let meta = read_json(&home.join("manifest.json")).ok()?;
    let model_id = meta["model"].as_str().unwrap_or("laya-typed-decisions");
    let revision = meta["revision"].as_str().filter(|v| revision_valid(v))?;
    let sha = &reference[7..];
    if meta["model_ref"] != reference || meta["sha256"] != sha {
        return None;
    }
    let inference = home.join("inference");
    if !fs::read_to_string(inference.join(".vis-verified")).is_ok_and(|s| s.trim() == sha)
        || !required(model_id)?.iter().all(|name| {
            name.as_str()
                .is_some_and(|name| inference.join(name).is_file())
        })
    {
        return None;
    }
    Some(ImportedDecision {
        model_ref: reference.into(),
        model_id: model_id.into(),
        revision: revision.into(),
    })
}

pub(crate) fn versions(root: &Path) -> Vec<ImportedDecision> {
    let Ok(entries) = fs::read_dir(root.join("registered")) else {
        return Vec::new();
    };
    let mut rows: Vec<_> = entries
        .flatten()
        .filter_map(|entry| record(root, entry.file_name().to_str()?))
        .collect();
    rows.sort_unstable_by(|a, b| a.model_ref.cmp(&b.model_ref));
    rows
}

pub(crate) fn aliases(root: &Path) -> Result<Value, Error> {
    let aliases = match read_json(&root.join("aliases.json")) {
        Ok(value) => value,
        Err(err) if err.kind() == io::ErrorKind::NotFound => return Ok(json!({})),
        Err(_) => return Err(Error::InvalidRegistry),
    };
    if !aliases.as_object().is_some_and(|rows| {
        rows.iter()
            .all(|(name, reference)| alias_valid(name) && reference.as_str().is_some_and(ref_valid))
    }) {
        return Err(Error::InvalidRegistry);
    }
    Ok(aliases)
}

pub(crate) fn register_upload(root: &Path, archive: &Path, sha: &str) -> Result<Value, Error> {
    let mut metadata = Vec::new();
    zip_stream(archive, Some("PROVENANCE.json"), &mut metadata, META_MAX)?;
    let index: Value = serde_json::from_slice(&metadata).map_err(|_| Error::InvalidArchive)?;
    let model = index["model"].as_str().ok_or(Error::InvalidArchive)?;
    let model_ref = register(root, archive, sha, model, || false)?;
    let row = record(root, &model_ref).ok_or(Error::InvalidRegistry)?;
    Ok(json!({"model_ref":model_ref,"revision":row.revision,"installed":true}))
}

pub(crate) fn register(
    root: &Path,
    archive: &Path,
    sha: &str,
    model: &str,
    cancel: impl Fn() -> bool,
) -> Result<String, Error> {
    let names = required(model).ok_or(Error::InvalidBundle)?;
    if !hex(sha, 64)
        || !archive
            .symlink_metadata()
            .is_ok_and(|m| m.is_file() && (1..=ARCHIVE_MAX).contains(&m.len()))
    {
        return Err(Error::InvalidArchive);
    }
    if checksum(archive).ok().as_deref() != Some(sha) {
        return Err(Error::ArchiveChecksum);
    }
    let reference = format!("sha256-{sha}");
    if let Some(record) = record(root, &reference) {
        if record.model_id == model {
            return Ok(reference);
        }
        return Err(Error::InvalidBundle);
    }
    let parent = root.join("registered");
    fs::create_dir_all(&parent).map_err(|_| Error::InvalidRegistry)?;
    let stage = Scratch(parent.join(format!(
        ".pending-{}",
        nonce().map_err(|_| Error::InvalidRegistry)?
    )));
    fs::create_dir(&stage.0).map_err(|_| Error::InvalidRegistry)?;
    let open = stage.0.join("inference");
    fs::create_dir(&open).map_err(|_| Error::InvalidRegistry)?;
    let index = publish_files(archive, &open, model, names, &cancel)?;
    let revision = index["revision"]
        .as_str()
        .filter(|s| revision_valid(s))
        .ok_or(Error::InvalidArchive)?;
    if cancel() {
        return Err(Error::CapacityExceeded);
    }
    probe(model, &open, revision)?;
    if cancel() {
        return Err(Error::CapacityExceeded);
    }
    fs::write(open.join(".vis-verified"), format!("{sha}\n"))
        .map_err(|_| Error::InvalidRegistry)?;
    write_json(
        &stage.0.join("manifest.json"),
        &json!({"model_ref":reference,"sha256":sha,"model":model,"revision":revision}),
    )
    .map_err(|_| Error::InvalidRegistry)?;
    let target = parent.join(&reference);
    if target.exists() || fs::rename(&stage.0, &target).is_err() {
        record(root, &reference)
            .filter(|r| r.model_id == model)
            .ok_or(Error::InvalidRegistry)?;
    }
    Ok(reference)
}

fn member_ok(model: &str, name: &str) -> bool {
    match name {
        "model.onnx" | "model.onnx.data" | "PROVENANCE.json" | "LICENSE.txt" => true,
        "encoder_config/config.json" | "config.json" => model.starts_with("gliner"),
        "decision_config.json" => model.starts_with("decision2") || model.starts_with("d3-"),
        "rl_agent_config.json" => model == "laya-typed-decisions",
        _ => name.strip_prefix("tokenizer/").is_some_and(|file| {
            (file.ends_with(".json") || file.ends_with(".txt"))
                && file
                    .bytes()
                    .all(|b| b.is_ascii_alphanumeric() || b"_.-".contains(&b))
        }),
    }
}

fn publish_files(
    archive: &Path,
    open: &Path,
    model: &str,
    required: &[Value],
    cancel: &impl Fn() -> bool,
) -> Result<Value, Error> {
    let mut list = Vec::new();
    zip_stream(archive, None, &mut list, 32 * 1024)?;
    let list = std::str::from_utf8(&list).map_err(|_| Error::InvalidArchive)?;
    let mut names = std::collections::BTreeSet::new();
    for name in list.lines() {
        // Directory entries are optional. Never ask unzip to create files.
        if ["tokenizer/", "encoder_config/"].contains(&name) {
            continue;
        }
        if !member_ok(model, name) || !names.insert(name) {
            return Err(Error::UnsafePath);
        }
    }
    if !required
        .iter()
        .all(|n| n.as_str().is_some_and(|n| names.contains(n)))
    {
        return Err(Error::InvalidArchive);
    }
    let mut raw = Vec::new();
    zip_stream(archive, Some("PROVENANCE.json"), &mut raw, META_MAX)?;
    let index: Value = serde_json::from_slice(&raw).map_err(|_| Error::InvalidArchive)?;
    if index["model"] != model
        || index["format"] != "onnx"
        || index["kind"] != "inference"
        || index["license"] != "Apache-2.0"
        || index["precision"] != "fp32"
    {
        return Err(Error::InvalidArchive);
    }
    let files = index["files"].as_object().ok_or(Error::InvalidArchive)?;
    if files.len() + 2 != names.len()
        || !files
            .keys()
            .all(|n| names.contains(n.as_str()) && n != "PROVENANCE.json" && n != "LICENSE.txt")
    {
        return Err(Error::InvalidArchive);
    }
    let mut remaining = ARCHIVE_MAX.saturating_sub(raw.len() as u64);
    fs::write(open.join("PROVENANCE.json"), &raw).map_err(|_| Error::InvalidRegistry)?;
    for name in names.into_iter().filter(|&n| n != "PROVENANCE.json") {
        if cancel() {
            return Err(Error::CapacityExceeded);
        }
        let target = open.join(name);
        fs::create_dir_all(target.parent().ok_or(Error::UnsafePath)?)
            .map_err(|_| Error::InvalidRegistry)?;
        let mut output = fs::File::create(&target).map_err(|_| Error::InvalidRegistry)?;
        let facts = &index["files"][name];
        let cap = if name == "LICENSE.txt" {
            META_MAX.min(remaining)
        } else {
            facts["bytes"]
                .as_u64()
                .filter(|n| *n <= remaining)
                .ok_or(Error::InvalidArchive)?
        };
        let written = zip_stream(archive, Some(name), &mut output, cap)?;
        if name != "LICENSE.txt" {
            let sha = facts["sha256"]
                .as_str()
                .filter(|sha| hex(sha, 64))
                .ok_or(Error::InvalidArchive)?;
            if written != cap || checksum(&target).ok().as_deref() != Some(sha) {
                return Err(Error::ArchiveChecksum);
            }
        }
        remaining -= written;
    }
    Ok(index)
}

fn zip_stream(
    archive: &Path,
    member: Option<&str>,
    output: &mut impl Write,
    limit: u64,
) -> Result<u64, Error> {
    let mut command = Command::new("unzip");
    command
        .arg(if member.is_some() { "-p" } else { "-Z1" })
        .arg(archive);
    if let Some(member) = member {
        command.arg(member);
    }
    let mut child = command
        .env_remove("UNZIPOPT")
        .env_remove("UNZIP")
        .env_remove("ZIPINFO")
        .env_remove("ZIPINFOOPT")
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::null())
        .spawn()
        .map_err(|_| Error::InvalidArchive)?;
    let read = io::copy(
        &mut child.stdout.take().expect("piped output").take(limit + 1),
        output,
    );
    if !read.as_ref().is_ok_and(|n| *n <= limit) {
        let _ = child.kill();
    }
    let ok = child.wait().is_ok_and(|code| code.success());
    read.ok()
        .filter(|n| ok && *n <= limit)
        .ok_or(Error::InvalidArchive)
}

fn probe(model: &str, path: &Path, revision: &str) -> Result<(), Error> {
    let input = LocalDecision {
        input: DecisionInput {
            model: model.into(),
            state: json!("Decision import validation"),
            state_text: "Decision import validation".into(),
            questions: vec![DecisionQuestion {
                id: "probe".into(),
                kind: QuestionKind::Choice,
                instructions: "Choose one option".into(),
                raw_instructions: json!("Choose one option"),
                criteria: json!({"a":"First","b":"Second"}),
            }],
        },
        model_id: model.into(),
        model_ref: model.into(),
        revision: Some(revision.into()),
        precision: Precision::Fp32,
    };
    let mut graph = decision::open_model(
        &json!({"id":model,"revision":revision}),
        path,
        Precision::Fp32,
    )?;
    if !graph.valid_signature() {
        return Err(Error::InvalidBundle);
    }
    let row = graph.predict(input)?;
    let answer = &row["answers"]["probe"];
    let last = if model.starts_with("decision2") || model.starts_with("d3-") {
        &answer["probabilities"]["b"]
    } else {
        &answer["action"]["act_probability"]
    };
    if [&answer["probabilities"]["a"], last]
        .into_iter()
        .all(|v| v.as_f64().is_some_and(f64::is_finite))
    {
        Ok(())
    } else {
        Err(Error::InvalidBundle)
    }
}
