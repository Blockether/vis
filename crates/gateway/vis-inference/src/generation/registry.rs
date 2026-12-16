//! Resolve only installed bundles. A model ID is never a library name or a command.
use super::{mlx, valid_id};
use crate::failure;
use serde_json::{Value, json};
use std::{
    fs, io,
    path::{Path, PathBuf},
    time::SystemTime,
};
use vis_gateway_core::ApiError;
use vis_inference_c::d1::generate;

pub(super) const LLAMA_MISSING: &str = "Check libllama, GGML and VIS_D1_LIB_DIR on the gateway.";
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(super) enum Backend {
    Llama,
    Mlx,
}
impl Backend {
    fn name(self) -> &'static str {
        match self {
            Self::Llama => "llama.cpp",
            Self::Mlx => "mlx",
        }
    }
    fn probe(self) -> Status {
        let result = match self {
            Self::Llama => llama()
                .map(|caps| (caps.devices, caps.media))
                .map_err(|_| LLAMA_MISSING.to_owned()),
            Self::Mlx => mlx::probe().map(|devices| (devices, false)),
        };
        match result {
            Ok((devices, media)) => Status {
                backend: self,
                devices,
                media,
                reason: None,
            },
            Err(reason) => Status {
                backend: self,
                devices: Vec::new(),
                media: false,
                reason: Some(reason),
            },
        }
    }
}
pub(super) fn library() -> Result<PathBuf, ApiError> {
    crate::llama::library_dir("VIS_D1_LIB_DIR").map_err(|_| failure(LLAMA_MISSING))
}
pub(super) fn llama() -> Result<generate::Capabilities, ApiError> {
    generate::probe(&library()?).map_err(|_| failure(LLAMA_MISSING))
}

#[derive(Debug)]
pub(super) struct Status {
    backend: Backend,
    devices: Vec<String>,
    media: bool,
    reason: Option<String>,
}
impl Status {
    fn row(&self) -> Value {
        json!({"id":self.backend.name(),"available":self.reason.is_none(),"devices":self.devices,"media":self.media,"reason":self.reason})
    }
}

// Reload a resident model after an atomic replacement or a change to its tokenizer.
#[derive(Debug, PartialEq, Eq)]
struct File {
    name: PathBuf,
    size: u64,
    modified: Option<SystemTime>,
}
#[derive(Debug, PartialEq, Eq)]
pub(super) struct Bundle {
    pub(super) dir: PathBuf,
    pub(super) backend: Backend,
    pub(super) projector: bool,
    files: Vec<File>,
}
impl Bundle {
    pub(super) fn inspect(dir: PathBuf) -> Result<Option<Self>, ApiError> {
        let gguf = dir.join("model.gguf").is_file();
        let mlx = dir.join("config.json").is_file()
            && dir.join("tokenizer.json").is_file()
            && dir.join("tokenizer_config.json").is_file();
        if !gguf && !mlx {
            return Ok(None);
        }
        let mut files = Vec::new();
        let mut tensors = false;
        let mut projector = false;
        let unreadable = |_: io::Error| failure("Cannot inspect model files");
        for entry in fs::read_dir(&dir).map_err(unreadable)? {
            let path = entry.map_err(unreadable)?.path();
            let tensor = mlx && path.extension().is_some_and(|ext| ext == "safetensors");
            let projection = gguf && path.ends_with("mmproj.gguf");
            if !(tensor
                || projection
                || path.ends_with("model.gguf")
                || (mlx && path.extension().is_some_and(|ext| ext == "json")))
            {
                continue;
            }
            let meta = fs::metadata(&path).map_err(unreadable)?;
            if !meta.is_file() {
                continue;
            }
            tensors |= tensor;
            projector |= projection;
            files.push(File {
                name: path,
                size: meta.len(),
                modified: meta.modified().ok(),
            });
        }
        let backend = match (gguf, tensors) {
            (true, true) => {
                return Err(ApiError::new(
                    409,
                    "engine-unavailable",
                    "Use separate IDs for GGUF and MLX models",
                ));
            }
            (false, false) => return Ok(None),
            (true, false) => Backend::Llama,
            (false, true) => Backend::Mlx,
        };
        files.sort_by(|a, b| a.name.cmp(&b.name));
        Ok(Some(Self {
            dir,
            backend,
            projector,
            files,
        }))
    }
    pub(super) fn bytes(&self, media: bool) -> u64 {
        self.files
            .iter()
            .filter(|file| media || !file.name.ends_with("mmproj.gguf"))
            .fold(0u64, |sum, file| sum.saturating_add(file.size))
    }
}

pub(super) fn list(root: &Path) -> Result<Value, ApiError> {
    catalog(root, &[Backend::Llama.probe(), Backend::Mlx.probe()])
}
fn catalog(root: &Path, backends: &[Status]) -> Result<Value, ApiError> {
    let mut models = Vec::new();
    match fs::read_dir(root) {
        Ok(entries) => {
            for entry in entries.flatten() {
                let Ok(id) = entry.file_name().into_string() else {
                    continue;
                };
                if !valid_id(&id) {
                    continue;
                }
                // One incomplete or conflicting installation must not hide other models.
                let Ok(Some(bundle)) = Bundle::inspect(entry.path()) else {
                    continue;
                };
                let available = backends
                    .iter()
                    .any(|b| b.backend == bundle.backend && b.reason.is_none());
                models.push(json!({"id":id,"projector":bundle.projector,"backend":bundle.backend.name(),"available":available}));
            }
        }
        Err(e) if e.kind() == io::ErrorKind::NotFound => {}
        Err(_) => return Err(failure("Cannot read the generation catalog")),
    }
    models.sort_by(|a, b| {
        a.get("id")
            .and_then(Value::as_str)
            .cmp(&b.get("id").and_then(Value::as_str))
    });
    Ok(json!({"models":models,"backends":backends.iter().map(Status::row).collect::<Vec<_>>()}))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{assets::Scratch, nonce};
    #[test]
    fn formats_are_independent_of_devices_and_probe_failures() {
        let root = Scratch(std::env::temp_dir().join(nonce().unwrap()));
        let backends = [
            Status {
                backend: Backend::Llama,
                devices: vec!["cpu".into()],
                media: false,
                reason: None,
            },
            Status {
                backend: Backend::Mlx,
                devices: vec![],
                media: false,
                reason: Some("Metal unavailable".into()),
            },
        ];
        let read = || catalog(&root.0, &backends).unwrap();
        assert_eq!(read()["models"], json!([]));
        for id in ["gg", "apple", "bad.name", "incomplete", "both"] {
            let dir = root.0.join(id);
            fs::create_dir_all(&dir).unwrap();
            if id != "apple" && id != "incomplete" {
                fs::write(dir.join("model.gguf"), [1]).unwrap();
            }
            if id != "gg" {
                for name in ["tokenizer.json", "tokenizer_config.json", "config.json"] {
                    fs::write(dir.join(name), []).unwrap();
                }
                if id != "incomplete" {
                    fs::write(dir.join("one.safetensors"), [1, 2]).unwrap();
                    fs::write(dir.join("two.safetensors"), [3]).unwrap();
                }
            }
        }
        fs::write(root.0.join("gg/mmproj.gguf"), [1, 2]).unwrap();
        let catalog = read();
        assert_eq!(
            catalog["models"],
            json!([{"id":"apple","backend":"mlx","projector":false,"available":false},{"id":"gg","backend":"llama.cpp","projector":true,"available":true}])
        );
        assert_eq!(catalog["backends"][0]["devices"], json!(["cpu"]));
        assert_eq!(catalog["backends"][1]["reason"], "Metal unavailable");
        let bundle = |id: &str| Bundle::inspect(root.0.join(id));
        assert_eq!(bundle("both").unwrap_err().status, 409);
        assert_eq!(bundle("apple").unwrap().unwrap().bytes(false), 3);
        let gg = bundle("gg").unwrap().unwrap();
        assert_eq!(gg.bytes(false), 1);
        assert_eq!(gg.bytes(true), 3);
        fs::write(root.0.join("gg/model.gguf"), [1, 2]).unwrap();
        assert_ne!(gg, bundle("gg").unwrap().unwrap());
    }
}
