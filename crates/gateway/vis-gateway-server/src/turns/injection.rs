//! Load the approved classifier and connect session runs to the guard.
use super::NativeTurns;
use serde::Deserialize;
use serde_json::Value;
use std::{borrow::Cow, path::Path, sync::Arc};
use vis_codec::etag::sha256_hex;
use vis_contract::foreign;
use vis_gateway_core::turns::Inspection;
use vis_inference::BertClassifier;
use vis_injection_guard::Mode;
pub(super) use vis_injection_guard::{Guard, Run};

/// The settings of the machine that choose the classifier.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Global<'a> {
    #[serde(borrow, deserialize_with = "foreign::object")]
    jail: Jail<'a>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Jail<'a> {
    #[serde(borrow, deserialize_with = "foreign::word")]
    injection_guard: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "foreign::word")]
    injection_model_sha256: Option<Cow<'a, str>>,
}

fn load_model(path: &Path, pin: &str) -> Option<Arc<BertClassifier>> {
    use std::io::Read;
    // Verify the exact bytes given to the shared C engine, not a second open.
    // A quantized multilingual ModernBERT base with its full vocabulary takes about 302 MiB.
    const MAX: u64 = 320 * 1024 * 1024;
    let file = std::fs::File::open(path).ok()?;
    let len = file.metadata().ok()?.len();
    if len > MAX {
        return None;
    }
    let mut image = Vec::new();
    image
        .try_reserve_exact(usize::try_from(len.checked_add(1)?).ok()?)
        .ok()?;
    file.take(MAX + 1).read_to_end(&mut image).ok()?;
    if u64::try_from(image.len()).ok()? > MAX || sha256_hex(&image) != pin {
        return None;
    }
    BertClassifier::load(&image).ok().map(Arc::new)
}

fn configured_model(home: &Path, mode: Mode, pin: Option<String>) -> Option<Arc<BertClassifier>> {
    let path = home.join("models/injection.vbrt");
    if let Some(pin) = pin {
        return load_model(&path, &pin);
    }
    if mode == Mode::Model && !path.exists() {
        let (file, digest) = vis_inference::install_injection(home).ok()?;
        return load_model(&file, &digest);
    }
    load_model(&path, vis_inference::injection_pin())
}

impl NativeTurns {
    pub(crate) async fn configure_injection(&self, home: &Path, global: &Value) {
        let Global { jail } = foreign::view(global);
        let mode = match jail.injection_guard.as_deref() {
            Some("off") => Mode::Off,
            Some("rules") => Mode::Rules,
            Some("model") => Mode::Model,
            _ => Mode::Auto,
        };
        let has_pin = jail.injection_model_sha256.is_some();
        let model = if matches!(mode, Mode::Auto | Mode::Model) {
            let pin = jail.injection_model_sha256.map(Cow::into_owned);
            let home = home.to_owned();
            tokio::task::spawn_blocking(move || configured_model(&home, mode, pin))
                .await
                .ok()
                .flatten()
        } else {
            None
        };
        if model.is_none() && (mode == Mode::Model || (mode == Mode::Auto && has_pin)) {
            glog!(
                "Injection classifier unavailable. Check models/injection.vbrt and jail.injection_model_sha256."
            );
        }
        self.0.injection.get_or_init(|| Guard::new(mode, model));
    }

    pub(super) async fn inspect(&self, sid: &str, text: &str) -> Inspection {
        let run = self
            .0
            .runs
            .lock()
            .active
            .get(sid)
            .map(|r| r.inspection.clone())
            .unwrap_or_default();
        run.inspect(self.0.injection.get_or_init(Guard::default), text)
            .await
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[tokio::test]
    #[ignore = "set VIS_TEST_INJECTION_MODEL to the local classifier file"]
    async fn pinned_classifier_runs_through_the_shared_engine() {
        let file =
            std::env::var_os("VIS_TEST_INJECTION_MODEL").expect("Set VIS_TEST_INJECTION_MODEL.");
        let path = Path::new(&file);
        assert!(load_model(path, "wrong").is_none());
        let pin = sha256_hex(&std::fs::read(path).unwrap());
        let model = load_model(path, &pin).expect("valid classifier");
        let guard = Guard::new(Mode::Model, Some(model));
        let run = Run::default();
        assert_eq!(
            run.inspect(&guard, "The library has three public functions.")
                .await,
            Inspection::Pass
        );
        assert!(!run.restricted());
    }
}
