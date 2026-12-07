use super::*;
use std::collections::BTreeSet;

/// Exact expectations for the edition without inference.
///
/// `sets` names the capability replies with the micro media features.
/// `absent_backend` gives the exact micro reply for each exchange that needs
/// local inference, decision models, ASR or TTS. The full edition compares
/// these exchanges with the pinned recording; micro compares them with the
/// documented absent-backend reply and reports them apart from matches.
#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct Micro {
    sets: BTreeMap<String, usize>,
    voice: Value,
    speech: Value,
    #[serde(default)]
    absent_backend: BTreeMap<String, Vec<Absent>>,
}

/// One exchange that has a different, documented answer in `vis-micro`.
#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
struct Absent {
    /// Exchange position in the fixture, starting at 1.
    position: usize,
    method: String,
    path: String,
    response: Value,
}

impl Micro {
    /// Read the manifest and check that all named fixture files exist.
    pub fn load(dir: &Path) -> Result<Self> {
        let micro: Self = serde_json::from_slice(&fs::read(dir.join("REQUIRED-MICRO"))?)?;
        if micro.sets.is_empty()
            || !micro.voice.is_object()
            || !micro.speech.is_object()
            || micro.sets.values().any(|count| *count == 0)
            || micro.absent_backend.values().any(|rows| {
                rows.is_empty()
                    || rows
                        .iter()
                        .any(|row| row.position == 0 || !row.response.is_object())
                    || rows
                        .windows(2)
                        .any(|pair| pair[0].position >= pair[1].position)
            })
        {
            return Err("invalid REQUIRED-MICRO expectations".into());
        }
        for name in micro.sets.keys().chain(micro.absent_backend.keys()) {
            fixture_path(dir, name)?;
        }
        Ok(micro)
    }

    /// Check only the sets with explicit edition expectations.
    pub fn requires(&self, name: &str) -> bool {
        self.sets.contains_key(name) || self.absent_backend.contains_key(name)
    }

    /// Sets whose model-backed exchanges have a micro reply.
    pub fn absent_backend_sets(&self) -> impl Iterator<Item = &str> {
        self.absent_backend.keys().map(String::as_str)
    }

    /// Replace the recorded replies with the micro expectations. Returns the
    /// zero-based positions that hold an absent-backend reply.
    pub(super) fn apply(&self, file: &Path, fixture: &mut Fixture) -> Result<BTreeSet<usize>> {
        let name = file
            .file_stem()
            .and_then(|s| s.to_str())
            .unwrap_or_default();
        let mut absent = BTreeSet::new();
        for row in self.absent_backend.get(name).into_iter().flatten() {
            let exchange = fixture.exchanges.get_mut(row.position - 1).ok_or_else(|| {
                format!("REQUIRED-MICRO: {name} has no exchange {}", row.position)
            })?;
            let request = &exchange.step.request;
            if request.method != row.method || request.path != row.path {
                return Err(format!(
                    "REQUIRED-MICRO: {name} exchange {} is {} {}, expected {} {}",
                    row.position, request.method, request.path, row.method, row.path
                )
                .into());
            }
            exchange.response = row.response.clone();
            absent.insert(row.position - 1);
        }
        let Some(count) = self.sets.get(name) else {
            return Ok(absent);
        };
        let mut applied = 0;
        for exchange in &mut fixture.exchanges {
            let request = &exchange.step.request;
            if request.method == "GET"
                && request.path == "/v1/capabilities"
                && exchange.response["status"] == 200
            {
                let features = exchange
                    .response
                    .pointer_mut("/body/json/features")
                    .and_then(Value::as_object_mut)
                    .ok_or("recorded capability features are missing")?;
                if !(features.contains_key("voice") && features.contains_key("speech")) {
                    return Err("recorded media capability features are missing".into());
                }
                features.insert("voice".into(), self.voice.clone());
                features.insert("speech".into(), self.speech.clone());
                applied += 1;
            }
        }
        if applied != *count {
            return Err(format!(
                "REQUIRED-MICRO: {name} has {applied} capability replies, expected {count}"
            )
            .into());
        }
        Ok(absent)
    }
}

#[test]
fn micro_expectations_keep_non_media_features_and_check_media_values() {
    let dir = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../../tests/golden");
    let file = fixture_path(&dir, "clients").unwrap();
    let original = load(&file).unwrap();
    let mut expected = load(&file).unwrap();
    let mut micro = Micro::load(&dir).unwrap();
    micro.apply(&file, &mut expected).unwrap();
    for (full, micro) in original.exchanges.iter().zip(expected.exchanges) {
        let mut actual = micro.response;
        if full.step.request.path == "/v1/capabilities" {
            let media = &mut actual["body"]["json"]["features"];
            assert_eq!(media["voice"]["enabled"], false);
            assert_eq!(media["speech"]["model"]["reason"], "not-in-this-edition");
            // A full binary must not pass a micro capability check.
            assert_ne!(actual, full.response);
            let media = &mut actual["body"]["json"]["features"];
            for key in ["voice", "speech"] {
                media[key] = full.response["body"]["json"]["features"][key].clone();
            }
        }
        assert_eq!(actual, full.response);
    }
    micro.sets.insert("clients".into(), 1);
    assert!(micro.apply(&file, &mut load(&file).unwrap()).is_err());
}

#[test]
fn micro_absent_backend_rows_replace_only_their_exchanges() {
    let dir = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../../tests/golden");
    let file = fixture_path(&dir, "cover-media-local").unwrap();
    let original = load(&file).unwrap();
    let mut expected = load(&file).unwrap();
    let mut micro = Micro::load(&dir).unwrap();
    let absent = micro.apply(&file, &mut expected).unwrap();
    assert_eq!(absent, BTreeSet::from([1, 2, 3, 4]));
    for (position, (full, micro)) in original
        .exchanges
        .iter()
        .zip(&expected.exchanges)
        .enumerate()
    {
        // The session create keeps the recording; each media submit has the micro refusal.
        assert_eq!(absent.contains(&position), full.response != micro.response);
    }
    assert_eq!(expected.exchanges[1].response["status"], 400);
    assert_eq!(
        expected.exchanges[1].response["body"]["json"]["error"]["type"],
        "unknown-engine"
    );
    // A fixture change at a listed position must stop the check.
    fn row(micro: &mut Micro) -> &mut Absent {
        &mut micro.absent_backend.get_mut("cover-media-local").unwrap()[0]
    }
    row(&mut micro).method = "GET".into();
    let error = micro.apply(&file, &mut load(&file).unwrap()).unwrap_err();
    assert!(error.to_string().contains("exchange 2 is POST /v1/speech"));
    row(&mut micro).method = "POST".into();
    row(&mut micro).position = 99;
    assert!(micro.apply(&file, &mut load(&file).unwrap()).is_err());
}
