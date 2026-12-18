//! Calls the speech engines of real signed-in providers. Runs only with
//! `VIS_SPEECH_LIVE_HOME` (a Vis home with provider sign-ins) and
//! `VIS_SPEECH_LIVE_WAV` (a short WAV of speech). Writes speech to the WAV's folder.
use std::{path::PathBuf, rc::Rc};
use vis_gateway_core::ports::{Direction, RemoteSpeech, SpeechWork};
use vis_llm::native::{
    ConfiguredProvider, NativeOptions, OAuthClient, ProviderConfig, native_providers,
};

#[test]
fn signed_in_providers_transcribe_and_speak() {
    let (Some(home), Some(wav)) = (
        std::env::var_os("VIS_SPEECH_LIVE_HOME").map(PathBuf::from),
        std::env::var_os("VIS_SPEECH_LIVE_WAV").map(PathBuf::from),
    ) else {
        return;
    };
    let mut options = NativeOptions::new(home);
    options.oauth_clients.insert(
        "openai-codex".into(),
        OAuthClient {
            id: "app_EMoamEEZ73f0CkXaXp7hrann".into(),
            secret: None,
        },
    );
    // `VIS_SPEECH_LIVE_<PROVIDER>_KEY` adds a key provider, as `state.yml` would.
    let providers = ["openai", "alibaba-token-plan"]
        .into_iter()
        .filter_map(|id| {
            let var = format!(
                "VIS_SPEECH_LIVE_{}_KEY",
                id.to_uppercase().replace('-', "_")
            );
            std::env::var(var).ok().map(|key| ConfiguredProvider {
                id: id.into(),
                api_key: Some(key),
                ..ConfiguredProvider::default()
            })
        })
        .collect();
    let config = ProviderConfig {
        providers,
        ..ProviderConfig::default()
    };
    let speech: Rc<dyn RemoteSpeech> = native_providers(config, options).speech;
    let audio = std::fs::read(&wav).unwrap();
    let runtime = tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()
        .unwrap();
    let mut failed = Vec::new();
    tokio::task::LocalSet::new().block_on(&runtime, async {
        for engine in speech.engines(Direction::Transcribe) {
            match speech
                .transcribe(engine.id.clone(), audio.clone(), Some("pl".into()))
                .await
            {
                Ok(text) => println!("ASR {}: {text}", engine.id),
                Err(error) => failed.push(format!("ASR {}: {:?}", engine.id, error.envelope())),
            }
        }
        for engine in speech.engines(Direction::Synthesize) {
            let work = SpeechWork {
                engine: engine.id.clone(),
                voice: None,
                text: "Dzień dobry, tu Vis.".into(),
                seed: None,
                language: Some("pl".into()),
            };
            match speech.synthesize(work).await {
                Ok(spoken) => {
                    let out = wav.with_file_name(format!("{}.wav", engine.id.replace('/', "-")));
                    println!(
                        "TTS {}: {} bytes -> {}",
                        engine.id,
                        spoken.bytes.len(),
                        out.display()
                    );
                    std::fs::write(out, &spoken.bytes).unwrap();
                }
                Err(error) => failed.push(format!("TTS {}: {:?}", engine.id, error.envelope())),
            }
        }
    });
    assert!(failed.is_empty(), "{failed:#?}");
}
