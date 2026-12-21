//! The typed speech client over the host's `speech` service, checked against contract fixtures.

use std::time::Duration;

use serde::Deserialize;
use serde_json::{Value, json};
use vis_extension::frame::Frame;
use vis_extension::services::{AddVoice, Speak, Transcribe, UpdateVoice};
use vis_extension::{CallContext, Extension, ExtensionArgs, Result, tool};
use vis_extension_test::with_worker;

const TIMEOUT: Duration = Duration::from_secs(5);

#[derive(Deserialize, ExtensionArgs)]
#[expect(
    clippy::empty_structs_with_brackets,
    reason = "The wire carries an empty argument object, not null."
)]
struct Empty {}

#[tool]
async fn speech_round_trip(cx: &CallContext, _: Empty) -> Result<Value> {
    let speech = cx.speech();
    let voices = speech.voices(Some("zonos3-local")).await?;
    let audio = speech
        .speak(
            Speak::new("Cześć")
                .engine("zonos3-local")
                .voice("savannah")
                .seed(7)
                .language("pl"),
        )
        .await?;
    let heard = speech
        .transcribe(
            Transcribe::new(b"RIFF".to_vec())
                .engine("gigaam-local")
                .preserve_audio(),
        )
        .await?;
    let added = speech
        .add_voice(
            AddVoice::new(b"RIFF".to_vec(), "Ada")
                .engine("zonos3-local")
                .language("pl")
                .transcript("Cześć"),
        )
        .await?;
    let renamed = speech
        .update_voice(UpdateVoice::new("ada").engine("zonos3-local").name("Ada L"))
        .await?;
    let removed = speech.remove_voice("ada", Some("zonos3-local")).await?;
    Ok(json!({
        "voice": voices[0].id,
        "label": voices[0].name(),
        "audio": audio.bytes,
        "heard": heard.text,
        "interval": [heard.speech_spans[0].start_ms, heard.speech_spans[0].end_ms],
        "added": added.label,
        "renamed": renamed.label,
        "removed": removed,
    }))
}

fn fixture(definition: &str) -> Value {
    let frames = serde_json::from_str::<Value>(include_str!(
        "../../../../contract/fixtures/extension-host.json"
    ))
    .expect("fixture frames");
    frames["valid_frames"]
        .as_array()
        .expect("fixture frames")
        .iter()
        .find(|row| row["definition"] == definition)
        .expect("speech fixture")["value"]
        .clone()
}

#[tokio::test]
async fn speech_calls_follow_the_contract_payloads() {
    // Every call keeps the wire keys of `speech_service` in the contract, in order.
    let rows: Vec<Value> = serde_json::from_str::<Value>(include_str!(
        "../../../../contract/fixtures/extension-host.json"
    ))
    .expect("fixture frames")["valid_frames"]
        .as_array()
        .expect("fixture frames")
        .iter()
        .filter(|row| row["definition"] == "speech_service")
        .map(|row| row["value"].clone())
        .collect();
    assert_eq!(rows.len(), 6);
    with_worker(
        Extension::new().tool(speech_round_trip),
        TIMEOUT,
        async |mut host| {
            host.hello().await.expect("hello");
            host.bind(json!({"tools":[{"id":"speech_round_trip"}]}))
                .await
                .expect("bind");
            let call = host
                .call("one", "speech_round_trip", json!({}))
                .await
                .expect("call");
            for row in &rows {
                let request = host.receive_control().await.expect("speech request");
                assert_eq!(request["service"], "speech");
                assert_eq!(request["payload"], row["payload"]);
                host.answer(&request, row["result"].clone())
                    .await
                    .expect("speech reply");
            }
            assert_eq!(
                host.success(call).await.expect("result"),
                json!({
                    "voice": "savannah",
                    "label": "Savannah",
                    "audio": [82, 73, 70, 70],
                    "heard": "Cześć",
                    "interval": [125,725],
                    "added": "Ada",
                    "renamed": "Ada L",
                    "removed": true,
                })
            );
            host.stop().await.expect("stop");
        },
    )
    .await
    .expect("worker exit");
}

#[tokio::test]
async fn a_voice_without_a_label_takes_its_id() {
    with_worker(
        Extension::new().tool(speech_round_trip),
        TIMEOUT,
        async |mut host| {
            host.hello().await.expect("hello");
            host.bind(json!({"tools":[{"id":"speech_round_trip"}]}))
                .await
                .expect("bind");
            host.call("one", "speech_round_trip", json!({}))
                .await
                .expect("call");
            let voices = fixture("speech_service");
            let request = host.receive_control().await.expect("voices request");
            assert_eq!(request["payload"], voices["payload"]);
            host.answer(&request, json!([{"id":"savannah"}]))
                .await
                .expect("voices reply");
            let request = host.receive_control().await.expect("speak request");
            let refusal = json!({"code":"speech-unavailable","message":"Local speech inference is unavailable."});
            host.send(Frame::Control(json!({"id":request["id"],"error":refusal})))
                .await
                .expect("refusal");
            let reply = host.receive_control().await.expect("tool reply");
            assert!(
                reply["error"]["message"]
                    .as_str()
                    .is_some_and(|text| text.contains("unavailable"))
            );
            host.stop().await.expect("stop");
        },
    )
    .await
    .expect("worker exit");
}
