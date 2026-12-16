use crate::workspace;

use crate::render_check;

use super::*;
use crate::voice::recordings::{RecordingCache, Source, staged_recording};
use ratatui::{Terminal, backend::TestBackend};
use serde_json::{Value, json};
use std::{
    fs,
    path::{Path, PathBuf},
};
use vis_tui_theme::Theme;

fn owner(tab: &str, session: &str) -> VoiceOwner {
    VoiceOwner {
        tab_key: tab.into(),
        session_id: session.into(),
    }
}

fn start(state: &mut VoiceState, owner: VoiceOwner) -> u64 {
    let effects = update(
        state,
        VoiceMsg::StartCapture {
            owner: Some(owner),
            engine: None,
        },
    );
    let [VoiceEffect::StartCapture { id, .. }] = effects.as_slice() else {
        panic!("{effects:?}")
    };
    *id
}

fn finish(state: &mut VoiceState, owner: &VoiceOwner, id: u64) {
    assert!(matches!(update(state, VoiceMsg::StopCapture).as_slice(),
        [VoiceEffect::FinishCapture { id: actual, owner: observed, transcribe: true, .. }] if *actual == id && observed == owner));
}

fn notify(effects: &[VoiceEffect], expected: &str, level: Level) {
    assert!(effects.iter().any(|effect| matches!(effect, VoiceEffect::Notify { text, level: l, .. } if text == expected && *l == level)), "{effects:?}");
}

fn partial(state: &mut VoiceState, id: u64, text: &str) -> Vec<VoiceEffect> {
    update(
        state,
        VoiceMsg::Partial {
            id,
            text: text.into(),
        },
    )
}

#[test]
fn streamed_chunks_grow_the_composer_text_while_recording() {
    let mut state = VoiceState::default();
    let original = owner("tab-1", "s1");
    let id = start(&mut state, original.clone());
    update(&mut state, VoiceMsg::CaptureStarted { id, result: Ok(()) });
    let effects = partial(&mut state, id, " hello");
    assert!(
        matches!(effects.as_slice(), [VoiceEffect::Dictate { owner: observed, id: actual, text }]
        if *observed == original && *actual == id && text == "hello")
    );
    let effects = partial(&mut state, id, "Hello there ");
    assert!(
        matches!(effects.as_slice(), [VoiceEffect::Dictate { text, .. }] if text == "Hello there")
    );
    assert_eq!(state.status().unwrap().text, "● Recording 00:00");
}

#[test]
fn engine_progress_rides_beside_the_recording_label() {
    let mut state = VoiceState::default();
    let original = owner("tab-1", "s1");
    let id = start(&mut state, original.clone());
    update(&mut state, VoiceMsg::CaptureStarted { id, result: Ok(()) });
    update(&mut state, VoiceMsg::Tick(4000));
    update(
        &mut state,
        VoiceMsg::JobProgress {
            id,
            job: json!({"phase":"preparing", "progress":40}),
        },
    );
    assert_eq!(
        state.status().unwrap().text,
        "● Recording 00:04 · Preparing voice engine 40%"
    );
    partial(&mut state, id, "hello");
    update(&mut state, VoiceMsg::Tick(5000));
    assert_eq!(state.status().unwrap().text, "● Recording 00:05");
}

#[test]
fn a_dictated_capture_commits_without_uploading_the_file_again() {
    let mut state = VoiceState::default();
    let original = owner("tab-1", "s1");
    let id = start(&mut state, original.clone());
    update(&mut state, VoiceMsg::CaptureStarted { id, result: Ok(()) });
    partial(&mut state, id, "hello");
    finish(&mut state, &original, id);
    update(&mut state, VoiceMsg::CaptureStopped { id, result: Ok(()) });
    let effects = update(&mut state, VoiceMsg::Dictated { id, result: Ok(()) });
    assert!(
        !effects
            .iter()
            .any(|effect| matches!(effect, VoiceEffect::Append { .. })),
        "{effects:?}"
    );
    notify(&effects, "✓ Voice appended to input", Level::Success);
    assert!(state.status().is_none());
    assert!(!state.recording());
}

#[test]
fn an_armed_dictated_capture_submits_the_existing_draft() {
    let mut state = VoiceState::default();
    update(&mut state, VoiceMsg::SetActive(Some("tab-1".into())));
    update(&mut state, VoiceMsg::ToggleConversation("tab-1".into()));
    let original = owner("tab-1", "s1");
    let id = start(&mut state, original.clone());
    update(&mut state, VoiceMsg::CaptureStarted { id, result: Ok(()) });
    partial(&mut state, id, "hello");
    finish(&mut state, &original, id);
    update(&mut state, VoiceMsg::CaptureStopped { id, result: Ok(()) });
    assert!(matches!(
        update(&mut state, VoiceMsg::Dictated { id, result: Ok(()) }).first(),
        Some(VoiceEffect::Submit { owner, id: sent }) if *owner == original && *sent == id
    ));
}

#[test]
fn the_whole_recording_transcript_rewrites_the_preview_instead_of_appending() {
    let mut state = VoiceState::default();
    let original = owner("tab-1", "s1");
    let id = start(&mut state, original.clone());
    update(&mut state, VoiceMsg::CaptureStarted { id, result: Ok(()) });
    partial(&mut state, id, "hello");
    finish(&mut state, &original, id);
    update(&mut state, VoiceMsg::CaptureStopped { id, result: Ok(()) });
    let effects = update(
        &mut state,
        VoiceMsg::Transcript {
            id,
            result: Ok("Hello there, the whole recording.".into()),
        },
    );
    assert!(
        matches!(effects.first(), Some(VoiceEffect::Revise { owner, id: actual, text })
            if *owner == original && *actual == id && text == "Hello there, the whole recording."),
        "{effects:?}"
    );
    assert!(
        !effects
            .iter()
            .any(|effect| matches!(effect, VoiceEffect::Append { .. })),
        "{effects:?}"
    );
    assert!(state.status().is_none());
}

#[test]
fn an_armed_rewritten_dictation_submits_the_composer_text() {
    let mut state = VoiceState::default();
    update(&mut state, VoiceMsg::SetActive(Some("tab-1".into())));
    update(&mut state, VoiceMsg::ToggleConversation("tab-1".into()));
    let original = owner("tab-1", "s1");
    let id = start(&mut state, original.clone());
    update(&mut state, VoiceMsg::CaptureStarted { id, result: Ok(()) });
    partial(&mut state, id, "hello");
    finish(&mut state, &original, id);
    update(&mut state, VoiceMsg::CaptureStopped { id, result: Ok(()) });
    let effects = update(
        &mut state,
        VoiceMsg::Transcript {
            id,
            result: Ok("Hello there.".into()),
        },
    );
    assert!(
        effects
            .iter()
            .any(|effect| matches!(effect, VoiceEffect::Submit { owner, id: sent } if *owner == original && *sent == id)),
        "{effects:?}"
    );
}

#[test]
fn a_failed_whole_recording_pass_keeps_the_preview_text() {
    let mut state = VoiceState::default();
    let original = owner("tab-1", "s1");
    let id = start(&mut state, original.clone());
    update(&mut state, VoiceMsg::CaptureStarted { id, result: Ok(()) });
    partial(&mut state, id, "hello");
    finish(&mut state, &original, id);
    update(&mut state, VoiceMsg::CaptureStopped { id, result: Ok(()) });
    let effects = update(
        &mut state,
        VoiceMsg::Transcript {
            id,
            result: Err("gateway HTTP 502".into()),
        },
    );
    assert!(
        !effects.iter().any(|effect| matches!(
            effect,
            VoiceEffect::Revise { .. } | VoiceEffect::Dictate { .. } | VoiceEffect::Append { .. }
        )),
        "{effects:?}"
    );
    notify(&effects, "Voice failed: gateway HTTP 502", Level::Error);
}

#[test]
fn cancelling_a_dictated_capture_retracts_the_composer_text() {
    let mut state = VoiceState::default();
    let original = owner("tab-1", "s1");
    let id = start(&mut state, original.clone());
    update(&mut state, VoiceMsg::CaptureStarted { id, result: Ok(()) });
    partial(&mut state, id, "hello");
    let effects = update(&mut state, VoiceMsg::CancelCapture);
    assert!(
        matches!(effects.first(), Some(VoiceEffect::Dictate { text, .. }) if text.is_empty()),
        "{effects:?}"
    );
    assert!(matches!(
        effects.get(1),
        Some(VoiceEffect::FinishCapture {
            transcribe: false,
            ..
        })
    ));
    update(&mut state, VoiceMsg::CaptureStopped { id, result: Ok(()) });
    assert!(!state.recording());
    // A chunk that lands after the cancel cannot bring the text back.
    assert!(partial(&mut state, id, "late").is_empty());
}

#[test]
fn recording_binds_its_session_and_tab_key_across_tab_changes() {
    let mut state = VoiceState::default();
    let original = owner("tab-1", "session-1");
    update(&mut state, VoiceMsg::SetActive(Some("tab-1".into())));
    update(&mut state, VoiceMsg::ToggleConversation("tab-1".into()));
    let id = start(&mut state, original.clone());
    update(&mut state, VoiceMsg::CaptureStarted { id, result: Ok(()) });
    assert!(state.recording());
    assert_eq!(state.status().unwrap().text, "● Recording 00:00");
    update(&mut state, VoiceMsg::Tick(61000));
    assert_eq!(state.status().unwrap().text, "● Recording 01:01");
    update(&mut state, VoiceMsg::SetActive(Some("tab-2".into())));
    finish(&mut state, &original, id);
    update(
        &mut state,
        VoiceMsg::JobProgress {
            id,
            job: json!({"phase":"preparing", "progress":40}),
        },
    );
    assert_eq!(state.status().unwrap().text, "● Preparing voice engine 40%");
    update(
        &mut state,
        VoiceMsg::JobProgress {
            id,
            job: json!({"phase":"transcribing", "progress":70}),
        },
    );
    assert_eq!(state.status().unwrap().text, "● Transcribing 70%");
    let effects = update(
        &mut state,
        VoiceMsg::Transcript {
            id,
            result: Ok("gateway transcript".into()),
        },
    );
    assert!(
        matches!(&effects[0], VoiceEffect::Append { owner, text, auto_submit: false }
        if *owner == original && text == "gateway transcript")
    );
    notify(&effects, "✓ Voice appended to input", Level::Success);
    assert!(state.status().is_none());
}

#[test]
fn an_armed_active_tab_submits_the_transcription() {
    let mut state = VoiceState::default();
    update(&mut state, VoiceMsg::SetActive(Some("tab-1".into())));
    update(&mut state, VoiceMsg::ToggleConversation("tab-1".into()));
    assert_eq!(state.status().unwrap().text, "◉ Voice conversation");
    let original = owner("tab-1", "s1");
    let id = start(&mut state, original.clone());
    update(&mut state, VoiceMsg::CaptureStarted { id, result: Ok(()) });
    finish(&mut state, &original, id);
    assert!(matches!(
        update(
            &mut state,
            VoiceMsg::Transcript {
                id,
                result: Ok("hello".into())
            }
        )
        .first(),
        Some(VoiceEffect::Append {
            auto_submit: true,
            ..
        })
    ));
}

#[test]
fn blank_transcription_does_not_append_or_claim_success() {
    let mut state = VoiceState::default();
    let original = owner("tab-1", "s1");
    let id = start(&mut state, original.clone());
    update(&mut state, VoiceMsg::CaptureStarted { id, result: Ok(()) });
    finish(&mut state, &original, id);
    let effects = update(
        &mut state,
        VoiceMsg::Transcript {
            id,
            result: Ok("  ".into()),
        },
    );
    assert_eq!(effects.len(), 1);
    notify(&effects, "Voice produced no audible text", Level::Warn);
}

#[test]
fn no_recorder_before_the_session_is_ready() {
    let mut state = VoiceState::default();
    let effects = update(
        &mut state,
        VoiceMsg::StartCapture {
            owner: None,
            engine: None,
        },
    );
    assert_eq!(effects.len(), 1);
    notify(
        &effects,
        "Voice is available once this session is ready",
        Level::Warn,
    );
    assert!(!state.recording());
}

#[test]
fn start_failure_keeps_remediation_and_allows_retry() {
    let mut state = VoiceState::default();
    let original = owner("tab-1", "s1");
    let id = start(&mut state, original.clone());
    let effects = update(
        &mut state,
        VoiceMsg::CaptureStarted {
            id,
            result: Err("No input device. Grant microphone access.".into()),
        },
    );
    notify(
        &effects,
        "Voice cannot record: No input device. Grant microphone access.",
        Level::Error,
    );
    assert!(state.status().is_none());
    assert!(!state.recording());
    assert_ne!(start(&mut state, original), id);
}

#[test]
fn capture_cancellation_and_transcription_failure_release_the_state() {
    let mut state = VoiceState::default();
    let original = owner("tab-1", "s1");
    let id = start(&mut state, original.clone());
    assert!(update(&mut state, VoiceMsg::CancelCapture).is_empty());
    assert!(matches!(
        update(&mut state, VoiceMsg::CaptureStarted { id, result: Ok(()) }).as_slice(),
        [VoiceEffect::FinishCapture {
            transcribe: false,
            ..
        }]
    ));
    notify(
        &update(&mut state, VoiceMsg::CaptureStopped { id, result: Ok(()) }),
        "Voice recording cancelled",
        Level::Info,
    );
    let id = start(&mut state, original.clone());
    update(&mut state, VoiceMsg::CaptureStarted { id, result: Ok(()) });
    finish(&mut state, &original, id);
    notify(
        &update(&mut state, VoiceMsg::CancelCapture),
        "Speech transcription cannot be cancelled",
        Level::Warn,
    );
    let effects = update(
        &mut state,
        VoiceMsg::Transcript {
            id,
            result: Err("gateway unavailable".into()),
        },
    );
    notify(&effects, "Voice failed: gateway unavailable", Level::Error);
    assert_eq!(state.status().unwrap().text, "○ Voice failed");
    assert_eq!(state.next_tick_ms(), Some(3000));
    update(&mut state, VoiceMsg::Tick(2999));
    assert!(state.status().is_some());
    update(&mut state, VoiceMsg::Tick(3000));
    assert!(state.status().is_none());
    assert_eq!(state.next_tick_ms(), None);
    start(&mut state, original);
}

#[test]
fn used_picker_rows_are_newest_first_and_play_action_stops_playing() {
    let root = fixture_root();
    let input: Value =
        serde_json::from_slice(&fs::read(root.join("inputs/picker-0.json")).unwrap()).unwrap();
    let cache = tempfile::tempdir().unwrap();
    let entries = recordings::session_recordings(
        input["turns"].as_array().unwrap(),
        &RecordingCache::new(cache.path().into()),
    );
    let mut state = VoiceState::default();
    let play = || VoiceMsg::PlayRecordings {
        session_id: "s1".into(),
        oldest_first: entries.clone(),
        binding: "C-x a p".into(),
    };
    assert!(update(&mut state, play()).is_empty());
    let picker = state.picker().unwrap();
    assert_eq!(
        picker.rows().collect::<Vec<_>>(),
        [
            ("answer.mp3", "Vis attached it"),
            ("memo.m4a", "you sent it")
        ]
    );
    let effects = update(
        &mut state,
        VoiceMsg::PickRecording {
            index: 1,
            binding: "C-x a p".into(),
        },
    );
    let [
        VoiceEffect::Play {
            id, entry, hint, ..
        },
    ] = effects.as_slice()
    else {
        panic!("{effects:?}")
    };
    assert_eq!(entry.source, Source::User);
    assert_eq!(hint, "C-x a p stops");
    assert_eq!(state.status().unwrap().text, "◌ Loading memo.m4a");
    assert!(
        matches!(update(&mut state, play()).as_slice(), [VoiceEffect::StopPlayback { generation }] if generation > id)
    );
    update(
        &mut state,
        VoiceMsg::PlaybackProgress {
            id: *id,
            status: "stale".into(),
        },
    );
    assert!(state.status().is_none());
}

#[test]
fn reaching_for_the_microphone_stops_speech() {
    let mut state = VoiceState::default();
    let target = owner("tab-1", "s1");
    let answer = || VoiceMsg::Answer {
        owner: target.clone(),
        text: " hello ".into(),
        engine: None,
        voice_id: None,
    };
    assert!(update(&mut state, answer()).is_empty());
    update(&mut state, VoiceMsg::ToggleConversation("tab-1".into()));
    assert!(
        matches!(update(&mut state, answer()).as_slice(), [VoiceEffect::Speak {text, ..}] if text == "hello")
    );
    let effects = update(
        &mut state,
        VoiceMsg::StartCapture {
            owner: Some(target),
            engine: None,
        },
    );
    assert!(matches!(
        effects.as_slice(),
        [
            VoiceEffect::StopPlayback { .. },
            VoiceEffect::StartCapture { .. }
        ]
    ));
}

#[test]
fn audio_diagnostic_preserves_the_lines_and_order() {
    let text = diagnostics(
        "macos",
        1,
        2,
        "unavailable: no capture",
        "available",
        |command| (command == "sox").then(|| PathBuf::from("/opt/homebrew/bin/sox")),
    );
    assert_eq!(
        text,
        "providers=1\nmixers=2\ntarget-line=unavailable: no capture\nsource-line=available\nsox=/opt/homebrew/bin/sox\nffmpeg=unavailable\n"
    );
    let text = diagnostics("linux", 1, 0, "unavailable", "unavailable", |_| None);
    assert!(text.ends_with("pipewire=unavailable\npulse=unavailable\n"));
}

fn fixture_root() -> PathBuf {
    workspace::current_workspace()
        .unwrap()
        .join("apps/vis-tui/fixtures/voice")
}

#[test]
fn voice_status_fits_narrow_and_wide_footers() {
    let root = fixture_root();
    let mut matched = 0;
    for path in fs::read_dir(root.join("inputs")).unwrap() {
        let path = path.unwrap().path();
        if !path
            .file_name()
            .unwrap()
            .to_string_lossy()
            .starts_with("status-")
        {
            continue;
        }
        let input: Value = serde_json::from_slice(&fs::read(&path).unwrap()).unwrap();
        let status = (!input.as_object().unwrap().is_empty())
            .then(|| serde_json::from_value::<Status>(input).unwrap());
        for theme in Theme::all() {
            for cols in [24, 92] {
                let mut terminal = Terminal::new(TestBackend::new(cols, 1)).unwrap();
                terminal
                    .draw(|frame| {
                        let area = frame.area();
                        let buffer = frame.buffer_mut();
                        buffer.set_style(
                            area,
                            Style::default()
                                .fg(theme.color("footer-fg"))
                                .bg(theme.color("terminal-bg")),
                        );
                        if let Some(status) = status.as_ref() {
                            render_status(area, buffer, status, theme);
                        }
                    })
                    .unwrap();
                let rows = render_check::rows(terminal.backend().buffer());
                if let Some(status) = &status {
                    assert!(rows[0].contains(status.text.split_whitespace().next().unwrap()));
                    if vis_tui_text::width(&status.text) <= usize::from(cols) {
                        assert!(rows[0].contains(&status.text));
                    }
                } else {
                    assert!(rows[0].trim().is_empty());
                }
                matched += 1;
            }
        }
    }
    assert_eq!(matched, 300);
    let playing: Status =
        serde_json::from_slice(&fs::read(root.join("inputs/status-playing.json")).unwrap())
            .unwrap();
    assert_eq!(
        super::runtime::playback_label("answer.mp3", 2, Some(65), "C-x a p stops"),
        playing.text
    );
}

#[test]
fn staged_audio_has_the_original_path_and_non_audio_is_excluded() {
    let path = Path::new("/tmp/memo.wav");
    let audio = staged_recording(path, "Audio/WAV", None).unwrap();
    assert_eq!(audio.filename, "memo.wav");
    assert_eq!(audio.path.as_deref(), Some(path));
    assert!(staged_recording(Path::new("/tmp/a.pdf"), "application/pdf", None).is_none());
}

#[test]
fn extracts_speakable_paragraphs() {
    let input: Vec<Value> =
        serde_json::from_slice(&fs::read(fixture_root().join("inputs/speech-text.json")).unwrap())
            .unwrap();
    assert_eq!(input.len(), 5);
    for case in input {
        let markdown = case["markdown"].as_str().unwrap();
        let expected = case["text"].as_str().unwrap();
        assert_eq!(super::speech_text(markdown), expected, "{markdown:?}");
    }
}

#[test]
fn recording_picker_shows_the_selected_recording_and_plays_it() {
    use crate::dialogs::{self, DialogsMsg, DialogsState, Key};
    use ratatui::layout::Rect;
    let root = fixture_root();
    let mut matched = 0;
    for theme in Theme::all() {
        for (cols, rows) in [(24, 10), (92, 20)] {
            for selected in 0..=1 {
                let path = root.join("inputs").join(format!("picker-{selected}.json"));
                let input: Value = serde_json::from_slice(&fs::read(path).unwrap()).unwrap();
                assert_eq!(input["selected"], selected);
                let cache = tempfile::tempdir().unwrap();
                let entries = recordings::session_recordings(
                    input["turns"].as_array().unwrap(),
                    &RecordingCache::new(cache.path().into()),
                );
                let mut voice = VoiceState::default();
                let binding = "C-x a p";
                update(
                    &mut voice,
                    VoiceMsg::PlayRecordings {
                        session_id: "s1".into(),
                        oldest_first: entries,
                        binding: binding.into(),
                    },
                );
                let mut dialogs = DialogsState::default();
                dialogs::update(
                    &mut dialogs,
                    DialogsMsg::Resize(Rect::new(0, 0, cols, rows)),
                );
                dialogs::update(
                    &mut dialogs,
                    DialogsMsg::Open(recording_modal(voice.picker().unwrap())),
                );
                for _ in 0..selected {
                    dialogs::update(&mut dialogs, DialogsMsg::Key(Key::Down));
                }
                let mut terminal = Terminal::new(TestBackend::new(cols, rows)).unwrap();
                terminal
                    .draw(|frame| {
                        dialogs::render(frame.area(), frame.buffer_mut(), &dialogs, theme);
                    })
                    .unwrap();
                let name = if selected == 0 {
                    "answer.mp3"
                } else {
                    "memo.m4a"
                };
                render_check::assert_text(terminal.backend().buffer(), "recording picker", &[name]);
                let effects = dialogs::update(&mut dialogs, DialogsMsg::Key(Key::Enter));
                assert_eq!(effects.len(), 1);
                let message = recording_selection(&effects[0], binding).unwrap();
                let effects = update(&mut voice, message);
                assert!(
                    matches!(effects.as_slice(), [VoiceEffect::Play { entry, .. }]
                    if entry.filename == if selected == 0 { "answer.mp3" } else { "memo.m4a" })
                );
                matched += 1;
            }
        }
    }
    assert_eq!(matched, 40);
    eprintln!("{matched}/{matched} recording picker grids matched");
}
