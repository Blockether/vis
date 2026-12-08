# Sounds

Vis can play sounds when a turn ends or needs your answer.
[Sounds API](sounds-api.md) · [Notification banners](configuration.md)

## Turn on sounds

In Companion or the TUI, turn on **Settings → Sounds → Sounds**. It starts off.
The **Sound preset** row appears. The next completed turn plays the **Classic** finish sound.

## Which events play a sound

| Sound | Plays when |
|---|---|
| Finish | Your turn finishes. |
| Question | A form needs your answer. |
| Error | Your turn fails or stops, including when you stop it. |

Only turns you send can play sounds. Subagents, Council wakes, and automations are silent. Vis plays one sound at a time,
even when two sessions finish together.

## Choose a preset

In **Sound preset**, preview sounds with the play button, then select and save.
The next sound uses that preset. **Classic**, **Glass**, **Soft**, **Minimal**, and **Bright**
use CC0 sounds from Kenney Interface Sounds.

## Make your own preset

In **Sound preset**, add a unique name, set and test all three sounds, then activate and save.
Vis ignores case and reserves built-in names. You can save up to 50 presets.

| Value | Result |
|---|---|
| Empty | Silence for that event. |
| Built-in preset | Its sound for that event. |
| Path, such as `~/Sounds/done.wav` | File on the gateway. A missing file blocks saving. |

Short WAV files work everywhere. macOS also plays MP3, M4A, and AIFF. Playback stops after 10 seconds.

You can also edit `~/.vis/state.yml`. The slots `finish`, `input`, and `error` map to Finish,
Question, and Error.

```yaml
toggles:
  sounds: true
  sound_presets:
    active: My mix
    custom:
      - name: My mix
        slots:
          finish: glass
          input: ~/Sounds/question.wav
          error: ""
```

## Where the sound plays

Sounds and previews play on the gateway computer.

| System | Program |
|---|---|
| macOS | `afplay` |
| Linux | First installed of `pw-play`, `paplay`, and `aplay`, in that order. |
| Windows | PowerShell with `Media.SoundPlayer`, WAV only. |

## Troubleshooting

| Problem | What to check |
|---|---|
| No sound | Turn on **Sounds** and check the active preset's slot. On Linux, install the PipeWire, PulseAudio, or ALSA tools. |
| Custom file stopped playing | Look for `Sound file not found` in the [gateway log](logging.md). Update the path if the file moved. |
| Wrong computer | [Check where the sound plays](#where-the-sound-plays). |
