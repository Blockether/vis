# Sounds

Vis can play a short sound when a turn ends or needs your answer. You can leave a long task
running in another window and listen for the sound instead of watching the session.

## When to use

- **You do not want to watch a long turn.** [Turn on sounds](#turn-on-sounds) and wait for the
  finish sound.
- **You want to know at once when Vis asks you a question.** The question sound plays when a run
  [waits for your answer](#which-events-play-a-sound).
- **You want different sounds.** [Choose a preset](#choose-a-preset).
- **You want your own sounds, or fewer sounds.** [Make your own preset](#make-your-own-preset).
- **You get no sound.** Read [Troubleshooting](#troubleshooting).

To change sounds from a program or an extension, read [Sounds API](sounds-api.md). For banners on
your phone or desktop, read [Configuration](configuration.md).

## Turn on sounds

Sounds are off by default. In the Companion app or TUI, open the **Sounds** section of settings.
Turn on the **Sounds** toggle. The **Sound preset** row appears, and the next completed turn plays
the finish sound from **Classic**.

## Which events play a sound

A preset assigns one sound to each event:

| Sound | Plays when |
|---|---|
| Finish | A turn that you sent finishes. |
| Question | A run waits for your answer in a form. |
| Error | A turn fails or stops, including when you stop it. |

Sounds play only for turns you send. Subagent turns, council messages that wake the leader, and
automation runs stay silent. Vis plays one sound at a time, so you hear one sound if two sessions finish together.

## Choose a preset

The five built-in presets are **Classic**, **Glass**, **Soft**, **Minimal**, and **Bright**.
Vis uses the CC0 sounds from the Kenney Interface Sounds pack.

1. In **Sounds**, open **Sound preset**.
2. Use the play control next to a sound to preview it.
3. Select a preset and save. The next sound uses that preset.

## Make your own preset

1. In **Sound preset**, add a preset with a unique name. Vis ignores case and reserves built-in names.
2. Set the three sounds. Play each sound to check it.
3. Make the preset active and save.

You can keep up to 50 presets. These are the values for each sound:

| Value | Result |
|---|---|
| Empty | No sound for this event. |
| A built-in preset, such as **Glass** | That preset's sound for this event. |
| A file path, such as `~/Sounds/done.wav` | Plays the file from the gateway computer. Vis rejects a missing path and does not save. |

Use short WAV files, which work on all platforms. macOS also plays MP3, M4A, and AIFF files.
Playback stops after 10 seconds.

To set presets without the settings screen, edit `~/.vis/state.yml`:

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

The slots `finish`, `input`, and `error` correspond to Finish, Question, and Error.

## Where the sound plays

The gateway plays sounds on its own computer, including previews from settings. If the gateway
runs on a server, sounds play there rather than on your device.

| System | Program |
|---|---|
| macOS | `afplay` |
| Linux | The first installed program in this order: `pw-play`, `paplay`, `aplay`. |
| Windows | PowerShell with `Media.SoundPlayer`, WAV only. |

## Troubleshooting

| Problem | What to check |
| --- | --- |
| No sound | Turn on **Sounds** and check the active preset's sound for that event. On Linux, install the PipeWire, PulseAudio, or ALSA tools. |
| A custom file stopped playing | Check the [gateway log](logging.md) for the `Sound file not found` warning. If the file moved, set its new path. |
| Sound plays on another computer | Check [where the gateway plays sounds](#where-the-sound-plays). |

## See also

- To choose or save presets from Python or HTTP, read [Sounds API](sounds-api.md).
- To find `state.yml` and other settings, read [Configuration](configuration.md).
- To learn about subagents and the leader, read [Council](council.md).
