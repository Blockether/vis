# Sounds API

The `sounds` module reads and changes the gateway's sound settings from Python. It uses the same
values as **Sounds** in the Companion app and TUI. For a client in another language, use the
[OpenAPI document](index.md#build-in-any-language).

## When to use

- **A setup script must turn on sounds.** [Turn on sounds and choose a
  preset](#turn-on-sounds-and-choose-a-preset) with one call.
- **The gateway has sound files that you want to use.** [Save your own preset](#save-your-own-preset).
- **A tool must play a sound before a person saves it.** [Preview a sound](#preview-a-sound).
- **A tool must show the current sounds.** [Read the presets](#read-the-presets).

To learn which events play a sound and where the sound plays, read [Sounds](sounds.md).

## Before you start

Connect as `client` with `Client.gateway()`. See
[Connect to a gateway and run a task](python-sdk.md#connect-to-a-gateway-and-run-a-task) for setup.
Extensions cannot read or change gateway sound settings.

## Operations

| Task | Typed call | Generated method |
|---|---|---|
| Read the presets | `sounds.get()` | `client.routes.get_setting(setting_id)` |
| Turn on sounds or choose a preset | `sounds.set(...)` | `client.routes.post_settings(body=...)` |
| Save your own preset | `sounds.save_preset(...)` | `client.routes.post_settings(body=...)` |
| Delete your own preset | `sounds.delete_preset(name)` | `client.routes.post_settings(body=...)` |
| Preview a sound | `sounds.preview(slot, value)` | `client.routes.post_setting_preview(setting_id, body=...)` |

Presets have `finish`, `input`, and `error` slots. `input` is the question sound. A slot takes a
file path on the gateway, an empty value for silence, or a built-in preset name. The names are
`classic`, `glass`, `soft`, `minimal`, and `bright`.

## Read the presets

```python
from blockether.vis import sounds

settings = sounds.get()
print(settings.is_enabled, settings.active)
for preset in settings.presets:
    print(preset.name, preset.is_builtin, preset.finish, preset.input, preset.error)
```

`get()` returns `SoundSettings`. `active` is the active preset's name. `preset` is the active
`SoundPreset`, or `None` if no preset matches that name. `presets` lists built-in presets before
custom presets. `custom` lists only custom presets.

## Turn on sounds and choose a preset

```python
settings = sounds.set(enabled=True, preset="glass")
print(settings.active)
```

Omit an argument to leave its setting unchanged. Names match regardless of case. An unknown
name raises `ValueError` without changing settings.

## Save your own preset

```python
from pathlib import Path

settings = sounds.save_preset(
    "My mix",
    finish="glass",
    input=Path("~/Sounds/question.wav"),
    error=None,
    activate=True,
)
print(settings.preset)
sounds.delete_preset("My mix")
```

`sounds.save_preset()` replaces any custom preset with the same name. Pass `None` or an empty
value for a silent slot. When you delete the active preset, the gateway uses the first built-in
preset.

The gateway expands a leading `~` on its own computer. If any file is missing, the gateway
returns an error message and does not save the preset.

## Preview a sound

```python
played = sounds.preview("input", "glass")
print(played)
```

`preview()` plays the supplied `value` on the gateway without saving it. The call returns `False`
if `value` is empty or the gateway has no playback program. If playback starts, it replaces the
current sound.

## Change the active preset

Select a saved preset with `sounds.activate_preset(name)`. For async code, use
`await aio.sounds.get()` to read the settings.

## See also

- To see when and where sounds play, read [Sounds](sounds.md).
- To read and change other settings, read [Configuration API](configuration-api.md).
- To install the SDK, connect a client, or handle gateway errors, read [Python SDK](python-sdk.md).
