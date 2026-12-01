# Sounds API

This API reads and changes the sound settings of the gateway. The values are the settings of the
**Sounds** section in the Companion app and the TUI.

The examples use the [Python SDK](python-sdk.md). To call the gateway from another language, use
the [OpenAPI document](index.md#build-in-any-language).

## When to use

- **A setup script must turn on sounds.** [Turn on sounds and choose a
  preset](#turn-on-sounds-and-choose-a-preset) with one call.
- **The gateway has sound files that you want to use.** [Save your own preset](#save-your-own-preset).
- **A tool must play a sound before a person saves it.** [Preview a sound](#preview-a-sound).
- **A tool must show the current sounds.** [Read the presets](#read-the-presets).

To learn which events play a sound and where the sound plays, read [Sounds](sounds.md).

## Before you start

Connect with `Client.gateway()` as in [Connect to a gateway and run a
task](python-sdk.md#connect-to-a-gateway-and-run-a-task). The examples use `client`. Extensions cannot read or change gateway sound settings.

## Operations

The `sounds` module reads and changes the settings of the connected gateway.

| Task | Typed call | Generated method |
|---|---|---|
| Read the presets | `sounds.get()` | `client.routes.get_setting(setting_id)` |
| Turn on sounds or choose a preset | `sounds.set(...)` | `client.routes.post_settings(body=...)` |
| Save your own preset | `sounds.save_preset(...)` | `client.routes.post_settings(body=...)` |
| Delete your own preset | `sounds.delete_preset(name)` | `client.routes.post_settings(body=...)` |
| Preview a sound | `sounds.preview(slot, value)` | `client.routes.post_setting_preview(setting_id, body=...)` |

A preset has one value for each slot: `finish`, `input` for the question sound, and `error`. A slot
value is one of these:

- An empty value, for no sound.
- The name of a built-in preset, for the sound of that preset. The built-in presets are `classic`,
  `glass`, `soft`, `minimal`, and `bright`.
- A file path on the gateway computer.

## Read the presets

```python
from blockether.vis import sounds

settings = sounds.get()
print(settings.is_enabled, settings.active)
for preset in settings.presets:
    print(preset.name, preset.is_builtin, preset.finish, preset.input, preset.error)
```

`get()` returns a `SoundSettings` object. `presets` lists the built-in presets, then your own.
`preset` is the active preset, and `custom` lists only your own presets.

## Turn on sounds and choose a preset

```python
settings = sounds.set(enabled=True, preset="glass")
print(settings.active)
```

An argument that you omit changes nothing. A preset name matches in any case. An unknown name
raises `ValueError` and changes nothing.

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

`sounds.save_preset()` replaces a preset that has the same name. `None` or an empty value plays no sound
in that slot. After you delete the active preset, the first built-in preset plays.

The gateway checks each file path when you save. For a path that names no file, the gateway returns
an error with a message and saves nothing. The gateway expands a leading `~` on its own computer.

## Preview a sound

```python
played = sounds.preview("input", "glass")
print(played)
```

`preview()` plays one slot value on the gateway computer and saves nothing. It returns `False`
when the value is empty, when another sound plays, or when the computer has no sound program.

## Change the active preset

Use `sounds.activate_preset(name)` to select a saved preset.
`sounds.save_preset` stores a preset and `sounds.delete_preset` removes it.
For async code, use `await aio.sounds.get()`.

## See also

- To learn which events play a sound and where the sound plays, read [Sounds](sounds.md).
- To read and change all settings, read [Configuration API](configuration-api.md).
- To install the SDK, connect a client, and handle gateway errors, read [Python SDK](python-sdk.md).
