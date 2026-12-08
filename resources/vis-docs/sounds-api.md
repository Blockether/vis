# Sounds API

Python's `sounds` module reads and changes [Companion and TUI sound settings](sounds.md).
For HTTP, use the [OpenAPI document](index.md#build-in-any-language).

## Before you start

[Connect as `client` with `Client.gateway()`](python-sdk.md#connect-to-a-gateway-and-run-a-task).
Gateway sound settings are unavailable in extensions.

## Operations

| Task | Typed call | Generated method |
|---|---|---|
| Read presets | `sounds.get()` | `client.routes.get_setting(setting_id)` |
| Turn on sounds or choose a preset | `sounds.set(...)` | `client.routes.post_settings(body=...)` |
| Save a custom preset | `sounds.save_preset(...)` | `client.routes.post_settings(body=...)` |
| Delete a custom preset | `sounds.delete_preset(name)` | `client.routes.post_settings(body=...)` |
| Preview | `sounds.preview(slot, value)` | `client.routes.post_setting_preview(setting_id, body=...)` |

Slots `finish`, `input` (question), and `error` take a gateway path, an empty value for silence,
or `classic`, `glass`, `soft`, `minimal`, or `bright`.

## Read the presets

```python
from blockether.vis import sounds

settings = sounds.get()
print(settings.is_enabled, settings.active)
for preset in settings.presets:
    print(preset.name, preset.is_builtin, preset.finish, preset.input, preset.error)
```

| `SoundSettings` field | Value |
|---|---|
| `active` | Active preset name |
| `preset` | Its `SoundPreset`, or `None` if missing |
| `presets` | Built-in presets, then custom presets |
| `custom` | Custom presets only |

## Turn on sounds and choose a preset

```python
settings = sounds.set(enabled=True, preset="glass")
print(settings.active)
```

Omit an argument to keep its setting. Names ignore case. An unknown name raises `ValueError`
and leaves settings intact.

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

`sounds.save_preset()` replaces a custom preset with the same name. Use `None` or empty values for silence.
Deleting the active preset selects the first built-in preset. The gateway expands `~` locally
and rejects a save if a file is missing.

## Preview a sound

```python
played = sounds.preview("input", "glass")
print(played)
```

`preview()` plays the supplied value on the gateway without saving. If it starts, it replaces current playback.
Empty values or a missing player return `False`.

## Change the active preset

Select with `sounds.activate_preset(name)`. Read settings asynchronously with `await aio.sounds.get()`.

- [Configuration API](configuration-api.md)
