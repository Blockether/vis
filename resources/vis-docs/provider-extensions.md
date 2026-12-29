# Provider extensions

A provider extension adds an LLM service with its own sign-in or model list. Register it with
`ext.provider`. For an endpoint and API key alone, use
[provider settings in `vis.yml`](configuration.md#providers-and-models).

## Declare and load a provider

1. Save `.vis/extensions/example_provider.py` in your project. Use a service you may access and
   substitute its endpoint and model. The example needs no extra Python packages.

```python
import os
from blockether.vis import Extension
from blockether.vis.providers import ProviderCredential, ProviderPreset, ProviderStatus

ext = Extension(
    "provider-example",
    description="An OpenAI-compatible provider.",
    permissions={"env": ["EXAMPLE_API_KEY"]},
)


def status() -> ProviderStatus:
    return ProviderStatus(
        is_authenticated=bool(os.environ.get("EXAMPLE_API_KEY")),
        source="env-var",
    )


@ext.provider(
    "example",
    "Example AI",
    preset=ProviderPreset(
        base_url="https://gateway.example.com/v1",
        api_style="openai",
        default_models=["example-model"],
    ),
    status_fn=status,
)
def credential() -> ProviderCredential | None:
    token = os.environ.get("EXAMPLE_API_KEY")
    return ProviderCredential(token) if token else None
```

2. Set `EXAMPLE_API_KEY` in the project environment, local `.env`, or
   [gateway startup environment](extension-api.md#environment). Keep it out of Git.
3. Start Vis in the project or run `/reload`. Check for a key with
   `vis-agent providers status example`.
4. Open a session in the project. Its model list shows `Example AI`, so **Add provider** does not
   list it. Select the real model and send a request to test the key.

## Records

| Record | Fields |
| --- | --- |
| `ProviderPreset` | `base_url`, `api_style`, `default_models`, `responses_path`, `llm_headers`, `extra_body`, `network`, `is_hidden` |
| `ProviderCredential` | `token`, optional `api_url`, `api_style`, `responses_path`, `llm_headers`, `source` |
| `ProviderStatus` | `is_authenticated`, `source`, display-only `extra` |
| `ProviderModel` | `name`, `context`, `is_tools_supported`, `is_vision_supported`, JSON-only `extra` |
| `ProviderLimits` | `limits` (list of `ProviderLimit`), `rpm`, `tpm`, `note`, `error` |

An unknown field of a preset is an error that names the field.

Configuration overrides credentials, which override the preset. Vis takes the entire header map from
the first source with headers.

| Setting | Values and effects |
| --- | --- |
| Provider or model `api_style` | `anthropic`, `openai`, `openai-responses`, `gemini`, or aliases. An unknown model format logs a warning, drops the whole `enrich_models_fn` list, and keeps configured models. |
| Per-model override | Set `extra={"api_style": "anthropic"}` on a `ProviderModel` to serve Claude on `/messages` and other models on the Responses API. |
| `ProviderPreset.network` | The [timeouts](configuration.md#router) of a slow service, such as `{"ttft_timeout_ms": 600000}`. |
| `ProviderPreset.is_hidden` | `True` leaves the provider out of the provider and model lists until `providers` in `vis.yml` has an entry with its `id`. |
| [`ProviderModel.is_vision_supported`](configuration.md#images) | `True` sends pictures, `False` sends descriptions, and `None` follows the catalog. |

A record's `repr` hides tokens and headers. Keep credentials out of logs and status metadata. Return
`None` when a credential is missing or empty.

### Model prices

Override the built-in price with `pricing` in `ProviderModel.extra`.

```python
from blockether.vis.providers import ProviderModel

ProviderModel(
    name="claude-haiku-5-5",
    context=1000000,
    is_tools_supported=True,
    extra={"pricing": {"input": 0.11, "output": 0.55,
                       "tiers": [{"above_tokens": 100000, "input": 0.55, "output": 2.75}]}},
)
```

Use USD per 1 million tokens. `input` and `output` are required: without one of them Vis keeps the
built-in price. Optional keys are `cache_read`, `cache_write`, `cache_write_5m` and
`cache_write_1h`. A row of `tiers` has the rates for prompts above `above_tokens`. A rate that is
negative or not a number counts as absent. Vis uses the prices of the provider that answers.

## Callbacks

| Callback | Signature | Purpose |
| --- | --- | --- |
| `get_token_fn`, `detect_fn` | `() -> ProviderCredential \| None` | Read a credential without starting login. |
| `refresh_token_fn` | `(rejected: str \| None) -> ProviderCredential \| None` | Renew a token. Also accepts zero arguments. |
| `status_fn` | `() -> ProviderStatus \| None` | Report sign-in status. |
| `limits_fn` | `() -> ProviderLimits \| None` | Report usage and quota. |
| `auth_fn` | `(printer) -> str \| bool \| None` | Sign in interactively. Use `printer(line)` for instructions. |
| `auth_prompt_fn` | `() -> Sequence[str] \| str \| None` | Return static login instructions. |
| `logout_fn` | `() -> None` | Discard the credential. |
| `enrich_models_fn` | `(provider, router_opts) -> Sequence[ProviderModel] \| None` | Extend the model list. `None` keeps defaults. |
| `on_selected_fn` | `(event) -> None` | Notify after selection. |

Callbacks are optional. Vis rejects async callbacks and bad signatures at declaration. Passive
failures log errors and return no result. Auth errors reach the caller. Startup, status, and limits
checks lack the session that `hitl.ask` needs.

```python
from blockether.vis.providers import ProviderLimit, ProviderLimits, ProviderLimitWindow


def limits() -> ProviderLimits:
    return ProviderLimits(limits=[
        ProviderLimit("daily-tokens", "Daily tokens",
                          scope="account", kind="tokens",
                          precision="exact", source="provider-api",
                          used=25.49, limit=100,
                          window=ProviderLimitWindow("calendar", unit="day", size=1)),
    ])
```

`ProviderLimit` also takes `remaining`, `is_unlimited`, `subject`, and `note`. Run
`vis-agent providers limits <id>` to read usage.

## Managed providers

With `is_managed=True`, the extension sets the endpoint and models and keeps credentials outside
`state.yml`.

```python
@ext.provider(
    "corp-gateway",
    "Corp Gateway",
    is_managed=True,
    preset=ProviderPreset(
        base_url="https://gateway.example.com/v1",
        api_style="openai",
        default_models=["corp-large", "corp-small"],
    ),
    auth_fn=browser_oauth,
)
def issued_token() -> ProviderCredential | None:
    """Read the credential without starting a login."""
    return read_credential()
```

| | Ordinary provider | Managed |
| --- | --- | --- |
| In the model list | In each session that loads the extension | The same |
| Default model of a new session | After an entry in `providers` | At extension load |
| Sign-in | Configured flow | Runtime credential or `auth_fn` |

| Set up | What to provide |
| --- | --- |
| `preset` | Include `default_models`. |
| `get_token_fn()` | Return `ProviderCredential(token)` or `None` if signed out. Leave sign-in to `auth_fn`. |
| `auth_fn(printer)` | If sign-in is needed, complete it, save the token where `get_token_fn()` reads it, and return `"ok"` or `"already-authenticated"`. |
| `status_fn()`, `limits_fn()` | Keep both passive. Renew only in `refresh_token_fn()`. |

If a request lacks a usable token, concurrent requests share one `auth_fn` call. Vis reads
`get_token_fn()` again and continues. Startup, status probes, and the model picker skip sign-in.

| Test sign-in | Action |
| --- | --- |
| CLI | `vis-agent providers auth <id>` |
| First use | Send a request while signed out. |
| Provider row | **Sign in** in Companion. The gateway runs `auth_fn`, and the client shows its `printer` lines. Print a fallback URL in case no browser opens on the gateway. |

## Store and renew tokens safely

Many endpoints replace the refresh token on renewal and reject the old one. Save the new token to
avoid signing in again.

`secrets.write_file(path, text)` replaces the file atomically, creates missing parents, and allows
only the owner to read it. On failure it keeps the old file and raises the error.

Log renewals and failures with `logging.getLogger(__name__)`. Leave out tokens, response bodies,
and error messages.

```python
import json
import logging
from pathlib import Path

from blockether.vis import secrets
from blockether.vis.providers import ProviderCredential

log = logging.getLogger(__name__)

TOKENS = Path.home() / ".example" / "tokens.json"

def refresh(rejected=None):
    saved = json.loads(TOKENS.read_text())
    try:
        fresh = exchange(saved["refresh_token"])  # your token endpoint call
    except Exception as error:
        log.warning("Example token refresh failed: %s", type(error).__name__)
        raise
    secrets.write_file(TOKENS, json.dumps(fresh))
    log.info("Example token refreshed")
    return ProviderCredential(fresh["access_token"])
```

- [Build and load extensions](extending.md)
- [Ship a provider in a custom build](distributions.md)
