# Provider extensions

A provider extension adds an LLM provider that has its own sign-in or model list. Register it with
`ext.provider` so Vis can offer its models alongside the built-in providers. If the service needs
only an endpoint and an API key, [configure it instead](configuration.md#providers-and-models).

## When to use

- **Your LLM service needs an interactive sign-in, or its tokens expire.** Put sign-in and
  renewal in [callbacks](#callbacks) such as `auth_fn` and `refresh_token_fn`.
- **The model list must come from the service.** Extend the list with `enrich_models_fn`, in
  [Callbacks](#callbacks).
- **The extension must own the credentials of the provider**, outside `state.yml`. Register a
  [managed provider](#managed-providers).
- **Your extension saves tokens to a file, or a sign-in was lost and you must find the cause.**
  Follow [Store and renew tokens safely](#store-and-renew-tokens-safely).

If your service needs only an endpoint and an API key, no extension is necessary. Use
[Configuration](configuration.md#providers-and-models).

## Before you start

Use a service you have permission to access. Replace the example endpoint and model names with
its own. You don't need an external Python package.

## Declare and load a provider

1. Save this entry as `.vis/extensions/example_provider.py` in your project:

```python
import os
from blockether.vis import Extension
from blockether.vis.providers import ProviderCredential, ProviderPreset, ProviderStatus

ext = Extension(
    "provider-example",
    description="An OpenAI-compatible provider.",
    env=["EXAMPLE_API_KEY"],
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

2. Set `EXAMPLE_API_KEY` in the project environment, a local `.env`, or the gateway's startup environment. Do not commit the value. See [when Vis resolves environment variables](extension-api.md#environment).
3. Start Vis in the project or run `/reload`. Run `vis-agent providers status example` in the terminal. The result tells you whether a credential is present, not whether the service accepts it.
4. Add `example` through **Add provider** or the `providers` configuration. Select the real model name. Send a request and check that the selected model returns a response.

## Records

| Record | Fields |
| --- | --- |
| `ProviderPreset` | `base_url`, `api_style`, `default_models`, `responses_path`, `llm_headers`, `extra_body`, `is_hidden`, JSON-only `extra` |
| `ProviderCredential` | `token`, optional `api_url`, `api_style`, `responses_path`, `llm_headers`, `source` |
| `ProviderStatus` | `is_authenticated`, `source`, display-only `extra` |
| `ProviderModel` | `name`, `context`, `is_tools_supported`, `is_vision_supported`, JSON-only `extra` |
| `ProviderLimits` | `limits` (list of `ProviderLimit`), `rpm`, `tpm`, `note`, `error` |

Configuration overrides the credential, which overrides the preset. Vis uses the header map
from the highest-priority level that supplies one. It does not merge maps. For `api_style`, use `anthropic`, `openai`, `openai-responses`,
`gemini`, or one of their aliases.

A gateway can serve Claude on `/messages` and other models on the Responses API. Set
`extra={"api_style": "anthropic"}` on a `ProviderModel` to give the model a different format than
its provider. The model accepts the same values as the preset. If a format is unknown, Vis logs
a warning, discards the whole `enrich_models_fn` list, and keeps the configured models.

`ProviderModel.is_vision_supported` follows the [image setting](configuration.md#images):

| Value | What Vis sends |
| --- | --- |
| `True` | The attached pictures. |
| `False` | Text descriptions of the pictures. |
| `None` | What the model catalog specifies. |

`ProviderModel` does not accept the older names `is_tool_calls_supported`, `is_tool_call` and
`is_image_input`. Use `is_tools_supported` and `is_vision_supported`.

A record's `repr` omits tokens and headers. Do not log credentials or add them to status metadata.
Return `None` when a credential is missing, not a record with an empty token.

### Model prices

If your provider charges a different rate from the public price, set `pricing` in `ProviderModel.extra`:

```python
from blockether.vis.providers import ProviderModel

ProviderModel(
    name="claude-haiku-5-5",
    context=1000000,
    is_tools_supported=True,
    extra={"pricing": {"input": 0.11, "output": 0.55,
                       "input_over_100k": 0.55, "output_over_100k": 2.75}},
)
```

Give rates in USD per 1 million tokens. Use `input`, `output`, `cached_input`, `cache_write`,
`cache_write_5m`, and `cache_write_1h`. For a rate above a prompt size, add `_over_100k`,
`_over_200k`, or `_over_272k` to its key.

Vis prices a response using the provider that served it. Without `pricing`, Vis uses built-in prices.
If a rate isn't a nonnegative number, Vis rejects the provider's model list and logs a warning.

## Callbacks

| Callback | Signature | Purpose |
| --- | --- | --- |
| `get_token_fn`, `detect_fn` | `() -> ProviderCredential \| None` | Read a credential without starting a login. |
| `refresh_token_fn` | `(rejected: str \| None) -> ProviderCredential \| None` | Renew a token. Also accepts zero arguments. |
| `status_fn` | `() -> ProviderStatus \| None` | Report connection state, not quota. |
| `limits_fn` | `() -> ProviderLimits \| None` | Report usage. |
| `auth_fn` | `(printer) -> str \| bool \| None` | Run an interactive login. Print instructions with `printer(line)`. |
| `auth_prompt_fn` | `() -> Sequence[str] \| str \| None` | Return static login instructions. |
| `logout_fn` | `() -> None` | Discard the credential. |
| `enrich_models_fn` | `(provider, router_opts) -> Sequence[ProviderModel] \| None` | Extend the model list. `None` keeps the defaults. |
| `on_selected_fn` | `(event) -> None` | Notify after selection. |

Every callback is optional. Vis rejects async callbacks and invalid signatures at declaration.
If a passive callback fails, Vis logs the error and returns no result. Authentication errors go to the caller.
Startup, status probes, and limits polling have no session, so do not call `hitl.ask` from them.

Report usage as `ProviderLimits`:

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

`ProviderLimit` also accepts `remaining`, `is_unlimited`, `subject`, and `note`. Read the report with
`vis-agent providers limits <id>`.

## Managed providers

With `is_managed=True`, the extension defines the endpoint and models and stores credentials
outside `state.yml`:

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
| Owner | User configuration | Extension |
| **Add provider** dialog | Listed | Absent |
| Appears | After configuration | At extension load |
| Authentication | Configured flow | Runtime credential or extension's `auth_fn` |

1. Supply a `preset` with `default_models`.
2. Have `get_token_fn()` return `ProviderCredential(token)` or `None` if the person is signed out. Do not start a sign-in there.
3. If the service needs sign-in, supply `auth_fn(printer)`. Complete the flow and store the credential where `get_token_fn()` reads it. Return `"ok"` or `"already-authenticated"`.
4. Keep `status_fn()` and `limits_fn()` passive. Renew only in `refresh_token_fn()`.

If a request has no usable token, Vis runs `auth_fn` once. Concurrent requests share that sign-in.
Vis then calls `get_token_fn()` again and continues the request. Status probes, startup, and the
model picker never run `auth_fn`.

Test explicit sign-in with `vis-agent providers auth <id>`. To test sign-in on first use, send a
request while signed out.

To start sign-in from the provider row, choose **Sign in** in Companion or **Authenticate** in the
TUI. Vis runs `auth_fn` on the gateway machine. The client shows each line the callback passes to `printer`.
Print a fallback URL in case no browser opens on the gateway machine.

## Store and renew tokens safely

Many token endpoints issue a new refresh token on renewal and reject the old one. If you lose
the new token, the next renewal fails and the person must sign in again.

Use `secrets.write_file(path, text)` to replace the token file in one atomic step. The call creates
missing parent directories and restricts reads to the owner. If the write fails, the old file stays
and the call raises the error.

Log each renewal and failure with `logging.getLogger(__name__)`. Leave out tokens, response bodies,
and error messages because they can contain secrets.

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

## See also

- To configure a provider or the router in `vis.yml`, read [Configuration](configuration.md).
- To build and load the extension, read [Extending Vis](extending.md).
- To ship a provider in a custom build, read [Distributions](distributions.md).
