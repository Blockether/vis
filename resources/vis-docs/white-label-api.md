# White label API

The Python SDK's `brand` module reads, sets, and removes the gateway's [web brand](white-label.md).
You can also generate a client from [OpenAPI](index.md#build-in-any-language).

## Before you start

Run the examples in a [`Client.gateway()` context](python-sdk.md#connect-to-a-gateway-and-run-a-task).

## Operations

| Task | Typed call | Generated method |
|---|---|---|
| Read the brand | `brand.get()` | `client.routes.get_web_brand()` |
| Set the brand | `brand.set(...)` | `client.routes.put_web_brand(body=...)` |
| Remove the brand | `brand.clear()` | `client.routes.delete_web_brand()` |

## Set the brand

```python
from blockether.vis import brand

saved = brand.set(
    name="Acme",
    logo="https://acme.example/logo.svg",
    href="https://acme.example",
    links=[
        {"icon": "book", "label": "Handbook", "href": "https://acme.example/handbook"},
        {"icon": "chat", "label": "Support", "href": "https://acme.example/support"},
    ],
    theme={
        "base": "tokyonight-night",
        "label": "Acme Night",
        "colors": {"--vis-color-bg": "#101010", "--vis-color-primary": "#e11d48"},
    },
)
print(saved["name"])
```

`brand.set(...)` replaces and returns the saved brand. Omitted keys use the
[build brand or Vis defaults](white-label.md#where-to-set-the-brand).

| Error | What happens |
|---|---|
| Invalid schema value | The SDK raises `ValueError` before sending the request. |
| Unknown theme `base` or CSS variable missing from that theme | The gateway rejects the request. |

Both errors leave the saved brand intact.

## Read the brand

```python
saved = brand.get()
links = [*saved.get("links", []), {"icon": "globe", "label": "Status", "href": "https://status.acme.example"}]
brand.set(**{**saved, "links": links})
```

`brand.get()` returns a dict of saved overrides, or `{}` if there are none.

## Remove the brand

```python
brand.clear()
```

Reload to see the build brand or Vis defaults.
