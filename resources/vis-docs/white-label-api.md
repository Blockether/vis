# White label API

The `brand` module reads, sets, and removes the gateway's web brand from Python. A brand gives the
web app your name, logo, header links, and theme. Use the [Python SDK](python-sdk.md) or build a
client from the [OpenAPI document](index.md#build-in-any-language).

## When to use

- **A setup script must brand a new gateway.** Read [Set the brand](#set-the-brand).
- **A tool must add a link to the header.** Read [Read the brand](#read-the-brand). Add the link
  and set the brand again.
- **You must go back to the Vis look.** Read [Remove the brand](#remove-the-brand).

To learn what each key does and where the brand shows, read [White label](white-label.md).

## Before you start

Connect to the gateway with `Client.gateway()` and run the examples inside the client context.
See [Connect to a gateway and run a task](python-sdk.md#connect-to-a-gateway-and-run-a-task) for setup.

## Operations

| Task | Typed call | Generated method |
|---|---|---|
| Read the brand | `brand.get()` | `client.routes.get_web_brand()` |
| Set the brand | `brand.set(...)` | `client.routes.put_web_brand(body=...)` |
| Remove the brand | `brand.clear()` | `client.routes.delete_web_brand()` |

`brand.set(...)` replaces the whole gateway brand. Omitted keys no longer override the
[build brand or Vis defaults](white-label.md#where-to-set-the-brand).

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
        "colors": {"--bg": "#101010", "--primary": "#e11d48"},
    },
)
print(saved["name"])
```

`brand.set(...)` returns the saved brand. If a value violates the schema, the SDK raises
`ValueError` before it sends the request. The gateway rejects a theme `base` that Vis does not
ship or a color variable absent from that theme. These errors leave the saved brand unchanged.

## Read the brand

```python
saved = brand.get()
links = [*saved.get("links", []), {"icon": "globe", "label": "Status", "href": "https://status.acme.example"}]
brand.set(**{**saved, "links": links})
```

`brand.get()` returns a dictionary with only the saved keys. An empty dictionary means the
gateway has no brand overrides.

## Remove the brand

```python
brand.clear()
```

Reload to see the Vis look again. If your web build has its own brand, the app shows that instead.

## See also

- To look up keys or include a brand at build time, read [White label](white-label.md).
- To install the SDK, connect, or handle gateway errors, read [Python SDK](python-sdk.md).
- To build a client in another language, read [Build in any language](index.md#build-in-any-language).
