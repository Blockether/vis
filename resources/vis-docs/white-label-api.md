# White label API

Read, set, and remove the brand of the web app that a gateway serves. A brand gives the web app
your name, logo, header links, and theme.

The examples use the [Python SDK](python-sdk.md). To call the gateway from another language, use
the [OpenAPI document](index.md#build-in-any-language).

## When to use

- **A setup script must brand a new gateway.** Read [Set the brand](#set-the-brand).
- **A tool must add a link to the header.** Read [Read the brand](#read-the-brand). Add the link
  and set the brand again.
- **You must go back to the Vis look.** Read [Remove the brand](#remove-the-brand).

To learn what each key does and where the brand shows, read [White label](white-label.md).

## Before you start

Connect with `Client.gateway()` as in [Connect to a gateway and run a
task](python-sdk.md#connect-to-a-gateway-and-run-a-task). The examples use `client`.

## Operations

| Task | Typed call | Generated method |
|---|---|---|
| Read the brand | `brand.get()` | `client.routes.get_web_brand()` |
| Set the brand | `brand.set(...)` | `client.routes.put_web_brand(body=...)` |
| Remove the brand | `brand.clear()` | `client.routes.delete_web_brand()` |

A set replaces the whole brand. A key that you omit goes back to the Vis default.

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

`set_web_brand()` returns the saved brand. A value that breaks a rule raises `ValueError` before
the request, and the gateway saves nothing.

The gateway also refuses a theme `base` that Vis does not ship and a color variable that the base
theme does not have.

## Read the brand

```python
saved = brand.get()
links = [*saved.get("links", []), {"icon": "globe", "label": "Status", "href": "https://status.acme.example"}]
brand.set(**{**saved, "links": links})
```

`web_brand()` returns a dictionary with only the keys that are set. An empty dictionary means the
Vis look.

## Remove the brand

```python
brand.clear()
```

After a reload, the web app shows the Vis look again. If your build of the web app has its own
brand, that brand stays.

## See also

- To learn what each key of a brand does and how to put a brand in a build, read [White
  label](white-label.md).
- To install the SDK, connect a client, and handle gateway errors, read [Python
  SDK](python-sdk.md).
- To build a client in another language, read [Build in any language](index.md#build-in-any-language).
