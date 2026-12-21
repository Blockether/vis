# Private links API

Use the [Python SDK](python-sdk.md) or [OpenAPI](index.md#build-in-any-language) to check
whether a gateway offers a proxy. The current native gateway returns `is_enabled: false`
and `port: null` from `GET /v1/proxy`, even with `gateway.proxy` set.

## Before you start

[Connect as `client` with `Client.gateway()`](python-sdk.md#connect-to-a-gateway-and-run-a-task)
using a gateway token. Without a token, `client.proxy()` raises `ValueError`.
To send requests, you need a gateway that [supports private links](private-links.md#turn-on-private-links).

## Operations

| Task | Typed call | Generated method |
|---|---|---|
| Read settings | `client.proxy()` | `client.routes.get_proxy()` |
| Check a link | `proxy.covers(link)` | None |
| Get a proxy URL | `proxy.proxy_for(link)` | None |
| Send requests | `proxy.opener()` | None |

## Read the proxy settings

```python
proxy = client.proxy()
if proxy is None:
    print("The proxy is off.")
else:
    print(proxy.host, proxy.port, proxy.allowed_domains, proxy.denied_domains, proxy.ports)
```

Each call reads fresh settings. It returns `None` if off or a `GatewayProxy` with `host`
from the client URL. Its text representation hides the token. If you get `None`, stop here.

## Check a link

```python
link = "https://grafana.acme.io/d/latency"
print(proxy.covers(link))
```

`True` means an HTTP or HTTPS link matches the [domain and port rules](private-links.md#choose-the-domains-and-ports).

## Send a request through the proxy

```python
link = "https://wiki.corp.internal/start"
with proxy.opener().open(link) as answer:
    print(answer.status, answer.read()[:200])
```

| Method | Behavior |
|---|---|
| `opener()` | Returns a `urllib` opener. Proxies covered URLs and opens others directly. Checks redirected URLs before sending the token. |
| `proxy_for(link)` | For other HTTP libraries, call it per URL. Returns `None` for uncovered URLs. Keep returned URLs out of logs. They contain the token. |

```python
import httpx

response = httpx.get(link, proxy=proxy.proxy_for(link))
```
