# Private links API

The Private links API lets your program send HTTP requests to hosts on the gateway's network.
For example, a script can read a company wiki that your computer cannot reach directly. Use
these calls from the [Python SDK](python-sdk.md), or build a client from the
[OpenAPI document](index.md#build-in-any-language).

## When to use

- **A script must read a company host that only the gateway reaches.** [Send a request through the
  proxy](#send-a-request-through-the-proxy).
- **A tool must know if the gateway opens a link.** [Check a link](#check-a-link).
- **A client must show the proxy settings.** [Read the proxy settings](#read-the-proxy-settings).

To turn on the proxy and choose the domains, read [Private links](private-links.md).

## Before you start

Connect with `Client.gateway()` and the gateway token, as in
[Connect to a gateway and run a task](python-sdk.md#connect-to-a-gateway-and-run-a-task). The examples
use `client`. Without a token, `client.proxy()` raises `ValueError`.
[Enable private links](private-links.md#turn-on-private-links) before you send requests through the proxy.

## Operations

| Task | Typed call | Generated method |
|---|---|---|
| Read the proxy settings | `client.proxy()` | `client.routes.get_proxy()` |
| Check a link | `proxy.covers(link)` | None |
| Get the proxy URL for a link | `proxy.proxy_for(link)` | None |
| Send requests through the proxy | `proxy.opener()` | None |

## Read the proxy settings

```python
proxy = client.proxy()
if proxy is None:
    print("The proxy is off.")
else:
    print(proxy.host, proxy.port, proxy.allowed_domains, proxy.denied_domains, proxy.ports)
```

`client.proxy()` reads current settings on every call. It returns `None` when the proxy is off.
Otherwise it returns a `GatewayProxy`. Its `host` comes from the client URL, and its text
representation hides the token.

## Check a link

```python
link = "https://grafana.acme.io/d/latency"
print(proxy.covers(link))
```

`covers(link)` returns `True` if the HTTP or HTTPS link matches the gateway's
[domain and port rules](private-links.md#choose-the-domains-and-ports).

## Send a request through the proxy

```python
link = "https://wiki.corp.internal/start"
with proxy.opener().open(link) as answer:
    print(answer.status, answer.read()[:200])
```

`opener()` returns a `urllib` opener. It proxies covered URLs and opens others directly. It
checks coverage again on redirects, so an unlisted host does not receive the token.

For other HTTP libraries, use `proxy_for(link)` for each URL. The result is `None` if the proxy
does not cover that link. Otherwise the URL contains the token. Keep it out of logs.

```python
import httpx

response = httpx.get(link, proxy=proxy.proxy_for(link))
```

## See also

- To configure the proxy and open private pages in Companion, read [Private links](private-links.md).
- To build a client in another language, read [Build in any language](index.md#build-in-any-language).
