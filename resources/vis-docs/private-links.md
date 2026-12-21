# Private links

Private links let Companion open pages through a gateway that runs a proxy.
The current native gateway does not run one.
[Proxy API](private-links-api.md) · [Agent network policy](jail.md)

## Turn on private links

The native gateway accepts `gateway.proxy` in `~/.vis/config.yml` for compatibility.
It does not open a port or enforce the domain and port lists. You can leave these
settings in place. Don't open a firewall port to enable them.

The rest of this page applies only to gateways that support the proxy.
Connect over a [private network](#keep-the-token-safe) first.

1. Add `gateway.proxy` to the gateway's global `~/.vis/config.yml`. Only global settings can enable it.

   ```yaml
   gateway:
     proxy:
       allowed_domains:
         - corp.internal
         - "*.acme.io"
         - 10.20.0.5
       denied_domains:
         - secret.corp.internal
       ports: [80, 443]
       port: 7891
   ```

2. Connect or reopen Companion to read the settings.
3. Tap an allowed link. Tap **Close** to return to the session.

Check the [proxy status](private-links-api.md#read-the-proxy-settings) before you open a link.

## Choose the domains and ports

| Key | Default | Description |
|---|---|---|
| `allowed_domains` | Required | List at least one host. `corp.internal` and `*.corp.internal` both match the root and all subdomains. IPs match themselves. Bare `*` is invalid. Hostnames ignore case and trailing periods. |
| `denied_domains` | `[]` | Refuses matching hosts even if allowed. |
| `ports` | `[80, 443]` | Allowed destinations. A URL without a port uses `80` for `http` or `443` for `https`. |
| `port` | A free port | Gateway proxy listener. It may change on restart unless set. Set it if the firewall needs a fixed port. |

The proxy checks the token and blocks unlisted or denied hosts, disallowed ports, and the
gateway's own ports. Companion fetches other hosts' resources directly, including fonts,
scripts, and images.

## Where private links work

| App | Behavior |
|---|---|
| Android | Opens in the app. Needs a current Android System WebView. |
| iOS and iPadOS 17 or later | Opens in the app. Older versions use Safari. |
| macOS 14 or later, Windows, and Linux | Opens in a separate app window. A loopback relay adds the token for allowed hosts and sends other requests directly. If app and gateway share a computer, the system browser opens links directly. |
| Companion in a browser | Opens links as usual. A web page cannot set a proxy. |

## Keep the token safe

Use a tailnet or VPN. The gateway token doubles as the proxy username and unlocks both services.
It travels unencrypted even when `https` encrypts the page to the host. An `http` page reaches
the gateway unencrypted too.

## Fix a link that does not open

| Problem | What to check |
|---|---|
| Opens in system browser | Check the allowed domain and port, the connected gateway, and whether its version supports private links. |
| `403 Forbidden` | Check `denied_domains`, `ports`, and whether the gateway can resolve the host. |
| Page fails to load | Open proxy `port` through the firewall at the gateway address in the app. A tunnel such as `cloudflared` that forwards only the gateway port misses the proxy. |
| Android disconnects on open | Remove the gateway host from `allowed_domains`. The open browser applies proxy settings to all app web views. |

- [Run a gateway](gateway-service.md)
- [Gateway pairing address](configuration.md#gateway-pairing-address)
