# Private links

Private links let Companion open pages that the gateway can reach but your device cannot. For
example, you can open a company wiki or VPC dashboard from your phone. The gateway makes the
request on its network, and Companion shows the page in its own browser.

## When to use

- **A link in a session opens on the gateway computer but not on your phone.** [Turn on private
  links](#turn-on-private-links) on the gateway.
- **You must limit the company hosts that the app can open.** [Choose the domains and
  ports](#choose-the-domains-and-ports).
- **A private link opens in the system browser or shows an error.** [Fix a link that does not
  open](#fix-a-link-that-does-not-open).
- **A script must reach the same hosts.** Read [Private links API](private-links-api.md).

To limit the hosts that the commands of the agent can reach, read [Process jail and network
policy](jail.md).

## Turn on private links

Your device sends the gateway token to the proxy without encryption. Before you enable the proxy,
connect your device to the gateway over a [private network](#keep-the-token-safe).

1. On the gateway computer, add `gateway.proxy` to the global `~/.vis/config.yml`:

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

2. Open Companion. The app reads the proxy settings on connect and each time you reopen it.
3. Tap a link to an allowed domain. The page opens inside Companion. Tap **Close** to return to the session.

You can change `gateway.proxy` without restarting the gateway. A project configuration cannot
turn on the proxy.

## Choose the domains and ports

| Key | Default | Description |
|---|---|---|
| `allowed_domains` | None, required | One or more hosts the gateway can open. |
| `denied_domains` | `[]` | Hosts to refuse, even if an allow rule matches. |
| `ports` | `[80, 443]` | Destination ports a link can use. |
| `port` | A free port | Proxy listener port on the gateway. Set it if a firewall needs a fixed port. Otherwise it may change on restart. |

Both `corp.internal` and `*.corp.internal` match the root domain and all its subdomains. An IP
address matches only itself. A bare `*` is invalid, so you cannot allow every host. The gateway
ignores case and a trailing period in hostnames.

If the link has no port, `http` uses `80` and `https` uses `443`. The app uses the proxy only for
allowed hosts. Your device loads other resources, such as fonts, scripts, or images, directly.
The proxy checks the token and refuses unlisted hosts, denied domains, disallowed ports, and the
gateway's own ports.

## Where private links work

| App | Private links |
|---|---|
| Android | In the app. Requires a current Android System WebView. |
| iOS and iPadOS 17 or later | In the app. Older versions open links in Safari. |
| macOS 14 or later, Windows, and Linux | In a separate desktop app window. |
| The web app in a browser | No change. A web page cannot set a proxy. |

The desktop app starts a loopback relay. The relay adds the gateway token to requests for allowed
hosts and sends other requests directly. If the gateway and app are on the same computer, links
open in the system browser. That browser already has access to the gateway's network.

## Keep the token safe

The gateway token is the proxy username. Anyone with the token can use both the proxy and the
gateway. The device sends the token unencrypted, even when the page itself stays encrypted over
`https` from the device to the company host. An `http` page goes to the gateway unencrypted.
Use a private network such as your tailnet or a VPN.

## Fix a link that does not open

| Problem | What to check |
| --- | --- |
| Link opens in the system browser | Check the domain and port against the allow lists. Check that the app connects to the right gateway and that the gateway version supports private links. |
| Page shows `403 Forbidden` | Check `denied_domains` and `ports`. The gateway also refuses the link if it cannot resolve the host. |
| Page does not load | Allow the proxy `port` through the firewall at the gateway address in the app. A tunnel such as `cloudflared` that forwards only the gateway port does not forward the proxy. |
| Android app disconnects when a private link opens | Remove the gateway host from `allowed_domains`. The proxy setting applies to every app web view while the browser is open. |

## See also

- To read proxy settings or use the proxy from code, read [Private links API](private-links-api.md).
- To install a gateway for your team, read [Running a gateway](gateway-service.md).
- To set the address in a pairing link, read [Gateway pairing address](configuration.md#gateway-pairing-address).
