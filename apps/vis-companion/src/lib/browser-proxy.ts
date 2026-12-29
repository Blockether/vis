/** Sites that refuse frames. The dev gateway shows them through its proxy, see `browser_proxy.rs`. */
const refusing = ['wp.pl', 'google.com'];
const suffix = '.vis-page.localhost:17891';

export function refusesFrames(url: string): boolean {
  const { hostname } = new URL(url);
  return refusing.some((site) => hostname === site || hostname.endsWith('.' + site));
}

/** The address for the frame, or null if this page has no proxy: a release, or Vis on another machine. */
export function proxied(url: string): string | null {
  const isLocal = ['localhost', '127.0.0.1'].includes(window.location.hostname);
  if (!import.meta.env.DEV || !isLocal) return null;
  const { hostname, pathname, search, hash } = new URL(url);
  return 'http://' + hostname + suffix + pathname + search + hash;
}

/** Only the proxy origin that served the document can describe it. */
export function proxyVisit(requested: string, origin: string, address: unknown, icon: unknown) {
  if (typeof address !== 'string' || !URL.canParse(address)) return;
  const page = new URL(address);
  if (page.origin !== origin || page.protocol !== 'http:' || !page.host.endsWith(suffix) ||
      page.username || page.password) return;
  const host = page.host.slice(0, -suffix.length);
  const initial = new URL(requested).hostname;
  if (!refusing.some(site => [initial, host].every(name => name === site || name.endsWith('.' + site)))) return;
  const site = 'https://' + host;
  const url = site + page.pathname + page.search + page.hash;
  const image = typeof icon === 'string' && URL.canParse(icon) ? new URL(icon) : null;
  const path = image && (image.origin === origin || image.origin === site) && !image.username && !image.password
    ? image.pathname + image.search : '/favicon.ico';
  return { url, icon: site + path };
}
