export type PageLayout = 'mobile' | 'desktop';

const suffix = {
  desktop: '.vis-page.localhost:17891',
  mobile: '.vis-mobile.localhost:17891',
};

/** Only the local dev gateway offers the public HTTPS proxy. Leave local previews alone. */
export function proxied(url: string, layout: PageLayout = 'desktop'): string | null {
  const isLocal = ['localhost', '127.0.0.1'].includes(window.location.hostname);
  if (!import.meta.env.DEV || !isLocal || !URL.canParse(url)) return null;
  const { protocol, hostname, port, pathname, search, hash, username, password } = new URL(url);
  if (protocol !== 'https:' || port || username || password || !hostname.includes('.') ||
      /(?:\.(?:localhost|local|internal|lan|home|test|example|invalid|\d+)|\.)$/.test(hostname)) return null;
  return 'http://' + hostname + suffix[layout] + pathname + search + hash;
}

/** A frame may navigate across sites. Only its actual origin can report the new URL. */
export function proxyVisit(layout: PageLayout, origin: string, address: unknown, icon: unknown) {
  if (typeof address !== 'string' || !URL.canParse(address)) return;
  const page = new URL(address);
  if (page.origin !== origin || page.protocol !== 'http:' || !page.host.endsWith(suffix[layout]) ||
      page.username || page.password) return;
  const host = page.host.slice(0, -suffix[layout].length);
  const site = 'https://' + host;
  const url = site + page.pathname + page.search + page.hash;
  if (proxied(url, layout) !== page.href) return;
  const image = typeof icon === 'string' && URL.canParse(icon) ? new URL(icon) : null;
  const path = image && (image.origin === origin || image.origin === site) && !image.username && !image.password
    ? image.pathname + image.search : '/favicon.ico';
  return { url, icon: site + path };
}
