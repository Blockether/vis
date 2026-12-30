export type PageLayout = 'mobile' | 'desktop';

const suffix = '.vis-page.localhost:17891';
const marker = '__vis_mobile=1';

/** Only the local dev gateway offers the public HTTPS proxy. Leave local previews alone. */
export function proxied(url: string, layout: PageLayout = 'desktop'): string | null {
  const isLocal = ['localhost', '127.0.0.1'].includes(window.location.hostname);
  if (!import.meta.env.DEV || !isLocal || !URL.canParse(url)) return null;
  const { protocol, hostname, port, pathname, search, hash, username, password } = new URL(url);
  if (protocol !== 'https:' || port || username || password || !hostname.includes('.') ||
      /(?:\.(?:localhost|local|internal|lan|home|test|example|invalid|\d+)|\.)$/.test(hostname)) return null;
  const mode = layout === 'mobile' ? (search ? '&' : '?') + marker : '';
  return 'http://' + hostname + suffix + pathname + search + mode + hash;
}

/** A frame may navigate across sites. Only its actual origin can report the new URL. */
export function proxyVisit(origin: string, address: unknown, icon: unknown) {
  if (typeof address !== 'string' || !URL.canParse(address)) return;
  const page = new URL(address);
  if (page.origin !== origin || page.protocol !== 'http:' || !page.host.endsWith(suffix) ||
      page.username || page.password) return;
  const host = page.host.slice(0, -suffix.length);
  const site = 'https://' + host;
  const url = site + page.pathname + page.search + page.hash;
  if (proxied(url) !== page.href) return;
  const image = typeof icon === 'string' && URL.canParse(icon) ? new URL(icon) : null;
  const path = image && (image.origin === origin || image.origin === site) && !image.username && !image.password
    ? image.pathname + image.search : '/favicon.ico';
  return { url, icon: site + path };
}
