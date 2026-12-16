import { useSyncExternalStore } from 'react';
import { isPrivateLink } from './private-links';
import { isMessageLink } from './message-links';

// Only a paste starts a lookup. Rendering a reply must never contact sites it mentions.
const titles = new Map<string, string>();
const pending = new Set<string>();
const listeners = new Set<() => void>();

function subscribe(notify: () => void) {
  listeners.add(notify);
  return () => { listeners.delete(notify); };
}

export function usePageTitle(href: string) {
  return useSyncExternalStore(subscribe, () => titles.get(href), () => undefined);
}

function remember(href: string, value?: string | null) {
  const title = value?.replace(/\s+/g, ' ').trim();
  if (!title || title === href || /^https?:\/\//i.test(title)) return false;
  if (titles.size >= 256) titles.delete(titles.keys().next().value!);
  titles.set(href, Array.from(title).slice(0, 160).join(''));
  for (const notify of listeners) notify();
  return true;
}

// Parse in an inert template: no scripts, embedded resources or markup in the label.
function markup(html: string) {
  const template = document.createElement('template');
  template.innerHTML = html;
  return template.content;
}

const HEAD_BYTES = 64 * 1024;

async function pageTitle(url: URL) {
  const response = await fetch(url.href, {
    credentials: 'omit', redirect: 'error', referrerPolicy: 'no-referrer',
    signal: AbortSignal.timeout(4000),
  });
  const reader = response.body?.getReader();
  if (!reader) return;
  try {
    if (!response.ok || !/^text\/html\b/i.test(response.headers.get('content-type') ?? '')) return;
    const decoder = new TextDecoder();
    let html = '';
    let left = HEAD_BYTES;
    while (left > 0) {
      const { done, value } = await reader.read();
      if (done) break;
      html += decoder.decode(value.subarray(0, left), { stream: true });
      left -= value.length;
      if (/<\/(?:title|head)\s*>/i.test(html)) break;
    }
    const head = markup(html);
    return head.querySelector('title')?.textContent?.trim() ||
      head.querySelector('meta[property="og:title"]')?.getAttribute('content');
  } finally {
    void reader.cancel().catch(() => {});
  }
}

export function pastedPageTitle(href: string, clipboard: DataTransfer) {
  if (!/^https?:\/\//i.test(href) || !isMessageLink(href) || !URL.canParse(href)) return;
  const url = new URL(href);
  if (url.username || url.password || titles.has(href)) return;
  const html = clipboard.getData('text/html');
  if (html && html.length <= HEAD_BYTES) {
    const link = markup(html).querySelector<HTMLAnchorElement>('a[href]');
    if (link?.href === url.href && remember(href, link.textContent)) return;
  }
  if (!clipboard.types?.includes('text/plain') || pending.has(href) || isPrivateLink(href)) return;
  if (url.port || !url.hostname.includes('.') || /(?:\d|\.local|\.localhost|\.internal|\.lan|\.home)$/i.test(url.hostname)) return;
  url.hash = '';
  pending.add(href);
  void pageTitle(url).then((title) => remember(href, title)).catch(() => {
    // Offline, blocked by CORS or timed out: keep the original link label.
  }).finally(() => pending.delete(href));
}
