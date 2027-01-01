import { manualHref } from './reference';
import { renderer } from './renderer';
import { invalidateCatalog, pluginCatalog } from './referenceSearch';
import type { ReferencePage } from './DesignLayout';

const docs = manualHref('');
const design = (path: string) => path === '/design/' || (docs !== '/' && path === '/');
const manual = (path: string) => path === docs ||
  (path.startsWith(docs) && /^[\w.-]+\.html$/.test(path.slice(docs.length)));

// A stalled font request must not block reading. Both faces are preloaded in the head.
async function manualFonts() {
  const fonts = Promise.allSettled([
    document.fonts.load('14px "Hanken Grotesk"'),
    document.fonts.load('14px "JetBrains Mono"'),
  ]);
  let timer: number | undefined;
  const limit = new Promise<void>(resolve => { timer = window.setTimeout(resolve, 1200); });
  await Promise.race([fonts, limit]);
  window.clearTimeout(timer);
}

async function load(url: URL, first: boolean): Promise<ReferencePage> {
  const path = url.pathname;
  if (design(path)) {
    const { Design } = await import('./Design');
    return { section: 'design', path, navigation: 'Design navigation', sections: 'Design sections',
      entries: [], current: '', children: <Design /> };
  }
  if (path === '/sdk/') {
    const [{ sdkPages }, catalog] = await Promise.all([import('./sdkPages'), pluginCatalog()]);
    return sdkPages(catalog)(url);
  }
  const [{ manualPage }] = await Promise.all([import('./manualPage'), first && manualFonts()]);
  return manualPage(url, first);
}

let render: ReturnType<typeof renderer> | undefined;
let active: ReferencePage | undefined;
let sequence = 0;
let moving = false;


async function navigate(url: URL, mode: 'visit' | 'push' | 'refresh' = 'visit') {
  const request = ++sequence;
  moving = false;
  if (mode !== 'refresh' && active?.path === url.pathname && active.section !== 'sdk') return;
  moving = true;
  try {
    const page = await load(url, !active);
    if (request !== sequence) return;
    if (mode === 'refresh') page.restore = document.querySelector('[data-reference-layout] main')?.scrollTop ?? 0;
    if (document.documentElement.dataset.reference) document.documentElement.dataset.reference = page.section;
    if (mode === 'push') history.pushState(null, '', url);
    render ??= renderer();
    render(page);
    active = page;
  } catch (error) {
    if (request !== sequence) return;
    if (!active) {
      window.dispatchEvent(new Event('vis:manual-failed'));
      throw error;
    }
    if (mode === 'refresh') { console.error(error); return; }
    if (mode === 'push') location.assign(url);
    else location.reload();
  } finally {
    if (request === sequence) moving = false;
  }
}

document.addEventListener('click', event => {
  if (!active || event.defaultPrevented || event.button || event.ctrlKey || event.metaKey || event.shiftKey || event.altKey) return;
  const link = event.target instanceof Element && event.target.closest('a[href]');
  if (!(link instanceof HTMLAnchorElement) || link.target || link.hasAttribute('download')) return;
  const url = new URL(link.href);
  if (url.origin !== location.origin || url.pathname === location.pathname) return;
  if (!design(url.pathname) && !manual(url.pathname) && url.pathname !== '/sdk/') return;
  event.preventDefault();
  url.searchParams.set('theme', new URLSearchParams(location.search).get('theme') ?? 'auto');
  void navigate(url, 'push');
});

window.addEventListener('popstate', () => void navigate(new URL(location.href)));
// If the portal stylesheet failed, keep the standalone manual and its native navigation.
if (!document.querySelector<HTMLLinkElement>('link[data-reference-style]')?.disabled) void navigate(new URL(location.href));

import.meta.hot?.on('vis:reference', (target: string) => {
  const section = target === 'sdk' ? 'sdk' : 'docs';
  if (section === 'sdk') invalidateCatalog();
  window.dispatchEvent(new Event('reference-' + section));
  if (moving || active?.section !== section) return;
  const path = location.pathname === '/docs/' ? '/docs/index.html' : location.pathname;
  if (target === section || '/' + target === path) void navigate(new URL(location.href), 'refresh');
});
