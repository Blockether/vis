import { useVisitState } from './review-memory';

function keep(text: unknown): text is string {
  if (typeof text !== 'string' || text.length > 2048) return false;
  try {
    const url = new URL(text);
    return /^https?:$/.test(url.protocol) && !url.username && !url.password &&
      !/(token|password|signature|secret|auth|code|credential|api[_-]?key)=/i.test(url.search + url.hash);
  } catch {
    return false;
  }
}

export type BrowserVisit = { url: string; visitedAt: number | null; title?: string; icon?: string };
const limit = 100;

function siteIcon(url: string, value: unknown) {
  if (!keep(value) || new URL(value).origin !== new URL(url).origin) return;
  return value;
}

function readVisit(value: unknown): BrowserVisit[] {
  if (keep(value)) return [{ url: value, visitedAt: null }];
  if (!value || typeof value !== 'object' || !('url' in value) || !keep(value.url) || !('visitedAt' in value)) return [];
  const { url, visitedAt } = value;
  if (visitedAt !== null && (typeof visitedAt !== 'number' || !Number.isFinite(+new Date(visitedAt)))) return [];
  const title = 'title' in value && typeof value.title === 'string' ? value.title.slice(0, 256) : undefined;
  const icon = 'icon' in value ? siteIcon(url, value.icon) : undefined;
  return [{ url, visitedAt, title, icon }];
}

// Only this device stores recent addresses. Spaces on different gateways never share entries.
export function useBrowserHistory(scope: string) {
  const key = 'vis.browserHistory.' + scope;
  const [pages, setPages] = useVisitState<BrowserVisit[]>(key, () => {
    try {
      const data: unknown = JSON.parse(localStorage.getItem(key) ?? '[]');
      return Array.isArray(data) ? data.slice(0, limit).flatMap(readVisit) : [];
    } catch {
      return [];
    }
  });
  function save(update: (previous: BrowserVisit[]) => BrowserVisit[]) {
    setPages(previous => {
      const next = update(previous);
      try {
        if (next.length) localStorage.setItem(key, JSON.stringify(next));
        else localStorage.removeItem(key);
      } catch {
        // Storage can be disabled. Keep the list for this visit.
      }
      return next;
    });
  }
  return {
    pages,
    visit(url: string, title?: string, icon?: string) {
      if (!keep(url)) return;
      const visitedAt = Date.now();
      const today = new Date(visitedAt).setHours(0, 0, 0, 0);
      save(previous => {
        const last = previous.find(page => page.url === url);
        const older = previous.filter(page => page.url !== url || (page.visitedAt !== null && page.visitedAt < today));
        return [{ url, visitedAt, title: title?.trim().slice(0, 256) || last?.title, icon: siteIcon(url, icon) ?? last?.icon }, ...older].slice(0, limit);
      });
    },
    describe(url: string, text: unknown, image?: unknown) {
      if (!keep(url)) return;
      const title = typeof text === 'string' ? text.trim().slice(0, 256) : '';
      const icon = siteIcon(url, image);
      if (!title && !icon) return;
      save(previous => {
        const latest = previous.find(page => page.url === url);
        if (!latest) return previous;
        return previous.map(page => page === latest
          ? { ...page, title: title || page.title, icon: icon ?? page.icon } : page);
      });
    },
    remove(entries: BrowserVisit[]) {
      save(previous => previous.filter(page => !entries.includes(page)));
    },
  };
}
