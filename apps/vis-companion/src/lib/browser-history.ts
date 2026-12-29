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

// Only this device stores recent addresses. Spaces on different gateways never share entries.
export function useBrowserHistory(scope: string) {
  const key = 'vis.browserHistory.' + scope;
  const [pages, setPages] = useVisitState<string[]>(key, () => {
    try {
      const data: unknown = JSON.parse(localStorage.getItem(key) ?? '[]');
      return Array.isArray(data) ? data.filter(keep).slice(0, 100) : [];
    } catch {
      return [];
    }
  });
  const save = (next: string[]) => {
    setPages(next);
    try {
      if (next.length) localStorage.setItem(key, JSON.stringify(next));
      else localStorage.removeItem(key);
    } catch {
      // Storage can be disabled. Keep the list for this visit.
    }
  };
  return {
    pages,
    visit(url: string) {
      if (keep(url) && url !== pages[0]) save([url, ...pages.filter(page => page !== url)].slice(0, 100));
    },
    remove(url?: string) { save(url ? pages.filter(page => page !== url) : []); },
  };
}
