import { createBrowserHistory } from '@tanstack/react-router';
import { parseHref } from '@tanstack/history';
import { createCompanionRouter } from './lib/router';
import { Route } from './routes/__root';

function companionHashHistory() {
  const page = window.location;
  return createBrowserHistory({
    // TanStack's default hash history appends the document query to the route
    // query. Companion keeps ?perf=1 outside #/s/<sid>?gw=<id>.
    parseLocation: () => {
      const hash = page.hash.slice(1);
      return parseHref(hash.startsWith('/') ? hash : `/${hash}`, window.history.state ?? undefined);
    },
    createHref: (path) => `${page.pathname}${page.search}#${path}`,
  });
}

export function getRouter() {
  return createCompanionRouter(Route, typeof window === 'undefined' ? undefined : companionHashHistory());
}
