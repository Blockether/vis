import { readFileSync } from 'node:fs';
import { expect, it } from 'vitest';

const read = (path) => readFileSync(new URL(path, import.meta.url), 'utf8');

/** The path of a request in `VisClient.swift`. `path()` is a session there, and `path` is a turn. */
function route(expression) {
  const [suffix = ''] = expression.match(/(?<=")[^"]*(?=")/) ?? [];
  if (expression.startsWith('"')) return suffix;
  return `/v1/sessions/:sid${expression.startsWith('path(') ? '' : '/turns/:tid'}${suffix}`;
}

// The Swift tests need a Mac, so CI did not see that the gateway dropped a route of a Shortcut.
it('sends each request of the Shortcuts to a route of the gateway', () => {
  const { 'x-vis-routes': routes } = JSON.parse(read('../../../contract/schema/gateway.json'));
  const known = new Set(routes.flatMap(({ path, operations }) =>
    Object.keys(operations).map((method) => `${method.toUpperCase()} ${path}`)));
  const source = read('../native/shortcuts/Sources/VisShortcutsCore/VisClient.swift');
  const requests = [...source.matchAll(
    /\bcall\(\s*"([A-Z]+)",\s*("[^"]*"|path\((?:"[^"]*")?\)|path(?: \+ "[^"]*")?)/g,
  )].map(([, method, expression]) => `${method} ${route(expression)}`);
  expect(requests).toHaveLength(source.match(/\bawait (?:[a-z.]+\.)?call\(/g).length);
  expect(requests.filter((request) => !known.has(request))).toEqual([]);
});
