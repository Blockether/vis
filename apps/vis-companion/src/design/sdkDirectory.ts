import type { Entry } from './referenceSearch';
import { commandId, exportId, methodId, overview, readExample, readLabel, routeId, title, writeLabel,
  type Catalog, type Method, type Operation, type PackageExport, type Route, type SessionCall } from './SdkCatalog';

export type Page =
  | { kind: 'http' | 'overview' | 'read' | 'network' | 'sessions' }
  | { kind: 'route'; item: Route }
  | { kind: 'command'; item: Operation }
  | { kind: 'export'; item: PackageExport }
  | { kind: 'session'; item: SessionCall }
  | { kind: 'method'; item: Method };

export const httpIndex = 'http/index';
type Mode = 'Plugin API' | 'HTTP';

export function directory(db: Catalog, mode: Mode) {
  const pages = new Map<string, { entry: Entry; body: Page; mode: Mode }>();
  const languages = [db.runtime, ...db.pins.flatMap(pin => [pin.name, pin.alias]), 'typescript'];
  function add(id: string, label: string, group: string, body: Page, terms: (string | undefined)[] = [], topics: string[] = []) {
    const keywords = [label, group, ...terms, ...topics].join(' ').toLowerCase();
    pages.set(id, { entry: { id, label, group, keywords, topics }, mode, body });
  }
  if (mode === 'HTTP') {
    add(httpIndex, 'Gateway routes', 'HTTP reference', { kind: 'http' }, ['contract', 'schema', 'protocol']);
    for (const route of [...db.routes].sort((a, b) => a.section.localeCompare(b.section))) {
      add(routeId(route.id), route.id, route.section, { kind: 'route', item: route },
        [route.tag, route.response, route.summary, route.security, route.client, route.request_schema, route.response_schema, route.ts?.body, route.ts?.response]);
    }
    return pages;
  }
  const example = title(db.example.id) + ' example';
  add(overview, writeLabel(db), example, { kind: 'overview' },
    [db.example.id + '/' + db.example.kind, 'action', 'dispatch', 'write'], languages);
  add(readExample, readLabel(db), example, { kind: 'read' }, [db.example.id + '/read', 'revision', 'state'], languages);
  add('flows/network', 'Network permissions', 'Plugin commands', { kind: 'network' }, ['grant', 'bearer', 'endpoint']);
  for (const name of db.commands) add(commandId(name), name, 'Plugin commands', { kind: 'command', item: name });
  for (const item of db.exports) add(exportId(item.id), item.id, 'TypeScript exports', { kind: 'export', item: item }, [item.path]);
  add('session/index', 'Shared calls', 'Project tools', { kind: 'sessions' }, ['project', 'tools'], languages);
  for (const call of db.session.calls) {
    add('session/' + call.name, call.name, 'Project tools', { kind: 'session', item: call },
      [call.tag, db.session.alias + '.' + call.name, db.session.alias + '/' + call.name, ...call.params.map(param => param.name)], languages);
  }
  for (const item of [...db.methods].sort((a, b) => a.id.localeCompare(b.id))) {
    const [object] = item.id.split('.');
    add(methodId(item.id), item.id, object, { kind: 'method', item: item }, [db.runtime, ...item.params]);
  }
  return pages;
}
