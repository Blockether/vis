import type { JsonValue, PluginCommand } from '@/lib/wire.generated';

export type Operation = PluginCommand['operation'];

export interface Route {
  id: string;
  section: string;
  tag: string;
  summary: string;
  description: string;
  security: string;
  protocol_exempt?: boolean;
  sdk_owner?: boolean;
  extension?: string;
  request: string;
  request_schema?: string;
  response: string;
  response_schema?: string;
  client?: string;
  ts?: { body?: string; optional: boolean; response: string };
  parameters: { name: string; in: string; required?: boolean; description?: string }[];
  statuses: { [status: string]: { description: string } };
}

export interface Method {
  id: string;
  scope: string;
  kind: string;
  denied: boolean;
  host_mode?: string;
  stream: boolean;
  route?: string;
  routes: string[];
  params: string[];
  mapping: [string, JsonValue][];
}

interface Schema {
  file: string;
  name: string;
  description?: string;
  fields: { name: string; required: boolean; type: string; description?: string; values?: string[] }[];
}

export interface PackageExport { id: string; name: string; path: string }

export interface SessionCall {
  name: string;
  params: { name: string; doc: string; type: string; required: boolean }[];
  result: string;
  summary: string;
  tag: string;
}

export interface Catalog {
  logo: string;
  protocol: number;
  runtime: string;
  pins: { name: string; alias: string; revision: string }[];
  example: { id: string; kind: string; param: string; maxLength: number };
  session: { alias: string; calls: SessionCall[] };
  network: { methods: string[]; url: string; bearer: string };
  commands: Operation[];
  routes: Route[];
  schemas: { [id: string]: Schema };
  methods: Method[];
  exports: PackageExport[];
}

export const title = (name: string) => name[0].toUpperCase() + name.slice(1);
export const scopeLabel = (method: Method) => method.scope === 'extension' ? 'plugin' : method.scope;
export const routeId = (id: string) => 'routes/' + encodeURIComponent(id);
export const methodId = (id: string) => 'methods/' + encodeURIComponent(id);
export const exportId = (id: string) => 'exports/' + encodeURIComponent(id);
export const overview = 'flows/overview';
export const readExample = 'flows/notice/read';
export const writeLabel = ({ example }: Catalog) => `${example.id}.${example.kind}(${example.param})`;
export const readLabel = ({ example }: Catalog) => example.id + '.read()';
export const commandId = (name: Operation) => 'flows/' + name;
export const commandRoute = (db: Catalog) => db.routes.find(route => route.request_schema === 'plugin_command')!;
export const jump = 'app-focus-ring inline-flex min-h-(--height-lg) items-center text-link wrap-anywhere hover:underline';
export const heading = 'type-subhead emphasis-heading';
export const section = 'space-y-(--layout-sm) border-t border-edge py-(--layout-lg)';
