import type { rankXPages } from '../plugins/x-search.ts';
import type { BrowserCommand, GatewayJsonRoutes, PluginCommand } from './wire.generated.ts';

type Route = keyof GatewayJsonRoutes;
type ParamNames<Path extends string> =
  Path extends `${string}/:${infer Key}/${infer Tail}` ? Key | ParamNames<`/${Tail}`>
    : Path extends `${string}/:${infer Key}` ? Key : never;
type Options = {
  signal?: AbortSignal;
  query?: URLSearchParams;
  params?: Record<string, string>;
  body?: unknown;
};

type Input<R extends Route> = Pick<Options, 'signal' | 'query'> & Omit<GatewayJsonRoutes[R], 'response'> &
  ([ParamNames<R>] extends [never] ? { params?: never } : { params: Record<ParamNames<R>, string> });
type Args<R extends Route> = GatewayJsonRoutes[R] extends { body: unknown }
  ? [options: Input<R>]
  : [ParamNames<R>] extends [never] ? [options?: Input<R>] : [options: Input<R>];
export type GatewayTransport = <T>(method: string, path: string, body?: unknown, signal?: AbortSignal) => Promise<T>;

/** Use an existing authenticated transport. This module has no React or desktop dependencies. */
export function gatewayRoutes(send: GatewayTransport) {
  function request<R extends Route>(route: R, ...args: Args<NoInfer<R>>): Promise<GatewayJsonRoutes[R]['response']>;
  function request(route: Route, options: Options = {}) {
    const [method, pattern] = route.split(' ');
    const path = pattern.replace(/:([^/]+)/g, (_, key: string) => {
      const value = options.params?.[key];
      if (!value || value === '.' || value === '..') throw new TypeError('Invalid path parameter ' + key);
      return encodeURIComponent(value);
    });
    const query = options.query?.toString();
    return send(method, query ? path + '?' + query : path, options.body, options.signal);
  }

  function browser(sid: string) {
    type Engine = NonNullable<BrowserCommand['engine']>;
    type Tab = { id: string; engine: Engine; profile: string };
    async function execute<T>(body: BrowserCommand) {
      const result = await request('POST /v1/sessions/:sid/browser/tools', { params: { sid }, body });
      if (result.status === 'failure') throw Error(result.error.message);
      return result.result as T;
    }
    return {
      start: (engine: Engine = 'webkit') => execute<null>({ method: 'start', engine }),
      stop: () => execute<null>({ method: 'stop' }),
      tabs: {
        open: () => execute<Tab>({ method: 'tabs.open' }),
        list: () => execute<Tab[]>({ method: 'tabs.list' }),
        close: (tab: string) => execute<null>({ method: 'tabs.close', tab }),
      },
      profiles: {
        create: (profile: string) => execute<string[]>({ method: 'profiles.create', profile }),
        list: () => execute<string[]>({ method: 'profiles.list' }),
        use: (tab: string, profile: string) => execute<Tab>({ method: 'profiles.use', tab, profile }),
      },
      scanX: (tab: string) => execute<ReturnType<typeof rankXPages>>({ method: 'scan_x', tab }),
    };
  }

  return {
    browser,
    request,
    plugins: (signal?: AbortSignal) => request('GET /v1/plugins', { signal }),
    pluginPackage: (name: string, signal?: AbortSignal) => request('GET /v1/plugins/:name', { params: { name }, signal }),
    plugin: (body: PluginCommand, signal?: AbortSignal) => request('POST /v1/plugins/actions/run', { body, signal }),
  };
}
