import { afterEach } from 'vitest';

/**
 * The routes that tests answer, by the `GatewayClient` method that calls them. This is the
 * only place in a test that spells a path. `test-gateway.test.ts` checks each one against
 * the contract.
 */
export const ROUTES = {
  addProvider: 'POST /v1/providers',
  addProviderAccount: 'POST /v1/providers/:provider-id/accounts',
  cancelAccountAuth: 'POST /v1/providers/:provider-id/accounts/:account-id/auth/cancel',
  completeAccountAuth: 'POST /v1/providers/:provider-id/accounts/:account-id/auth/complete',
  decisionModels: 'GET /v1/decisions/models',
  loadDecisionModel: 'POST /v1/decisions/models/:model-ref/load',
  logoutProviderAccount: 'POST /v1/providers/:provider-id/accounts/:account-id/logout',
  machineOrder: 'POST /v1/machines/order',
  mcpServers: 'GET /v1/mcp/servers',
  pollAccountAuth: 'POST /v1/providers/:provider-id/accounts/:account-id/auth/poll',
  previewSetting: 'POST /v1/settings/:id/preview',
  promptAudit: 'GET /v1/sessions/:sid/prompt-audit',
  promptAuditAccept: 'POST /v1/sessions/:sid/prompt-audit/accept',
  promptAuditAuditor: 'POST /v1/sessions/:sid/prompt-audit/auditor',
  promptAuditDecision: 'POST /v1/sessions/:sid/prompt-audit/decisions',
  promptAuditResolve: 'POST /v1/sessions/:sid/prompt-audit/decisions/:id/resolve',
  promptAuditSend: 'POST /v1/sessions/:sid/prompt-audit/send',
  providerAccountLimits: 'GET /v1/providers/:provider-id/accounts/:account-id/limits',
  providerPresets: 'GET /v1/provider-presets',
  providerStatus: 'GET /v1/providers/:provider-id/status',
  removeProvider: 'DELETE /v1/providers/:provider-id',
  router: 'GET /v1/router',
  setSessionModel: 'PATCH /v1/sessions/:sid/model',
  setSetting: 'POST /v1/settings',
  settings: 'GET /v1/settings',
  startAccountAuth: 'POST /v1/providers/:provider-id/accounts/:account-id/auth/start',
  startProviderAuth: 'POST /v1/providers/:provider-id/auth/start',
  testDecisionModel: 'POST /v1/systemone',
} as const;

export type RouteName = keyof typeof ROUTES;

export interface GatewayCall {
  /** Null when `ROUTES` does not name the request. */
  route: RouteName | null;
  /** The machine that was asked, such as `http://10.0.0.5:7890`. */
  origin: string;
  /** Decoded path parameters by their contract name, such as `provider-id`. */
  params: Record<string, string>;
  query: Record<string, string>;
  headers: Headers;
  /** The parsed JSON body, or undefined without one. */
  body: unknown;
}

/** A JSON body, a whole `Response`, or a function of the call that returns either. */
type Answer = object | ((call: GatewayCall) => unknown);
type Answers = Partial<Record<RouteName, Answer>>;

const matchers = (Object.keys(ROUTES) as RouteName[]).map((name) => {
  const [method, path] = ROUTES[name].split(' ') as [string, string];
  const names = [...path.matchAll(/:([\w-]+)/g)].map((match) => match[1]!);
  return { name, method, names, pattern: new RegExp(`^${path.replace(/:[\w-]+/g, '([^/]+)')}$`) };
});

function read(input: RequestInfo | URL, init?: RequestInit): GatewayCall {
  const url = new URL(input instanceof Request ? input.url : String(input));
  const method = init?.method ?? 'GET';
  const base = {
    origin: url.origin,
    query: Object.fromEntries(url.searchParams),
    headers: new Headers(init?.headers),
    body: typeof init?.body === 'string' ? JSON.parse(init.body) as unknown : undefined,
  };
  for (const { name, method: verb, names, pattern } of matchers) {
    const found = verb === method ? pattern.exec(url.pathname) : null;
    if (!found) continue;
    const params = Object.fromEntries(names.map((key, at) => [key, decodeURIComponent(found[at + 1]!)]));
    return { ...base, route: name, params };
  }
  return { ...base, route: null, params: {} };
}

/** A JSON answer with a status, for a refusal. */
export const reply = (status: number, body: unknown = {}) => Response.json(body, { status });

let restore: (() => void) | undefined;
afterEach(() => {
  restore?.();
  restore = undefined;
});

/**
 * Puts a gateway behind `fetch` until the test ends:
 *
 *   const gateway = mockGateway({ settings: { revision: '1', groups: [] } });
 *   gateway.answer({ setSetting: ({ body }) => body, router: reply(503) });
 *   expect(gateway.to('setSetting')[0]?.body).toEqual({ id: 'sounds', enabled: true });
 *
 * A route without an answer gets 404, as from a gateway that does not have it.
 */
export function mockGateway(answers: Answers = {}) {
  let current: Answers = { ...answers };
  const calls: GatewayCall[] = [];
  const previous = globalThis.fetch;
  restore ??= () => { globalThis.fetch = previous; };
  globalThis.fetch = async (input, init) => {
    const call = read(input, init);
    calls.push(call);
    if (call.route === null || !(call.route in current)) {
      return reply(404, { error: { type: 'not_found', message: `This test has no answer for ${call.route ?? String(input)}.` } });
    }
    const answer = current[call.route];
    const value: unknown = await (typeof answer === 'function' ? answer(call) : answer);
    return value instanceof Response ? value.clone() : Response.json(value);
  };
  return {
    calls,
    /** The calls to one route, in order. */
    to: (route: RouteName) => calls.filter((call) => call.route === route),
    /** Adds answers, or replaces them. */
    answer: (more: Answers) => { current = { ...current, ...more }; },
  };
}
